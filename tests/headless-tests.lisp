(in-package #:cl-gpui/tests)

(in-suite headless-suite)

(defun wait-until (predicate &key (timeout 5.0) (interval 0.02))
  "Poll PREDICATE until it returns non-NIL or TIMEOUT seconds elapse."
  (let ((deadline (+ (get-internal-real-time)
                     (* timeout internal-time-units-per-second))))
    (loop
      (when (funcall predicate)
        (return t))
      (when (>= (get-internal-real-time) deadline)
        (return nil))
      (sleep interval))))

(defun with-watchdog (timeout-seconds thunk)
  "Run THUNK and guarantee GPUI quits if TIMEOUT-SECONDS elapses."
  (let* ((done nil)
         (watchdog (bt:make-thread
                    (lambda ()
                      (let ((deadline (+ (get-internal-real-time)
                                         (* timeout-seconds internal-time-units-per-second))))
                        (loop while (and (not done)
                                         (< (get-internal-real-time) deadline))
                              do (sleep 0.05))
                        (when (and (not done) (ui:running-p))
                          (ui:quit))))
                    :name "cl-gpui-test-watchdog")))
    (unwind-protect
         (funcall thunk)
      (setf done t)
      (ignore-errors (bt:join-thread watchdog)))))

(test library-loads-and-reports-version
  (is (ui:load-gpui-library))
  (let ((ver (ui:gpui-version)))
    (is (stringp ver))
    (is (plusp (length ver))))
  (is (= cl-gpui.ffi:+expected-abi-version+ (ui:gpui-abi-version))))

;;; ---------------------------------------------------------------------------
;;; 1. Reactive DEFVIEW & Background Thread Notify
;;; ---------------------------------------------------------------------------

(ui:defview headless-counter-view ()
  ((count :initarg :count :initform 0 :accessor hc-count)
   (renders :initform nil :accessor hc-renders :reactive nil)))

(defmethod ui:render ((view headless-counter-view))
  (push (hc-count view) (hc-renders view))
  (ui:vstack (:size :full :bg :slate-900 :color :white :p 16)
    (ui:text "Count: ~D" (hc-count view))))

(test headless-window-render-and-reactive-notify
  (let ((view (make-instance 'headless-counter-view :count 1))
        (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (ui:open-window view :title "Headless Reactive Test" :width 320 :height 200)
           (setf driver-thread
                 (bt:make-thread
                  (lambda ()
                    (unwind-protect
                         (when (wait-until (lambda () (member 1 (hc-renders view))) :timeout 4.0)
                           (setf (hc-count view) 42)
                           (wait-until (lambda () (member 42 (hc-renders view))) :timeout 4.0))
                      (ui:quit)))
                  :name "headless-reactive-driver"))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is (member 1 (hc-renders view)))
    (is (member 42 (hc-renders view)))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 2. Click, KeyDown, KeyUp, MouseMove, Scroll & Capture + StopPropagation
;;; ---------------------------------------------------------------------------

(ui:defview headless-interactive-view ()
  ((clicks :initform nil :accessor hi-clicks :reactive nil)
   (keys-down :initform nil :accessor hi-keys-down :reactive nil)
   (keys-up :initform nil :accessor hi-keys-up :reactive nil)
   (moves :initform nil :accessor hi-moves :reactive nil)
   (scrolls :initform nil :accessor hi-scrolls :reactive nil)
   (captured :initform nil :accessor hi-captured :reactive nil)
   (rendered-p :initform nil :accessor hi-rendered-p :reactive nil)))

(defmethod ui:render ((view headless-interactive-view))
  (setf (hi-rendered-p view) t)
  (ui:div (:id "interactive-root"
           :size :full
           :bg :slate-800
           :capture-key-down (lambda (ev)
                               (push (ui:event-key ev) (hi-captured view))
                               (when (string= (ui:event-key ev) "g")
                                 (ui:stop-propagation)))
           :on-click (lambda (ev) (push ev (hi-clicks view)))
           :on-mouse-move (lambda (ev) (push ev (hi-moves view)))
           :on-scroll (lambda (ev) (push ev (hi-scrolls view)))
           :on-key-down (lambda (ev) (push ev (hi-keys-down view)))
           :on-key-up (lambda (ev) (push ev (hi-keys-up view))))
    "Interactive surface"))

(test headless-rich-input-and-propagation
  (let ((view (make-instance 'headless-interactive-view))
        (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (let ((win (ui:open-window view :title "Headless Input Test" :width 300 :height 200)))
             (setf driver-thread
                   (bt:make-thread
                    (lambda ()
                      (unwind-protect
                           (when (wait-until (lambda () (hi-rendered-p view)) :timeout 4.0)
                             (sleep 0.05)
                             (ui:dispatch-click win 150 100 :button :left)
                             (ui:dispatch-mouse-move win 120 80 :button :left :modifiers '(:shift))
                             (ui:dispatch-scroll win 150 100 0 -24 :lines nil)
                             (ui:dispatch-key win "a" :modifiers '(:shift))
                             (ui:dispatch-key-up win "a" :modifiers '(:shift))
                             ;; "g" is intercepted by capture-key-down + stop-propagation
                             (ui:dispatch-key win "g" :modifiers '(:control))
                             (wait-until (lambda ()
                                           (and (hi-clicks view)
                                                (hi-moves view)
                                                (hi-scrolls view)
                                                (hi-keys-down view)
                                                (hi-keys-up view)
                                                (member "g" (hi-captured view) :test #'string=)))
                                         :timeout 4.0))
                        (ui:quit)))
                    :name "headless-input-driver")))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is (= 1 (length (hi-clicks view))))
    (is (eq :click (ui:event-kind (first (hi-clicks view)))))
    (is (plusp (length (hi-moves view))))
    (is (eq :mouse-move (ui:event-kind (first (hi-moves view)))))
    (is (plusp (length (hi-scrolls view))))
    (is (eq :scroll (ui:event-kind (first (hi-scrolls view)))))
    (is (approx= -24.0f0 (ui:event-delta-y (first (hi-scrolls view)))))
    (is (not (ui:event-scroll-is-lines-p (first (hi-scrolls view)))))
    ;; "a" reached on-key-down, "g" was stopped by capture-key-down!
    (is (= 1 (length (hi-keys-down view))))
    (is (string= "a" (ui:event-key (first (hi-keys-down view)))))
    (is (ui:shift-p (first (hi-keys-down view))))
    (is (= 1 (length (hi-keys-up view))))
    (is (eq :key-up (ui:event-kind (first (hi-keys-up view)))))
    (is (member "g" (hi-captured view) :test #'string=))))

;;; ---------------------------------------------------------------------------
;;; 3. Styled Text, Text Shaping/Metrics & Hit-Testing (ASCII + Multibyte UTF-8)
;;; ---------------------------------------------------------------------------

(ui:defview text-metrics-view ()
  ((rendered-p :initform nil :accessor tm-rendered-p :reactive nil)))

(defmethod ui:render ((view text-metrics-view))
  (setf (tm-rendered-p view) t)
  (ui:vstack (:size :full :p 12 :bg :slate-900)
    (ui:styled-text "hello world"
      :color :white
      :runs (list (ui:text-run 5 :color :indigo-400 :font-weight :bold)
                  (ui:text-run 6 :color :emerald-500 :underline :emerald-500 :underline-wavy t)))))

(test headless-styled-text-and-text-metrics
  (let ((view (make-instance 'text-metrics-view))
        (measured nil)
        (x-mid nil)
        (roundtrip-idx nil)
        (unicode-idx nil)
        (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (let ((win (ui:open-window view :title "Text Metrics" :width 300 :height 200)))
             (setf driver-thread
                   (bt:make-thread
                    (lambda ()
                      (unwind-protect
                           (when (wait-until (lambda () (tm-rendered-p view)) :timeout 4.0)
                             (multiple-value-bind (w asc desc lh)
                                 (ui:measure-text "hello world" :window win :font-size 14)
                               (setf measured (list w asc desc lh)))
                             (setf x-mid (ui:text-x-for-index "hello world" 5 :window win :font-size 14))
                             (setf roundtrip-idx (ui:text-index-for-x "hello world" x-mid :window win :font-size 14))
                             (let* ((u (format nil "~C~C~C"
                                               (code-char #x03BB)
                                               (code-char #x2192)
                                               (code-char #x03B1)))
                                    (ux (ui:text-x-for-index u 2 :window win :font-size 14)))
                               (setf unicode-idx (ui:text-index-for-x u ux :window win :font-size 14))))
                        (ui:quit)))
                    :name "text-metrics-driver")))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is (not (null measured)))
    (is (> (first measured) 0.0f0))
    (is (> (fourth measured) 0.0f0))
    (is (> x-mid 0.0f0))
    (is (= 5 roundtrip-idx))
    (is (= 2 unicode-idx))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 4. 2D GPU Canvas, Bounds Reporting & Anchored Overlays
;;; ---------------------------------------------------------------------------

(ui:defview canvas-bounds-view ()
  ((last-bounds :initform nil :accessor cb-last-bounds :reactive nil)))

(defmethod ui:render ((view canvas-bounds-view))
  (ui:div (:size :full :bg :slate-950)
    (ui:canvas (:id "test-canvas"
                :size :full
                :on-bounds (lambda (ev)
                             (setf (cb-last-bounds view)
                                   (list (ui:event-bounds-x ev)
                                         (ui:event-bounds-y ev)
                                         (ui:event-bounds-width ev)
                                         (ui:event-bounds-height ev)))))
      (ui:fill-rect 10 10 120 40 :indigo-600 :border-color :white :border-width 1 :radius :md)
      (ui:stroke-line 10 60 200 60 :emerald-500 :width 2)
      (ui:draw-text 16 20 "GPU Canvas Text"
        :font-size 14
        :color :white
        :runs (list (ui:text-run 3 :color :amber-500 :font-weight :bold))))
    (ui:anchored (:x 50 :y 50 :anchor :top-left :priority 5)
      (ui:div (:bg :slate-800 :p 8) "Floating Overlay"))))

(test headless-canvas-bounds-and-anchored-overlay
  (let ((view (make-instance 'canvas-bounds-view))
        (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (ui:open-window view :title "Canvas Test" :width 400 :height 260)
           (setf driver-thread
                 (bt:make-thread
                  (lambda ()
                    (unwind-protect
                         (wait-until (lambda () (not (null (cb-last-bounds view)))) :timeout 4.0)
                      (ui:quit)))
                  :name "canvas-driver"))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is (not (null (cb-last-bounds view))))
    (is (> (third (cb-last-bounds view)) 0.0f0))
    (is (> (fourth (cb-last-bounds view)) 0.0f0))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 5. Nested Child Views, Scoped Dirty Redraws, Focus Switching & IME
;;; ---------------------------------------------------------------------------

(ui:defview child-pane-view ()
  ((label :initarg :label :initform "" :accessor cp-label)
   (render-count :initform 0 :accessor cp-render-count :reactive nil)
   (focused-events :initform nil :accessor cp-focus-events :reactive nil)
   (committed-text :initform nil :accessor cp-committed-text :reactive nil)))

(defmethod ui:on-focus ((view child-pane-view))
  (push :focus (cp-focus-events view)))

(defmethod ui:on-blur ((view child-pane-view))
  (push :blur (cp-focus-events view)))

(defmethod ui:on-text-input ((view child-pane-view) text &key range-start range-end)
  (declare (ignore range-start range-end))
  (push text (cp-committed-text view)))

(defmethod ui:render ((view child-pane-view))
  (incf (cp-render-count view))
  (ui:div (:flex-1 t :h :full :bg :slate-800 :p 8)
    (ui:text "~A" (cp-label view))))

(ui:defview split-parent-view ()
  ((pane-a :initarg :pane-a :accessor sp-pane-a)
   (pane-b :initarg :pane-b :accessor sp-pane-b)
   (parent-renders :initform 0 :accessor sp-parent-renders :reactive nil)))

(defmethod ui:render ((view split-parent-view))
  (incf (sp-parent-renders view))
  (ui:hstack (:size :full)
    (ui:mount (sp-pane-a view) :flex-1 t :h :full)
    (ui:mount (sp-pane-b view) :flex-1 t :h :full)))

(test headless-nested-views-scoped-notify-focus-and-ime
  (let* ((a (make-instance 'child-pane-view :label "A-0"))
         (b (make-instance 'child-pane-view :label "B-0"))
         (parent (make-instance 'split-parent-view :pane-a a :pane-b b))
         (a-focused-after-switch nil)
         (b-focused-after-switch nil)
         (b-renders-after-a-mutate nil)
         (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (let ((win (ui:open-window parent :title "Nested Views" :width 400 :height 200)))
             (setf driver-thread
                   (bt:make-thread
                    (lambda ()
                      (unwind-protect
                           (when (wait-until (lambda ()
                                               (and (plusp (cp-render-count a))
                                                    (plusp (cp-render-count b))))
                                             :timeout 4.0)
                             (let ((a-before (cp-render-count a)))
                               ;; Mutate ONLY pane-a — cached sibling pane-b must NOT re-render!
                               (setf (cp-label a) "A-1")
                               (wait-until (lambda () (> (cp-render-count a) a-before)) :timeout 4.0)
                               (setf b-renders-after-a-mutate (cp-render-count b)))
                             ;; Focus pane-b, verify focus state, enable IME, and dispatch text input
                             (ui:enable-text-input b :enabled t)
                             (ui:set-ime-cursor-bounds b 20 20 2 18)
                             (ui:focus-view win b)
                             (sleep 0.05)
                             (setf a-focused-after-switch (ui:view-focused-p win a)
                                   b-focused-after-switch (ui:view-focused-p win b))
                             (ui:dispatch-text-input win b "λ-ime")
                             (wait-until (lambda () (not (null (cp-committed-text b)))) :timeout 4.0))
                        (ui:quit)))
                    :name "nested-views-driver")))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is (>= (cp-render-count a) 2))
    (is (= 1 b-renders-after-a-mutate))
    (is-false a-focused-after-switch)
    (is-true b-focused-after-switch)
    (is (member "λ-ime" (cp-committed-text b) :test #'string=))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 6. Virtualized Uniform List (50,000 items)
;;; ---------------------------------------------------------------------------

(ui:defview big-list-view ()
  ((rendered-indices :initform nil :accessor bl-rendered-indices :reactive nil)))

(defmethod ui:render ((view big-list-view))
  (ui:uniform-list (:id "big-list" :count 50000 :size :full :bg :slate-900)
    (lambda (idx)
      (pushnew idx (bl-rendered-indices view))
      (ui:div (:h 24 :px 8) (ui:text "Row ~D" idx)))))

(test headless-uniform-list-virtualization
  (let ((view (make-instance 'big-list-view))
        (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (ui:open-window view :title "Uniform List" :width 300 :height 200)
           (setf driver-thread
                 (bt:make-thread
                  (lambda ()
                    (unwind-protect
                         (when (wait-until (lambda () (not (null (bl-rendered-indices view))))
                                           :timeout 4.0)
                           (ui:scroll-to-item "big-list" 25000 :strategy :top)
                           (sleep 0.05))
                      (ui:quit)))
                  :name "uniform-list-driver"))))))
    (when driver-thread (bt:join-thread driver-thread))
    ;; Rendered visible rows only — nowhere near 50,000!
    (is (plusp (length (bl-rendered-indices view))))
    (is (< (length (bl-rendered-indices view)) 200))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 7. Timers, Window Queries, Dispatch & Callback Error Boundary
;;; ---------------------------------------------------------------------------

(ui:defview failing-view ()
  ((should-fail-p :initarg :should-fail-p :initform t :accessor fv-should-fail-p)))

(defmethod ui:render ((view failing-view))
  (when (fv-should-fail-p view)
    (error "Intentional render boom"))
  (ui:div (:size :full) "Recovered"))

(test headless-timers-window-queries-dispatch-and-error-boundary
  (let ((view (make-instance 'failing-view :should-fail-p t))
        (dispatched-ran nil)
        (after-ran nil)
        (tick-count 0)
        (win-dims nil)
        (appearance nil)
        (scale nil)
        (driver-thread nil)
        (ui:*callback-error-policy* :record))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (let ((win (ui:open-window view :title "Error & Timer Test" :width 360 :height 240)))
             (ui:after 20 (lambda () (setf after-ran t)))
             (let ((tid nil))
               (setf tid (ui:every 15 (lambda ()
                                        (incf tick-count)
                                        (when (>= tick-count 2)
                                          (ui:cancel-timer tid))))))
             (setf driver-thread
                   (bt:make-thread
                    (lambda ()
                      (unwind-protect
                           (progn
                             (wait-until (lambda () (not (null ui:*last-callback-error*)))
                                         :timeout 4.0)
                             (multiple-value-bind (x y w h) (ui:window-bounds win)
                               (setf win-dims (list x y w h)))
                             (setf appearance (ui:window-appearance win)
                                   scale (ui:window-scale-factor win))
                             (ui:dispatch (lambda () (setf dispatched-ran t)))
                             (wait-until (lambda ()
                                           (and dispatched-ran after-ran (>= tick-count 2)))
                                         :timeout 4.0))
                        (ui:quit)))
                    :name "headless-dispatch-driver")))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is-true dispatched-ran)
    (is-true after-ran)
    (is (>= tick-count 2))
    (is (= 4 (length win-dims)))
    (is (> (third win-dims) 0.0f0))
    (is (member appearance '(:light :vibrant-light :dark :vibrant-dark)))
    (is (> scale 0.0f0))
    (is (typep ui:*last-callback-error* 'error))))

;;; ---------------------------------------------------------------------------
;;; 8. Bounded Uniform-List Row Callbacks (No Leak Across Scrolls)
;;; ---------------------------------------------------------------------------

(ui:defview interactive-list-view ()
  ((render-batches :initform 0 :accessor il-batches :reactive nil)))

(defmethod ui:render ((view interactive-list-view))
  (ui:uniform-list (:id "bounded-cb-list" :count 50000 :size :full :bg :slate-900)
    (lambda (idx)
      (incf (il-batches view))
      (ui:div (:h 24
               :px 8
               :on-click (lambda (ev) (declare (ignore ev)) nil))
        (ui:text "Row ~D" idx)))))

(test headless-uniform-list-row-callbacks-stay-bounded
  (let ((view (make-instance 'interactive-list-view))
        (max-callback-count 0)
        (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (ui:open-window view :title "Bounded Callbacks" :width 300 :height 200)
           (setf driver-thread
                 (bt:make-thread
                  (lambda ()
                    (unwind-protect
                         (when (wait-until (lambda () (plusp (il-batches view))) :timeout 4.0)
                           (dolist (offset '(0 5000 10000 15000 20000 25000 30000 35000 40000))
                             (ui:scroll-to-item "bounded-cb-list" offset :strategy :top)
                             (sleep 0.02)
                             (let ((n (bt:with-lock-held (cl-gpui::*registry-lock*)
                                        (hash-table-count cl-gpui::*callbacks*))))
                               (when (> n max-callback-count)
                                 (setf max-callback-count n)))))
                      (ui:quit)))
                  :name "bounded-cb-driver"))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is (> (il-batches view) 20))
    ;; Without range-scoped clearing, scrolling 9 offsets would leak 9x row callbacks.
    (is (< max-callback-count 60))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 9. Pre-Mount Child View IME Config (apply_pending_view_config in new_child)
;;; ---------------------------------------------------------------------------

(test headless-pre-mount-child-view-ime
  (let* ((a (make-instance 'child-pane-view :label "PreMountA"))
         (b (make-instance 'child-pane-view :label "PreMountB"))
         (parent (make-instance 'split-parent-view :pane-a a :pane-b b))
         (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           ;; Configure IME on child view BEFORE open-window creates its GPUI entity.
           (ui:enable-text-input a :enabled t)
           (ui:set-ime-cursor-bounds a 10 10 2 16)
           (let ((win (ui:open-window parent :title "Pre-Mount IME" :width 400 :height 200)))
             (setf driver-thread
                   (bt:make-thread
                    (lambda ()
                      (unwind-protect
                           (when (wait-until (lambda () (plusp (cp-render-count a))) :timeout 4.0)
                             (ui:dispatch-text-input win a "pre-mount-ok")
                             (wait-until (lambda () (not (null (cp-committed-text a)))) :timeout 4.0))
                        (ui:quit)))
                    :name "pre-mount-ime-driver")))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is (member "pre-mount-ok" (cp-committed-text a) :test #'string=))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 10. Desktop Primitives: Gradients, File Drop, Menus & Font Error Handling
;;; ---------------------------------------------------------------------------

(ui:defview desktop-primitives-view ()
  ((rendered-p :initform nil :accessor dp-rendered-p :reactive nil)))

(defmethod ui:render ((view desktop-primitives-view))
  (setf (dp-rendered-p view) t)
  (ui:div (:size :full
           :bg (ui:linear-gradient 135 :indigo-600 :emerald-500 :from-pct 0.0 :to-pct 1.0)
           :on-file-drop (lambda (ev) (declare (ignore ev)) nil)
           :p 16)
    (ui:text "Gradient & File Drop Surface")))

(test headless-desktop-primitives-smoke
  (let ((view (make-instance 'desktop-primitives-view))
        (menu-installed-p nil)
        (missing-font-errored-p nil)
        (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (ui:set-menus
            (ui:menu "File"
              (ui:menu-item "New" (lambda () nil))
              (ui:menu-separator)
              (ui:menu "Recent"
                (ui:menu-item "demo.lisp" (lambda () nil) :checked t))))
           (setf menu-installed-p t)
           (ui:open-window view :title "Desktop Primitives" :width 360 :height 240)
           (setf driver-thread
                 (bt:make-thread
                  (lambda ()
                    (unwind-protect
                         (when (wait-until (lambda () (dp-rendered-p view)) :timeout 4.0)
                           (handler-case
                               (ui:load-font-file "/nonexistent/cl-gpui-missing-font.ttf")
                             (ui:gpui-ffi-error ()
                               (setf missing-font-errored-p t)))
                           ;; Verify primary selection APIs do not crash on any platform
                           (ui:primary-selection-write "cl-gpui-sel")
                           (ui:primary-selection-read))
                      (ui:quit)))
                  :name "desktop-primitives-driver"))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is-true menu-installed-p)
    (is-true (dp-rendered-p view))
    (is-true missing-font-errored-p)
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 11. Bidirectional IME Queries (EntityInputHandler -> CLOS Generic Functions)
;;; ---------------------------------------------------------------------------

(ui:defview bidirectional-ime-view ()
  ((rendered-p :initform nil :accessor bi-rendered-p :reactive nil)))

(defmethod ui:render ((view bidirectional-ime-view))
  (setf (bi-rendered-p view) t)
  (ui:div (:size :full :bg :slate-900) "IME Host"))

(defmethod ui:selected-text-range ((view bidirectional-ime-view))
  (values 2 6 t))

(defmethod ui:marked-text-range ((view bidirectional-ime-view))
  (values 6 9))

(defmethod ui:text-for-range ((view bidirectional-ime-view) start end)
  (declare (ignore start end))
  (values "hello-ime" 0 9))

(defmethod ui:bounds-for-range ((view bidirectional-ime-view) start end ex ey ew eh)
  (declare (ignore start end ex ey ew eh))
  (values 15.0 25.0 12.0 18.0))

(defmethod ui:character-index-for-point ((view bidirectional-ime-view) x y)
  (declare (ignore x y))
  7)

(test headless-bidirectional-ime-queries
  (let ((view (make-instance 'bidirectional-ime-view))
        (probe-summary nil)
        (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (ui:enable-text-input view :enabled t)
           (let ((win (ui:open-window view :title "Bidirectional IME" :width 320 :height 200)))
             (setf driver-thread
                   (bt:make-thread
                    (lambda ()
                      (unwind-protect
                           (when (wait-until (lambda () (bi-rendered-p view)) :timeout 4.0)
                             (setf probe-summary
                                   (cl-gpui::%read-owned-c-string
                                    (cl-gpui.ffi:%gpui-window-probe-ime-queries
                                     (ui:window-id win)
                                     (ui:view-id view)))))
                        (ui:quit)))
                    :name "bidirectional-ime-driver")))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is (stringp probe-summary))
    (is (search "sel=Some((2, 6, true))" probe-summary))
    (is (search "marked=Some((6, 9))" probe-summary))
    (is (search "txt=Some(\"hello-ime\")" probe-summary))
    (is (search "adj=Some((0, 9))" probe-summary))
    (is (search "bx=Some((15.0, 25.0))" probe-summary))
    (is (search "ci=Some(7)" probe-summary))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 12. Vector Canvas Paths, Clip-Rect, In-App Drag/Drop & Rich Clipboard
;;; ---------------------------------------------------------------------------

(ui:defview rich-canvas-and-dnd-view ()
  ((rendered-p :initform nil :accessor rcd-rendered-p :reactive nil)))

(defmethod ui:render ((view rich-canvas-and-dnd-view))
  (setf (rcd-rendered-p view) t)
  (ui:vstack (:size :full :bg :slate-950 :p 12 :gap 8)
    (ui:canvas (:id "rich-canvas" :w 280 :h 140 :bg :slate-900)
      (ui:clip-rect (8 8 240 120)
        (ui:fill-path :indigo-500
          (ui:move-to 10 100)
          (ui:line-to 80 20)
          (ui:line-to 150 100)
          (ui:close-path))
        (ui:stroke-path :emerald-500 2.0
          (ui:move-to 10 60)
          (ui:quad-to 90 10 170 60)
          (ui:cubic-to 190 90 210 30 230 60))))
    (ui:hstack (:gap 8)
      (ui:div (:id "drag-src" :p 8 :bg :indigo-600
               :drag-value '(:item 1) :drag-label "Item 1")
        "Drag Source")
      (ui:div (:id "drop-dst" :p 8 :bg :slate-800
               :on-drop (lambda (ev) (declare (ignore ev)) nil))
        "Drop Target"))))

(test headless-canvas-paths-dnd-and-rich-clipboard
  (let ((view (make-instance 'rich-canvas-and-dnd-view))
        (clip-text nil)
        (clip-meta nil)
        (clip-img-bytes nil)
        (clip-img-fmt nil)
        (sample-png (make-array 8 :element-type '(unsigned-byte 8)
                                :initial-contents '(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A)))
        (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (ui:open-window view :title "Canvas Paths & Clipboard" :width 360 :height 260)
           (setf driver-thread
                 (bt:make-thread
                  (lambda ()
                    (unwind-protect
                         (when (wait-until (lambda () (rcd-rendered-p view)) :timeout 4.0)
                           ;; Rich clipboard text + metadata roundtrip
                           (ui:clipboard-write "hello-clip" :metadata "mime/custom")
                           (sleep 0.02)
                           (setf clip-text (ui:clipboard-read)
                                 clip-meta (ui:clipboard-read-metadata))
                           ;; Rich clipboard image bytes roundtrip
                           (ui:clipboard-write-image sample-png :format :png)
                           (sleep 0.02)
                           (multiple-value-bind (bytes fmt) (ui:clipboard-read-image)
                             (setf clip-img-bytes bytes
                                   clip-img-fmt fmt)))
                      (ui:quit)))
                  :name "rich-canvas-dnd-driver"))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is-true (rcd-rendered-p view))
    ;; GPUI's Linux headless backend returns None from read_from_clipboard (no display server);
    ;; on platforms with an active headless clipboard (e.g. macOS), assert exact roundtrip values.
    (when clip-text
      (is (string= "hello-clip" clip-text)))
    (when clip-meta
      (is (string= "mime/custom" clip-meta)))
    (when clip-img-bytes
      (is (eq :png clip-img-fmt))
      (is (equalp sample-png clip-img-bytes)))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 13. Nested WITH-BATCHED-UPDATES Across Two Mounted Views
;;; ---------------------------------------------------------------------------

(test headless-nested-batched-updates
  (let* ((a (make-instance 'child-pane-view :label "A-init"))
         (b (make-instance 'child-pane-view :label "B-init"))
         (parent (make-instance 'split-parent-view :pane-a a :pane-b b))
         (a-after nil)
         (b-after nil)
         (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (ui:open-window parent :title "Nested Batched Updates" :width 400 :height 200)
           (setf driver-thread
                 (bt:make-thread
                  (lambda ()
                    (unwind-protect
                         (when (wait-until (lambda ()
                                             (and (plusp (cp-render-count a))
                                                  (plusp (cp-render-count b))))
                                           :timeout 4.0)
                           (let ((a-before (cp-render-count a))
                                 (b-before (cp-render-count b)))
                             (ui:with-batched-updates
                               (setf (cp-label a) "A-next")
                               (ui:with-batched-updates
                                 (setf (cp-label b) "B-next")))
                             (wait-until (lambda ()
                                           (and (> (cp-render-count a) a-before)
                                                (> (cp-render-count b) b-before)))
                                         :timeout 4.0)
                             (setf a-after (- (cp-render-count a) a-before)
                                   b-after (- (cp-render-count b) b-before))))
                      (ui:quit)))
                  :name "nested-batch-driver"))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is (eql 1 a-after))
    (is (eql 1 b-after))
    (is (null ui:*last-callback-error*))))

;;; ---------------------------------------------------------------------------
;;; 14. Reusable Single-Line TEXT-INPUT View & Todo Integration
;;; ---------------------------------------------------------------------------

(ui:defview text-input-host-view ()
  ((input :initarg :input :accessor tih-input :reactive nil)
   (rendered-p :initform nil :accessor tih-rendered-p :reactive nil)))

(defmethod ui:render ((view text-input-host-view))
  (setf (tih-rendered-p view) t)
  (ui:vstack (:size :full :bg :slate-950 :p 16 :gap 12)
    (ui:mount (tih-input view) :w :full)))

(test headless-text-input-focus-edit-ime-and-submit
  (let* ((changes nil)
         (submitted nil)
         (input (ui:make-text-input
                 :id "headless-input"
                 :placeholder "Enter task"
                 :on-change (lambda (v) (push v changes))
                 :on-submit (lambda (v) (push v submitted))))
         (host (make-instance 'text-input-host-view :input input))
         (probe-summary nil)
         (focused-p nil)
         (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (let ((win (ui:open-window host :title "Text Input Headless" :width 420 :height 180)))
             (setf driver-thread
                   (bt:make-thread
                    (lambda ()
                      (unwind-protect
                           (when (wait-until (lambda ()
                                               (and (tih-rendered-p host)
                                                    (ui:view-mounted-p input)))
                                             :timeout 4.0)
                             (ui:focus-view win input)
                             (sleep 0.05)
                             (setf focused-p (ui:view-focused-p win input))
                             ;; Unicode text input via EntityInputHandler
                             (ui:dispatch-text-input win input "Buy λ-milk")
                             (wait-until (lambda () (string= "Buy λ-milk" (ui:text-input-value input)))
                                         :timeout 4.0)
                             ;; Select last 4 chars ("milk") with Shift+Left and replace via IME commit
                             (dotimes (i 4)
                               (ui:dispatch-key win "left" :modifiers '(:shift)))
                             (sleep 0.05)
                             (setf probe-summary
                                   (cl-gpui::%read-owned-c-string
                                    (cl-gpui.ffi:%gpui-window-probe-ime-queries
                                     (ui:window-id win)
                                     (ui:view-id input))))
                             (ui:dispatch-text-input win input "coffee")
                             (wait-until (lambda () (string= "Buy λ-coffee" (ui:text-input-value input)))
                                         :timeout 4.0)
                             ;; Submit via Enter
                             (ui:dispatch-key win "enter")
                             (wait-until (lambda () (not (null submitted))) :timeout 4.0))
                        (ui:quit)))
                    :name "text-input-headless-driver")))))))
    (when driver-thread (bt:join-thread driver-thread))
    (is-true focused-p)
    (is (string= "Buy λ-coffee" (ui:text-input-value input)))
    (is (member "Buy λ-milk" changes :test #'string=))
    (is (equal '("Buy λ-coffee") submitted))
    (is (stringp probe-summary))
    (is (search "sel=Some((6, 10, true))" probe-summary))
    (is (null ui:*last-callback-error*)))

  ;; Also verify todo-app uses text-input when cl-gpui/examples is loaded
  (when (find-package :cl-gpui/examples/todo)
    (let* ((todo-pkg (find-package :cl-gpui/examples/todo))
           (app (make-instance (find-symbol "TODO-APP" todo-pkg)))
           (inp (funcall (find-symbol "TODO-INPUT" todo-pkg) app)))
      (is (typep inp 'ui:text-input))
      (ui:on-text-input inp "  Ship text-input PR  ")
      (let ((cl-gpui::*current-event-actions* (list 0)))
        (cl-gpui::%handle-text-input-key-down
         inp (cl-gpui::make-event :kind :key-down :key "enter")))
      (let ((items (funcall (find-symbol "TODO-ITEMS" todo-pkg) app)))
        (is (= 1 (length items)))
        (is (string= "Ship text-input PR"
                     (funcall (find-symbol "TODO-ITEM-TITLE" todo-pkg) (first items))))
        (is (string= "" (ui:text-input-value inp)))))))

(test headless-text-input-ime-cancel-and-marked-selection
  (let* ((emoji (astral-string #x1F600))
         (prefix (concatenate 'string "a" emoji))
         (marked-str (concatenate 'string emoji "かな"))
         (input (ui:make-text-input :id "headless-ime-input" :value prefix))
         (host (make-instance 'text-input-host-view :input input))
         (probe-while-marked nil)
         (probe-after-cancel nil)
         (probe-after-commit nil)
         (selected-while-marked nil)
         (marked-while-marked nil)
         (driver-thread nil))
    (with-watchdog 8.0
      (lambda ()
        (ui:run-headless
         (lambda ()
           (let ((win (ui:open-window host :title "Text Input IME Bridge" :width 420 :height 180)))
             (setf driver-thread
                   (bt:make-thread
                    (lambda ()
                      (unwind-protect
                           (when (wait-until (lambda ()
                                               (and (tih-rendered-p host)
                                                    (ui:view-mounted-p input)))
                                             :timeout 4.0)
                             (ui:focus-view win input)
                             (sleep 0.05)
                             ;; 1. Mark "😀かな" with UTF-16 selection 2..4 ("かな") after "a😀" (3 UTF-16 units)
                             (ui:dispatch-text-mark win input marked-str
                                                    :selected-range-start 2
                                                    :selected-range-end 4)
                             (wait-until (lambda () (not (null (ui:text-input-marked-range input))))
                                         :timeout 4.0)
                             (setf selected-while-marked (ui:text-input-selected-text input)
                                   marked-while-marked (ui:text-input-marked-text input)
                                   probe-while-marked
                                   (cl-gpui::%read-owned-c-string
                                    (cl-gpui.ffi:%gpui-window-probe-ime-queries
                                     (ui:window-id win)
                                     (ui:view-id input))))
                             ;; 2. Cancel composition via Escape (Lisp-side clear without Rust unmark_text);
                             ;; Rust marked_text_range must report None rather than falling back to stale self.marked_text!
                             (ui:dispatch-key win "escape")
                             (wait-until (lambda () (null (ui:text-input-marked-range input)))
                                         :timeout 4.0)
                             (setf probe-after-cancel
                                   (cl-gpui::%read-owned-c-string
                                    (cl-gpui.ffi:%gpui-window-probe-ime-queries
                                     (ui:window-id win)
                                     (ui:view-id input))))
                             ;; 3. Mark again with non-empty selection and commit via replace_text_in_range;
                             ;; commit must replace the entire marked range (not just the selected clause).
                             (ui:dispatch-text-mark win input marked-str
                                                    :selected-range-start 2
                                                    :selected-range-end 4)
                             (wait-until (lambda () (not (null (ui:text-input-marked-range input))))
                                         :timeout 4.0)
                             (ui:dispatch-text-input win input "日本")
                             (wait-until (lambda ()
                                           (string= (concatenate 'string prefix "日本")
                                                    (ui:text-input-value input)))
                                         :timeout 4.0)
                             (setf probe-after-commit
                                   (cl-gpui::%read-owned-c-string
                                    (cl-gpui.ffi:%gpui-window-probe-ime-queries
                                     (ui:window-id win)
                                     (ui:view-id input)))))
                        (ui:quit)))
                    :name "text-input-ime-bridge-driver")))))))
    (when driver-thread (bt:join-thread driver-thread))
    ;; While marked: prefix "a😀" = 3 UTF-16 units; "😀かな" = 4 UTF-16 units -> marked 3..7, sel 5..7 ("かな")
    (is (string= "かな" selected-while-marked))
    (is (string= marked-str marked-while-marked))
    (is (stringp probe-while-marked))
    (is (search "marked=Some((3, 7))" probe-while-marked))
    (is (search "sel=Some((5, 7, false))" probe-while-marked))
    ;; After Escape cancel: Rust bridge must observe marked=None (no stale fallback!)
    (is (stringp probe-after-cancel))
    (is (search "marked=None" probe-after-cancel))
    ;; After commit: full marked span replaced by "日本", marked=None
    (is (string= (concatenate 'string prefix "日本") (ui:text-input-value input)))
    (is (stringp probe-after-commit))
    (is (search "marked=None" probe-after-commit))
    (is (null ui:*last-callback-error*))))
