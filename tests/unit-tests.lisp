(in-package #:cl-gpui/tests)

(in-suite unit-suite)

(defun approx= (a b &optional (eps 1.0e-3))
  (< (abs (- a b)) eps))

(test color-coercion
  (let ((c1 (ui:coerce-color #xff8000)))
    (is (approx= (ui:color-r c1) 1.0f0))
    (is (approx= (ui:color-g c1) (/ 128.0f0 255.0f0)))
    (is (approx= (ui:color-b c1) 0.0f0))
    (is (approx= (ui:color-a c1) 1.0f0)))
  (let ((c2 (ui:coerce-color "#11223380")))
    (is (approx= (ui:color-r c2) (/ #x11 255.0f0)))
    (is (approx= (ui:color-g c2) (/ #x22 255.0f0)))
    (is (approx= (ui:color-b c2) (/ #x33 255.0f0)))
    (is (approx= (ui:color-a c2) (/ #x80 255.0f0))))
  (let ((c3 (ui:coerce-color :indigo-600)))
    (is (ui:color-p c3))
    (is (approx= (ui:color-a c3) 1.0f0)))
  (let ((c4 (ui:with-alpha :white 0.25)))
    (is (approx= (ui:color-r c4) 1.0f0))
    (is (approx= (ui:color-a c4) 0.25f0)))
  (let ((c5 (ui:hsla 0 1.0 0.5)))
    (is (approx= (ui:color-r c5) 1.0f0))
    (is (approx= (ui:color-g c5) 0.0f0))
    (is (approx= (ui:color-b c5) 0.0f0)))
  (signals ui:gpui-error
    (ui:coerce-color :not-a-real-color)))

(test length-coercion
  (let ((l-px (ui:coerce-length 42))
        (l-rem (ui:coerce-length (ui:rems 1.5)))
        (l-pct (ui:coerce-length (ui:pct 50)))
        (l-full (ui:coerce-length :full))
        (l-auto (ui:coerce-length :auto)))
    (is (= 1 (ui:length-spec-tag l-px)))
    (is (approx= 42.0f0 (ui:length-spec-value l-px)))
    (is (= 2 (ui:length-spec-tag l-rem)))
    (is (approx= 1.5f0 (ui:length-spec-value l-rem)))
    (is (= 3 (ui:length-spec-tag l-pct)))
    (is (approx= 0.5f0 (ui:length-spec-value l-pct)))
    (is (= 3 (ui:length-spec-tag l-full)))
    (is (approx= 1.0f0 (ui:length-spec-value l-full)))
    (is (= 0 (ui:length-spec-tag l-auto)))))

(test utf8-offset-conversions
  (let ((s (format nil "~C~C~C" (code-char #x03BB) (code-char #x2192) (code-char #x03B1))))
    ;; λ (2 bytes) + → (3 bytes) + α (2 bytes) = 7 UTF-8 bytes
    (is (= 3 (length s)))
    (is (= 7 (cl-gpui::%string-utf8-byte-length s)))
    (is (= 2 (cl-gpui::%string-utf8-byte-length s 0 1)))
    (is (= 5 (cl-gpui::%string-utf8-byte-length s 0 2)))
    (is (= 0 (cl-gpui::%utf8-byte-index-to-char-index s 0)))
    (is (= 1 (cl-gpui::%utf8-byte-index-to-char-index s 2)))
    (is (= 2 (cl-gpui::%utf8-byte-index-to-char-index s 5)))
    (is (= 3 (cl-gpui::%utf8-byte-index-to-char-index s 7)))))

(test dsl-tree-construction-and-flattening
  (let* ((items '("alpha" "beta"))
         (tree (ui:vstack (:id "root" :gap 8 :bg :slate-900)
                 (ui:text "Header ~D" 1)
                 nil
                 (loop for item in items
                       collect (ui:div (:p 4) item))
                 (ui:spacer)
                 (ui:button (:bg :emerald-500) "Go"))))
    (is (typep tree 'ui:div-node))
    (is (eq :col (getf (cl-gpui::div-node-props tree) :flex)))
    (is (string= "root" (getf (cl-gpui::div-node-props tree) :id)))
    (is (= 5 (length (cl-gpui::div-node-children tree))))
    (is (string= "Header 1"
                 (cl-gpui::text-node-content (first (cl-gpui::div-node-children tree)))))
    (let ((btn (fifth (cl-gpui::div-node-children tree))))
      (is (eq :emerald-500 (getf (cl-gpui::div-node-props btn) :bg)))
      (is (eq :pointer (getf (cl-gpui::div-node-props btn) :cursor))))))

(test advanced-dsl-primitives-construct
  (let* ((st (ui:styled-text "hello world"
               :color :white
               :runs (list (ui:text-run 5 :color :indigo-500 :font-weight :bold :underline :red :underline-wavy t)
                           (ui:text-run 6 :color :slate-300 :font-style :italic))))
         (cv (ui:canvas (:id "c1" :size :full)
               (ui:fill-rect 0 0 10 20 :red :radius :sm)
               nil
               (list (ui:stroke-line 0 0 10 10 :white :width 2)
                     (ui:draw-text 4 4 "hi" :color :white))))
         (ul (ui:uniform-list (:id "u1" :count 5000 :size :full)
               (lambda (i) (ui:text "~D" i))))
         (an (ui:anchored (:x 12 :y 34 :anchor :bottom-right :priority 5)
               (ui:div () "Popup")))
         (im (ui:img (:src "logo.png" :fit :cover :w 64 :h 64)))
         (sv (ui:svg (:path "icon.svg" :size 16 :color :white))))
    (is (typep st 'ui:styled-text-node))
    (is (= 2 (length (cl-gpui::styled-text-node-runs st))))
    (is (typep cv 'ui:canvas-node))
    (is (= 3 (length (cl-gpui::canvas-node-commands cv))))
    (is (typep ul 'ui:uniform-list-node))
    (is (= 5000 (cl-gpui::uniform-list-node-count ul)))
    (is (typep an 'ui:anchored-node))
    (is (eq :bottom-right (cl-gpui::anchored-node-anchor an)))
    (is (typep im 'ui:img-node))
    (is (eq :cover (cl-gpui::img-node-object-fit im)))
    (is (typep sv 'ui:svg-node))))

(ui:defview sample-reactive-view ()
  ((count :initarg :count :initform 0 :accessor sample-count)
   (internal :initform 0 :accessor sample-internal :reactive nil)))

(test defview-reactive-batching
  (let ((v (make-instance 'sample-reactive-view :count 10))
        (notify-count 0))
    (is (typep v 'ui:view))
    (setf (cl-gpui::%view-id v) 999
          (cl-gpui::%view-mounted-p v) t)
    (let ((cl-gpui::*batching-updates-p* t)
          (cl-gpui::*batched-views* nil))
      (incf (sample-count v))
      (incf (sample-count v))
      (incf (sample-internal v))
      (is (= 12 (sample-count v)))
      (is (= 1 (sample-internal v)))
      (setf notify-count (length cl-gpui::*batched-views*))
      (is (= 1 notify-count)))))

(test nested-with-batched-updates-and-nonlocal-exit
  (let ((view-a (make-instance 'sample-reactive-view :count 1))
        (view-b (make-instance 'sample-reactive-view :count 2))
        (invalidated nil))
    (setf (cl-gpui::%view-id view-a) 1001
          (cl-gpui::%view-mounted-p view-a) t
          (cl-gpui::%view-id view-b) 1002
          (cl-gpui::%view-mounted-p view-b) t)
    (let ((cl-gpui::*view-notifier* (lambda (v) (push v invalidated))))
      ;; Nested batches: outer notifies A, inner notifies B (and A again).
      ;; Neither may be invalidated until the outermost batch exits; both must
      ;; then be invalidated exactly once.
      (multiple-value-bind (r1 r2)
          (ui:with-batched-updates
            (incf (sample-count view-a))
            (is (null invalidated))
            (ui:with-batched-updates
              (incf (sample-count view-b))
              (ui:notify view-a)
              (is (null invalidated)))
            ;; Still inside outer batch after inner unwinds: no flushes yet!
            (is (null invalidated))
            (values :ok 42))
        (is (eq :ok r1))
        (is (= 42 r2)))
      (is (= 2 (length invalidated)))
      (is (= 1 (count view-a invalidated :test #'eq)))
      (is (= 1 (count view-b invalidated :test #'eq)))
      (is (null cl-gpui::*batching-updates-p*))
      (is (null cl-gpui::*batched-views*))

      ;; Nonlocal exit from inner batch caught inside outer batch preserves B
      ;; and still defers flushing until outer batch exits.
      (setf invalidated nil)
      (ui:with-batched-updates
        (ui:notify view-a)
        (block inner-escape
          (ui:with-batched-updates
            (ui:notify view-b)
            (return-from inner-escape :escaped)))
        (is (null invalidated)))
      (is (= 2 (length invalidated)))
      (is (= 1 (count view-a invalidated :test #'eq)))
      (is (= 1 (count view-b invalidated :test #'eq)))

      ;; Nonlocal exit (signaled error) unwinding through nested and outer batches
      ;; must still flush both views exactly once and reset batch state.
      (setf invalidated nil)
      (signals simple-error
        (ui:with-batched-updates
          (ui:notify view-a)
          (ui:with-batched-updates
            (ui:notify view-b)
            (error "boom inside nested batch"))))
      (is (= 2 (length invalidated)))
      (is (= 1 (count view-a invalidated :test #'eq)))
      (is (= 1 (count view-b invalidated :test #'eq)))
      (is (null cl-gpui::*batching-updates-p*))
      (is (null cl-gpui::*batched-views*)))))

(test linear-gradient-and-menus
  (let ((grad (ui:linear-gradient 135 :indigo-600 :emerald-500 :from-pct 0.1 :to-pct 0.9)))
    (is (typep grad 'cl-gpui::linear-gradient-spec))
    (is (approx= 135.0f0 (cl-gpui::linear-gradient-spec-angle grad)))
    (is (approx= 0.1f0 (cl-gpui::linear-gradient-spec-from-pct grad)))
    (is (approx= 0.9f0 (cl-gpui::linear-gradient-spec-to-pct grad))))
  (let* ((m (ui:menu "File"
              (ui:menu-item "New" (lambda () nil))
              nil
              (ui:menu-separator)
              (list (ui:menu-item "Save" (lambda () nil) :checked t :disabled nil)
                    (ui:menu "Recent"
                      (ui:menu-item "init.lisp" (lambda () nil)))))))
    (is (typep m 'cl-gpui::menu-spec))
    (is (string= "File" (cl-gpui::menu-spec-name m)))
    (is (= 4 (length (cl-gpui::menu-spec-items m))))
    (is (typep (second (cl-gpui::menu-spec-items m)) 'cl-gpui::menu-separator-spec))
    (is (typep (fourth (cl-gpui::menu-spec-items m)) 'cl-gpui::menu-spec)))
  (signals ui:gpui-error
    (ui:menu "Bad" :not-a-menu-item)))

(test abi-mismatch-condition-and-line-splitting
  (let ((c (make-condition 'ui:gpui-abi-mismatch :expected 2 :actual 1)))
    (is (= 2 (ui:gpui-abi-expected c)))
    (is (= 1 (ui:gpui-abi-actual c)))
    (is (search "expects ABI 2" (princ-to-string c))))
  (is (equal '("/tmp/a.txt" "/tmp/b.txt")
             (cl-gpui::%split-nonempty-lines (format nil "/tmp/a.txt~%/tmp/b.txt~%"))))
  (is (null (cl-gpui::%split-nonempty-lines ""))))

(test canvas-paths-clipping-and-drag-payloads
  (let* ((cv (ui:canvas (:size :full)
               (ui:clip-rect (10 20 100 80)
                 (ui:fill-path :indigo-500
                   (ui:move-to 0 0)
                   (ui:line-to 40 0)
                   (ui:quad-to 60 20 40 40)
                   (ui:cubic-to 30 50 10 50 0 40)
                   (ui:close-path))
                 (ui:stroke-path :emerald-500 2.5
                   (list (ui:move-to 0 10)
                         (ui:line-to 50 10))))))
         (cmds (cl-gpui::canvas-node-commands cv))
         (clip (first cmds)))
    (is (= 1 (length cmds)))
    (is (typep clip 'cl-gpui::clip-rect-cmd))
    (is (= 2 (length (cl-gpui::clip-rect-cmd-commands clip))))
    (let ((p1 (first (cl-gpui::clip-rect-cmd-commands clip)))
          (p2 (second (cl-gpui::clip-rect-cmd-commands clip))))
      (is-true (cl-gpui::draw-path-cmd-fill-p p1))
      (is (= 5 (length (cl-gpui::draw-path-cmd-ops p1))))
      (is-false (cl-gpui::draw-path-cmd-fill-p p2))
      (is (approx= 2.5f0 (cl-gpui::draw-path-cmd-stroke-width p2)))))
  (let* ((val '(:card 42 "Alpha"))
         (pid (cl-gpui::%register-drag-payload val)))
    (is (equal val (cl-gpui::%lookup-drag-payload pid)))))

(test library-path-directory-override-normalization
  (let* ((lib-name (cl-gpui.ffi::%platform-library-name))
         (tmp-dir (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "cl-gpui-libpath-test-~D/" (get-universal-time))
                                    (uiop:temporary-directory))))
         (lib-file (merge-pathnames lib-name tmp-dir))
         (dir-with-slash (uiop:native-namestring tmp-dir))
         (dir-without-slash (string-right-trim '(#\/ #\\) dir-with-slash))
         (file-str (uiop:native-namestring lib-file))
         (orig-env (uiop:getenv "CL_GPUI_LIB_PATH")))
    (ensure-directories-exist lib-file)
    (unwind-protect
         (progn
           (with-open-file (out lib-file :direction :output :if-exists :supersede)
             (write-line "placeholder" out))
           (let ((expected (truename lib-file)))
             ;; Directory with trailing slash
             (setf (uiop:getenv "CL_GPUI_LIB_PATH") dir-with-slash)
             (is (equal expected (cl-gpui.ffi:find-gpui-library-path)))
             ;; Directory without trailing slash
             (setf (uiop:getenv "CL_GPUI_LIB_PATH") dir-without-slash)
             (is (equal expected (cl-gpui.ffi:find-gpui-library-path)))
             ;; Explicit file path
             (setf (uiop:getenv "CL_GPUI_LIB_PATH") file-str)
             (is (equal expected (cl-gpui.ffi:find-gpui-library-path)))))
      (setf (uiop:getenv "CL_GPUI_LIB_PATH") (or orig-env ""))
      (ignore-errors (uiop:delete-file-if-exists lib-file))
      (ignore-errors (uiop:delete-empty-directory tmp-dir)))))

(test utf16-offset-conversions
  (let ((s (concatenate 'string "a" (string (code-char #x03BB)) (astral-string #x1F600) "b")))
    ;; a (1) + λ (1) + 😀 (2) + b (1) = 5 UTF-16 code units, 4 Lisp chars
    ;; (5 on dotcl, whose characters are UTF-16 code units: there the two indexes agree)
    #-dotcl
    (progn
      (is (= 4 (length s)))
      (is (= 5 (cl-gpui::%string-utf16-length s)))
      (is (= 0 (cl-gpui::%char-index-to-utf16-index s 0)))
      (is (= 1 (cl-gpui::%char-index-to-utf16-index s 1)))
      (is (= 2 (cl-gpui::%char-index-to-utf16-index s 2)))
      (is (= 4 (cl-gpui::%char-index-to-utf16-index s 3)))
      (is (= 5 (cl-gpui::%char-index-to-utf16-index s 4)))
      (is (= 0 (cl-gpui::%utf16-index-to-char-index s 0)))
      (is (= 2 (cl-gpui::%utf16-index-to-char-index s 2)))
      (is (= 3 (cl-gpui::%utf16-index-to-char-index s 4)))
      (is (= 4 (cl-gpui::%utf16-index-to-char-index s 5))))
    #+dotcl
    (progn
      (is (= 5 (length s)))
      (is (= 5 (cl-gpui::%string-utf16-length s)))
      (dotimes (i 6)
        (is (= i (cl-gpui::%char-index-to-utf16-index s i)))
        (is (= i (cl-gpui::%utf16-index-to-char-index s i)))))
    ;; UTF-8: a (1) + λ (2) + 😀 (4) + b (1) = 8 bytes, the same on every implementation
    (is (= 8 (cl-gpui::%string-utf8-byte-length s)))
    (is (= 7 (cl-gpui::%string-utf8-byte-length s 0 (1- (length s)))))
    (is (= (1- (length s)) (cl-gpui::%utf8-byte-index-to-char-index s 7)))
    (is (= 2 (cl-gpui::%utf8-byte-index-to-char-index s 3)))))

(defun %make-key-ev (key &key modifiers)
  (cl-gpui::make-event :kind :key-down :key key :modifiers modifiers))

(defun %send-key (input key &key modifiers)
  (let ((cl-gpui::*current-event-actions* (list 0)))
    (cl-gpui::%handle-text-input-key-down input (%make-key-ev key :modifiers modifiers))))

(test text-input-editing-selection-clipboard-and-ime
  (let* ((changes nil)
         (submits nil)
         (clip-buf "")
         (cl-gpui::*text-input-clipboard-reader* (lambda () clip-buf))
         (cl-gpui::*text-input-clipboard-writer* (lambda (s) (setf clip-buf s)))
         (shortcut-mod #+darwin '(:platform) #-darwin '(:control))
         (input (ui:make-text-input
                 :value (format nil "hello~%world")
                 :placeholder "Type here"
                 :on-change (lambda (v) (push v changes))
                 :on-submit (lambda (v) (push v submits)))))
    ;; Single-line sanitization on init + cursor at end
    (is (string= "helloworld" (ui:text-input-value input)))
    (is (= 10 (ui:text-input-cursor input)))
    (is (null (ui:text-input-selection input)))

    ;; Focus & blur
    (ui:on-focus input)
    (is-true (ui:text-input-focused-p input))
    (is (typep (ui:render input) 'ui:div-node))

    ;; Cursor movement + insertion
    (is-true (%send-key input "home"))
    (is (= 0 (ui:text-input-cursor input)))
    (dotimes (i 5) (%send-key input "right"))
    (is (= 5 (ui:text-input-cursor input)))
    (ui:on-text-input input " ")
    (is (string= "hello world" (ui:text-input-value input)))
    (is (= 6 (ui:text-input-cursor input)))
    (is (string= "hello world" (first changes)))

    ;; Word movement + Shift selection + Copy / Cut / Paste
    (is-true (%send-key input "right" :modifiers '(:alt :shift)))
    (is (string= "world" (ui:text-input-selected-text input)))
    (is-true (%send-key input "c" :modifiers shortcut-mod))
    (is (string= "world" clip-buf))
    (is-true (%send-key input "x" :modifiers shortcut-mod))
    (is (string= "hello " (ui:text-input-value input)))
    (is (string= "" (ui:text-input-selected-text input)))
    (setf clip-buf (format nil "GPUI~%λ"))
    (is-true (%send-key input "v" :modifiers shortcut-mod))
    (is (string= "hello GPUIλ" (ui:text-input-value input)))

    ;; Select all + backspace deletion
    (is-true (%send-key input "a" :modifiers shortcut-mod))
    (is (string= "hello GPUIλ" (ui:text-input-selected-text input)))
    (is-true (%send-key input "backspace"))
    (is (string= "" (ui:text-input-value input)))

    ;; Printable keys return NIL so GPUI forwards them to EntityInputHandler
    (is-false (%send-key input "a"))

    ;; Unicode (including astral emoji = 2 UTF-16 units) + IME composition lifecycle
    (let ((emoji (astral-string #x1F600)))
      (ui:on-text-input input (concatenate 'string "a" emoji))
      (is (string= (concatenate 'string "a" emoji) (ui:text-input-value input)))
      ;; UTF-16 cursor is at 3 (1 for 'a' + 2 for emoji)
      (multiple-value-bind (s e rev) (ui:selected-text-range input)
        (is (= 3 s))
        (is (= 3 e))
        (is-false rev))
      ;; Begin IME composition ("にほん")
      (ui:on-text-mark input "にほん")
      (is (string= "にほん" (ui:text-input-marked-text input)))
      (multiple-value-bind (ms me) (ui:marked-text-range input)
        (is (= 3 ms))
        (is (= 6 me)))
      (multiple-value-bind (txt adj-s adj-e) (ui:text-for-range input 3 6)
        (is (string= "にほん" txt))
        (is (= 3 adj-s))
        (is (= 6 adj-e)))
      ;; Render with active marked-range builds underline runs without error
      (is (typep (ui:render input) 'ui:div-node))
      ;; Commit IME text ("日本") replaces marked range rather than appending
      (ui:on-text-input input "日本")
      (is (null (ui:text-input-marked-range input)))
      (multiple-value-bind (ms me handled-p) (ui:marked-text-range input)
        (is (null ms))
        (is (null me))
        (is-true handled-p))
      (is (string= (concatenate 'string "a" emoji "日本") (ui:text-input-value input)))
      ;; IME mark with non-empty UTF-16 selection relative to marked text containing an astral char
      (ui:on-text-mark input (concatenate 'string emoji "かな")
                       :selected-range-start 2
                       :selected-range-end 4)
      (is (string= "かな" (ui:text-input-selected-text input)))
      ;; Escape cancels active composition and explicitly reports no marked range
      (is-true (%send-key input "escape"))
      (is (null (ui:text-input-marked-range input)))
      (multiple-value-bind (ms me handled-p) (ui:marked-text-range input)
        (is (null ms))
        (is (null me))
        (is-true handled-p))
      (is (string= (concatenate 'string "a" emoji "日本") (ui:text-input-value input))))

    ;; Enter submits current value
    (is-true (%send-key input "enter"))
    (is (= 1 (length submits)))
    (is (string= (ui:text-input-value input) (first submits)))

    ;; Blur clears focus
    (ui:on-blur input)
    (is-false (ui:text-input-focused-p input))))
