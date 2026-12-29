(in-package #:cl-gpui)

;;; ---------------------------------------------------------------------------
;;; Portable UTF-8 Character <-> Byte Offset Utilities
;;; ---------------------------------------------------------------------------

(defun %char-utf8-length (ch)
  (let ((code (char-code ch)))
    (cond ((< code #x80) 1)
          ((< code #x800) 2)
          ;; dotcl's characters are UTF-16 code units (CHAR-CODE-LIMIT is #x10000), so a
          ;; code point above #xFFFF is a surrogate pair of two characters. Its four UTF-8
          ;; bytes are counted on the low surrogate: a byte offset after the pair then maps to
          ;; the character after it, and one before it to the high surrogate.
          #+dotcl ((<= #xD800 code #xDBFF) 0)
          #+dotcl ((<= #xDC00 code #xDFFF) 4)
          ((< code #x10000) 3)
          (t 4))))

(defun %string-utf8-byte-length (string &optional (start 0) (end (length string)))
  (let ((bytes 0)
        (limit (min end (length string))))
    (loop for i from (max 0 start) below limit
          do (incf bytes (%char-utf8-length (char string i))))
    bytes))

(defun %utf8-byte-index-to-char-index (string byte-index)
  "Convert a UTF-8 BYTE-INDEX into the corresponding Lisp character index in STRING."
  (let ((bytes 0)
        (len (length string)))
    (loop for i from 0 below len
          do (when (>= bytes byte-index)
               (return i))
             (incf bytes (%char-utf8-length (char string i)))
          finally (return len))))

;;; ---------------------------------------------------------------------------
;;; Portable UTF-16 Character <-> Code Unit Offset Utilities (for OS IME)
;;; ---------------------------------------------------------------------------

(defun %char-utf16-length (ch)
  (if (>= (char-code ch) #x10000) 2 1))

(defun %string-utf16-length (string &optional (start 0) (end (length string)))
  (let ((units 0)
        (limit (min end (length string))))
    (loop for i from (max 0 start) below limit
          do (incf units (%char-utf16-length (char string i))))
    units))

(defun %char-index-to-utf16-index (string char-index)
  "Convert Lisp CHAR-INDEX in STRING to UTF-16 code-unit offset."
  (%string-utf16-length string 0 (max 0 (min char-index (length string)))))

(defun %utf16-index-to-char-index (string utf16-index)
  "Convert UTF-16 code-unit offset UTF16-INDEX into the nearest Lisp character index in STRING."
  (let ((units 0)
        (target (max 0 utf16-index))
        (len (length string)))
    (loop for i from 0 below len
          do (when (>= units target)
               (return i))
             (incf units (%char-utf16-length (char string i)))
          finally (return len))))

;;; ---------------------------------------------------------------------------
;;; Rich Multi-Span Styled Text
;;; ---------------------------------------------------------------------------

(defstruct (text-run-spec (:constructor %make-text-run-spec))
  "A styled span within a STYLED-TEXT or canvas DRAW-TEXT string.
LENGTH is in Lisp characters unless BYTE-LENGTH is explicitly provided."
  (length 0 :type fixnum)
  (byte-length nil :type (or null fixnum))
  (color :white)
  (bg nil)
  (font-family nil :type (or null string))
  (font-weight :normal)
  (font-style :normal)
  (underline nil)
  (underline-wavy nil :type boolean)
  (underline-thickness 1.0f0 :type single-float)
  (strikethrough nil)
  (strikethrough-thickness 1.0f0 :type single-float))

(defun text-run (length &key (color :white) bg font-family (font-weight :normal)
                          (font-style :normal) underline underline-wavy
                          (underline-thickness 1.0f0) strikethrough
                          (strikethrough-thickness 1.0f0) byte-length)
  "Construct a TEXT-RUN-SPEC covering LENGTH characters (or BYTE-LENGTH UTF-8 bytes)."
  (%make-text-run-spec
   :length (or length 0)
   :byte-length byte-length
   :color color
   :bg bg
   :font-family font-family
   :font-weight font-weight
   :font-style font-style
   :underline underline
   :underline-wavy (not (null underline-wavy))
   :underline-thickness (%float underline-thickness)
   :strikethrough strikethrough
   :strikethrough-thickness (%float strikethrough-thickness)))

(defun %emit-text-runs (add-run-fn ptr text runs)
  "Emit RUNS onto foreign node PTR, converting Lisp character lengths to UTF-8 byte lengths."
  (let ((char-pos 0)
        (str-len (length text)))
    (dolist (run runs)
      (let* ((byte-len
               (if (text-run-spec-byte-length run)
                   (text-run-spec-byte-length run)
                   (let* ((end (min str-len (+ char-pos (text-run-spec-length run))))
                          (bl (%string-utf8-byte-length text char-pos end)))
                     (setf char-pos end)
                     bl)))
             (fg (coerce-color (text-run-spec-color run)))
             (bg (when (text-run-spec-bg run) (coerce-color (text-run-spec-bg run))))
             (ul (when (text-run-spec-underline run)
                   (coerce-color (if (eq (text-run-spec-underline run) t)
                                     (text-run-spec-color run)
                                     (text-run-spec-underline run)))))
             (st (when (text-run-spec-strikethrough run)
                   (coerce-color (if (eq (text-run-spec-strikethrough run) t)
                                     (text-run-spec-color run)
                                     (text-run-spec-strikethrough run)))))
             (fam (text-run-spec-font-family run)))
        (flet ((call-it (fam-ptr)
                 (funcall add-run-fn
                          ptr
                          byte-len
                          (color-r fg) (color-g fg) (color-b fg) (color-a fg)
                          (not (null bg))
                          (if bg (color-r bg) 0.0f0)
                          (if bg (color-g bg) 0.0f0)
                          (if bg (color-b bg) 0.0f0)
                          (if bg (color-a bg) 0.0f0)
                          fam-ptr
                          (%encode-font-weight (text-run-spec-font-weight run))
                          (%encode-font-style (text-run-spec-font-style run))
                          (not (null ul))
                          (if ul (color-r ul) 0.0f0)
                          (if ul (color-g ul) 0.0f0)
                          (if ul (color-b ul) 0.0f0)
                          (if ul (color-a ul) 0.0f0)
                          (text-run-spec-underline-wavy run)
                          (text-run-spec-underline-thickness run)
                          (not (null st))
                          (if st (color-r st) 0.0f0)
                          (if st (color-g st) 0.0f0)
                          (if st (color-b st) 0.0f0)
                          (if st (color-a st) 0.0f0)
                          (text-run-spec-strikethrough-thickness run))))
          (if fam
              (cffi:with-foreign-string (c-fam fam :encoding :utf-8)
                (call-it c-fam))
              (call-it (cffi:null-pointer))))))))

;;; ---------------------------------------------------------------------------
;;; Synchronous Text Shaping, Measurement & Hit-Testing
;;; ---------------------------------------------------------------------------

(defun %optional-window-id (window-or-id)
  (cond ((null window-or-id) 0)
        ((integerp window-or-id) window-or-id)
        (t (window-id window-or-id))))

(defun measure-text (text &key window (font-family "") (font-size 14)
                            (weight :normal) (style :normal))
  "Shape single-line TEXT with GPUI's text system and return
(values width ascent descent line-height) in pixels."
  (unless (running-p)
    (error 'gpui-not-running-error))
  (cffi:with-foreign-objects ((w :float) (asc :float) (desc :float))
    (%check-ffi-status
     (cl-gpui.ffi:%gpui-measure-text (%optional-window-id window)
                                     (princ-to-string text)
                                     (or font-family "")
                                     (%float font-size)
                                     (%encode-font-weight weight)
                                     (%encode-font-style style)
                                     w asc desc)
     'measure-text)
    (let ((width (cffi:mem-ref w :float))
          (ascent (cffi:mem-ref asc :float))
          (descent (cffi:mem-ref desc :float)))
      (values width ascent descent (+ ascent descent)))))

(defun text-x-for-index (text char-index &key window (font-family "") (font-size 14)
                                           (weight :normal) (style :normal))
  "Return the horizontal pixel coordinate for Lisp CHAR-INDEX within single-line TEXT."
  (unless (running-p)
    (error 'gpui-not-running-error))
  (let* ((str (princ-to-string text))
         (byte-idx (%string-utf8-byte-length str 0 char-index)))
    (cffi:with-foreign-object (out-x :float)
      (%check-ffi-status
       (cl-gpui.ffi:%gpui-text-x-for-index (%optional-window-id window)
                                           str
                                           (or font-family "")
                                           (%float font-size)
                                           (%encode-font-weight weight)
                                           (%encode-font-style style)
                                           byte-idx
                                           out-x)
       'text-x-for-index)
      (cffi:mem-ref out-x :float))))

(defun text-index-for-x (text x &key window (font-family "") (font-size 14)
                                  (weight :normal) (style :normal))
  "Return the nearest Lisp character index within single-line TEXT for pixel offset X."
  (unless (running-p)
    (error 'gpui-not-running-error))
  (let ((str (princ-to-string text)))
    (cffi:with-foreign-object (out-idx :size)
      (%check-ffi-status
       (cl-gpui.ffi:%gpui-text-index-for-x (%optional-window-id window)
                                           str
                                           (or font-family "")
                                           (%float font-size)
                                           (%encode-font-weight weight)
                                           (%encode-font-style style)
                                           (%float x)
                                           out-idx)
       'text-index-for-x)
      (%utf8-byte-index-to-char-index str (cffi:mem-ref out-idx :size)))))
