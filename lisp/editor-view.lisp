;;;; Reusable standalone Editor UI widget (generix.editor:ui-editor-view)
;;;; Backed by editor-core: full Lisp/text syntax highlighting, line-number
;;;; gutter, soft-wrap, mouse drag selection, /search, Evil visual yank to
;;;; Wayland clipboard, and optional read-only preview mode.

(in-package #:generix.editor)

;; Scope syntax decorations to the view being painted, even when several
;; editor widgets share the same buffer.
(defmethod generix.ui:ui-render :around ((view editor-core) canvas theme root)
  (setf (%editor-scale-fp view) (canvas-scale-fp canvas))
  (let ((*rendering-editor* view))
    (call-next-method)))

(defclass ui-editor-view (generix.ui:ui-node editor-core)
  ((buffer :initarg :buffer :accessor editor-view-buffer)
   (read-only-p :initarg :read-only-p :initform t :accessor editor-view-read-only-p)
   (read-only-message :initarg :read-only-message :initform "Read-only preview"
                      :reader editor-view-read-only-message)
   (on-save :initarg :on-save :initform nil :accessor editor-view-on-save)
   (on-status :initarg :on-status :initform nil :accessor editor-view-on-status)
   (scroll-remainder-y :initform 0.0f0 :accessor %ev-scroll-remainder-y))
  (:default-initargs :focusable-p t :weight 1 :min-w 160 :min-h 120 :mode :normal)
  (:documentation "An embedded editor with an optional read-only view and host callbacks."))

(setf (documentation 'editor-view-buffer 'function) "Return the buffer displayed by this editor view."
      (documentation 'editor-view-read-only-p 'function) "True when the view prevents edits and saves."
      (documentation 'editor-view-on-save 'function) "Return the optional function called with the buffer after a successful save."
      (documentation 'editor-view-on-status 'function) "Return the optional function receiving status messages from this view.")

(defmethod editor-current-buffer ((view ui-editor-view))
  (editor-view-buffer view))

(defun sync-editor-view-label (view)
  (let* ((buf (and (slot-boundp view 'buffer) (editor-view-buffer view)))
         (lines (and buf (buffer-lines buf))))
    (setf (generix.ui:ui-label-text view)
          (if (and lines (plusp (length lines))) (aref lines 0) ""))))

(defmethod initialize-instance :after ((view ui-editor-view) &key)
  (unless (and (slot-boundp view 'buffer) (editor-view-buffer view))
    (setf (editor-view-buffer view) (make-editor-buffer :name "*preview*" :text "")))
  (sync-editor-view-label view))

(defmethod (setf editor-view-buffer) :after (buf (view ui-editor-view))
  (declare (ignore buf))
  (sync-editor-view-label view)
  (generix.ui:ui-invalidate view))

(defmethod (setf editor-view-read-only-p) :after (ro (view ui-editor-view))
  (when ro (setf (editor-mode view) :normal))
  (generix.ui:ui-invalidate view))

(defmethod (setf editor-status-message) :after (text (view ui-editor-view))
  (when (and (editor-view-on-status view) (plusp (length text)))
    (funcall (editor-view-on-status view) text))
  (generix.ui:ui-invalidate view))

(defmethod editor-ex-command ((view ui-editor-view) cmd arg win eng)
  (declare (ignore win eng))
  (let ((trimmed (string-trim '(#\Space #\Tab) (or cmd ""))))
    (cond
      ((or (string= trimmed "w") (string= trimmed "write") (string= trimmed "wq"))
       ;; The host owns the pathname and the post-save callback. An alternate
       ;; filename must never fall through to a write on the visited file.
       (when (plusp (length arg))
         (setf (editor-status-message view) "Save As is unavailable in this embedded editor.")
         (return-from editor-ex-command t))
       (if (editor-view-read-only-p view)
           (setf (editor-status-message view) (editor-view-read-only-message view))
           (handler-case (buffer-save (editor-view-buffer view))
             (error (c) (setf (editor-status-message view) (format nil "Save failed: ~A" c)))
             (:no-error (path)
               (declare (ignore path))
               (setf (editor-status-message view) "Saved")
               (when (editor-view-on-save view)
                 (funcall (editor-view-on-save view) (editor-view-buffer view))))))
       t)
      (t (call-next-method)))))

(defconstant +ev-row-h+ 20)
(defconstant +ev-gutter+ 40)

(defun ev-visible-rows (view) (max 1 (floor (- (generix.ui:ui-h view) 8) +ev-row-h+)))
(defun ev-visible-cols (view)
  (max 8 (%editor-columns (- (generix.ui:ui-w view) +ev-gutter+ 8) :mono-small (%editor-scale-fp view))))

(defun ev-wrap-cols (view &optional (visible (ev-visible-cols view)))
  (setf (editor-wrap-cols view)
        (and (editor-line-wrap-p) (> (generix.ui:ui-w view) (+ +ev-gutter+ 24))
             (max 8 (1- visible)))))

(defun ev-display-rows (view &optional (extra 0))
  (buffer-display-rows (editor-view-buffer view) (+ (ev-visible-rows view) extra) (ev-wrap-cols view)))

(defun ev-reveal-cursor (view)
  (let ((visible (ev-visible-cols view)))
    (buffer-reveal-cursor (editor-view-buffer view) (ev-visible-rows view) (ev-wrap-cols view visible) visible)))

(defmethod generix.ui:ui-measure ((view ui-editor-view) w h)
  (declare (ignore w h))
  (values (generix.ui:ui-min-w view) (generix.ui:ui-min-h view)))

(defmethod generix.ui:ui-pointer-action ((view ui-editor-view) (button (eql 272)))
  (values :focus (if (editor-view-read-only-p view)
                     "Select text · /search · y yank"
                     "Edit buffer · /search · :w save")))

(defmethod generix.ui:ui-render ((view ui-editor-view) c theme root)
  (let* ((b (editor-view-buffer view))
         (lines (buffer-lines b))
         (x (generix.ui:ui-draw-x view root))
         (y (generix.ui:ui-draw-y view root))
         (w (generix.ui:ui-w view))
         (h (generix.ui:ui-h view))
         (r (theme-chrome-ramp theme))
         (step (max 1 (canvas-measure-text c "M" :font :mono-small)))
         (cw (ev-visible-cols view))
         (cols (ev-wrap-cols view cw))
         (vis-rows (ev-visible-rows view))
         (scroll (if cols 0 (buffer-scroll-col b)))
         (text-x (+ x +ev-gutter+))
         (focused (eq view (generix.ui:ui-focused-node root)))
         (mode (editor-mode view))
         (cursor-line (buffer-cursor-line b))
         (cursor-col (buffer-cursor-col b))
         (pattern (editor-search-pattern view))
         (selected (bevel-ramp-base (theme-active-ramp theme))))
    (canvas-fill-bevel-rect c x y w h (theme-well-base theme) (bevel-ramp-hi r) (bevel-ramp-lo r)
                            :bevel 1 :sunken-p t)
    (generix.ui:with-widget-clip (c (+ x 1) (+ y 1) (max 0 (- w 2)) (max 0 (- h 2)))
      (canvas-fill-rect c (+ x 1) (+ y 1) (- +ev-gutter+ 5) (max 0 (- h 2)) (theme-gutter-bg theme))
      (multiple-value-bind (sl sc el ec linewise) (editor-selection-range view)
        (loop for (line start end label) in (editor-paint-rows view b (+ vis-rows 1) cols)
              for sy from (+ y 3) by +ev-row-h+
              when start do
                (let* ((text (aref lines line)) (len (length text)) (lastp (= end len))
                       (lo (if cols start (min len scroll)))
                       (hi (if cols end (min len (+ scroll cw 1)))))
                  (flet ((px (col) (+ text-x (%row-x text lo col :mono-small c))))
                    (when (and focused (= line cursor-line))
                      (canvas-fill-rect c (- text-x 3) sy (max 0 (- w +ev-gutter+)) +ev-row-h+
                                        (theme-cur-line-bg theme)))
                    (when (plusp (length pattern))
                      (loop with at = lo
                            for hit = (and (< at hi) (search pattern text :start2 at :end2 hi :test #'char-equal))
                            while hit
                            do (let ((left (px hit)))
                                 (setf at (+ hit (length pattern)))
                                 (canvas-fill-rect c left sy (- (px at) left) +ev-row-h+ (theme-search-bg theme)))))
                    (when (and sl (<= sl line el))
                      (if linewise
                          (canvas-fill-rect c (- text-x 3) sy (max 0 (- w +ev-gutter+)) +ev-row-h+ selected)
                          (let ((from (max lo (if (= line sl) sc 0)))
                                (to (min hi (if (= line el) ec end)))
                                (brk (if (and (< line el) lastp) step 0)))
                            (when (and (<= from hi) (or (< from to) (plusp brk)))
                              (let ((left (px from)))
                                (canvas-fill-rect c left sy (+ (max 0 (- (px to) left)) brk)
                                                  +ev-row-h+ selected))))))
                    (if (zerop start)
                        (canvas-draw-text c label (+ x 3) (+ sy 2)
                                          (theme-muted-fg theme) :font :mono-small)
                        (canvas-draw-text c *wrap-marker* (+ x 18) (+ sy 2)
                                          (theme-muted-fg theme) :font :mono-small))
                    (dolist (span (buffer-syntax-spans b line theme))
                      (destructuring-bind (a z color) span
                        (when (>= a hi) (return))
                        (let ((va (max lo a)) (vz (min z hi)))
                          (when (< va vz)
                            (canvas-draw-text c text (px va) (+ sy 2) color
                                              :start va :end vz :font :mono-small)))))
                    (when (and focused (= line cursor-line) (<= lo cursor-col)
                               (or (< cursor-col end) (and lastp (= cursor-col end))))
                      (let ((cx-pos (px cursor-col)))
                        (setf (%editor-cursor-screen-x view) cx-pos
                              (%editor-cursor-screen-y view) (+ sy 2)
                              (%editor-cursor-screen-h view) 16)
                        (if (eq mode :insert)
                            (canvas-fill-rect c cx-pos (+ sy 2) 2 15 (theme-well-fg theme))
                            (let ((width (if (< cursor-col len) (max 1 (- (px (1+ cursor-col)) cx-pos)) step)))
                              (canvas-fill-rect c cx-pos (+ sy 2) width 15 (theme-well-fg theme))
                              (when (< cursor-col len)
                                (canvas-draw-text c text cx-pos (+ sy 2)
                                                  (theme-well-base theme) :font :mono-small
                                                  :start cursor-col :end (1+ cursor-col)))))))))))
      ;; Floating blink.cmp-style completion / hover documentation popup
      (render-editor-completion view c theme (+ x 1) (+ y 1) (max 0 (- w 2)) (max 0 (- h 2)))
      ;; Bottom mode / minibuffer badge
      (if (editor-minibuffer-active-p view)
          (let ((top (- (+ y h) 20)))
            (canvas-fill-rect c (+ x 1) top (max 0 (- w 2)) 19 (theme-well-base theme))
            (canvas-draw-text c (format nil "~A~A_" (editor-minibuffer-prompt view)
                                        (editor-minibuffer-text view))
                              (+ x 6) (+ top 3) (theme-well-fg theme) :font :mono-small))
          (let* ((lbl (if (editor-view-read-only-p view)
                          (if (member mode '(:visual :visual-line)) (editor-mode-label view) "READ-ONLY")
                          (editor-mode-label view)))
                 (bw (+ 10 (measure-text lbl :font :mono-small)))
                 (badge (if (editor-view-read-only-p view) r (theme-active-ramp theme))))
            (when (> w (+ bw +ev-gutter+ 16))
              (canvas-fill-rect c (- (+ x w) bw 4) (- (+ y h) 18) bw 15 (bevel-ramp-base badge))
              (canvas-draw-text c lbl (- (+ x w) bw -1) (- (+ y h) 17)
                                (bevel-ramp-fg badge) :font :mono-small)))))))

(defun ev-pointer-position (view x y)
  (let* ((cols (ev-wrap-cols view))
         (b (editor-view-buffer view))
         (rows (buffer-display-rows b (ev-visible-rows view) cols)))
    (%editor-position-at-x b rows (floor (- y (generix.ui:ui-y view) 3) +ev-row-h+) cols
                           (- x (generix.ui:ui-x view) +ev-gutter+) :mono-small (%editor-scale-fp view))))

(defmethod generix.ui:ui-handle-pointer ((view ui-editor-view) phase x y button mods)
  (declare (ignore mods))
  (when (editor-completion-handle-pointer view phase x y button)
    (sync-editor-view-label view)
    (generix.ui:ui-invalidate view)
    (return-from generix.ui:ui-handle-pointer t))
  (case phase
    (:press
     (when (= button 272)
       (multiple-value-bind (line col) (ev-pointer-position view x y)
         (editor-pointer-press view line col))
       (generix.ui:ui-invalidate view)
       (values t view)))
    (:motion
     (when (and (eq view generix.ui::*captured-target*) (editor-dragging-p view))
       (multiple-value-bind (line col) (ev-pointer-position view x y)
         (editor-pointer-drag view line col))
       (generix.ui:ui-invalidate view)
       t))
    ((:release :cancel)
     (when (editor-dragging-p view)
       (editor-pointer-release view)
       (generix.ui:ui-invalidate view)
       t))))

(defmethod generix.ui:ui-handle-scroll ((view ui-editor-view) dx dy discrete)
  (declare (ignore dx))
  (multiple-value-bind (delta next-rem)
      (if (not (zerop discrete))
          (values (* 3 (generix.windows:normalize-scroll-steps dy discrete)) 0.0f0)
          (if (zerop dy)
              (values 0 (%ev-scroll-remainder-y view))
              (truncate (+ (%ev-scroll-remainder-y view) (/ (float dy 1.0f0) (float +ev-row-h+ 1.0f0))))))
    (setf (%ev-scroll-remainder-y view) (float next-rem 1.0f0))
    (unless (zerop delta)
      (when (buffer-scroll-by (editor-view-buffer view) delta (ev-visible-rows view) (ev-wrap-cols view))
        (generix.ui:ui-invalidate view)
        t))))

(defun ev-read-only-blocked-p (view ks mods)
  (and (editor-view-read-only-p view)
       (not (editor-minibuffer-active-p view))
       (not (logbitp 2 mods))
       (member ks '(#x69 #x49 #x61 #x41 #x6f #x4f #x78 #x64 #x63 #x70 #x50 #x75 #xff08 #xffff))))

(defmethod generix.ui:ui-handle-key ((view ui-editor-view) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let ((b (editor-view-buffer view))
          (async-cb (lambda () (generix.ui:ui-invalidate view))))
      (cond
        ;; Completion & hover documentation popup keys
        ((editor-completion-handle-key view ks mods
                                       :read-only-p (editor-view-read-only-p view)
                                       :on-async-update async-cb)
         (ev-reveal-cursor view)
         (sync-editor-view-label view)
         (generix.ui:ui-invalidate view)
         (return-from generix.ui:ui-handle-key t))
        ;; Ctrl+S saves when editable
        ((and (logbitp 2 mods) (= ks #x73) (not (editor-view-read-only-p view)))
         (editor-completion-dismiss view)
         (editor-ex-command view "w" nil nil generix.ui::*input-engine*)
         (return-from generix.ui:ui-handle-key t))
        ;; Block mutations when read-only
        ((ev-read-only-blocked-p view ks mods)
         (setf (editor-status-message view) (editor-view-read-only-message view))
         (return-from generix.ui:ui-handle-key t))
        (t
         (let ((rev-before (buffer-revision b)))
           (when (editor-handle-key view nil generix.ui::*input-engine* ks mods)
             (if (and (not (editor-view-read-only-p view))
                      (eq (editor-mode view) :insert)
                      (/= rev-before (buffer-revision b)))
                 (editor-completion-after-edit view :on-async-update async-cb)
                 (when (editor-completion-open-p view)
                   (editor-completion-dismiss view)))
             (ev-reveal-cursor view)
             (sync-editor-view-label view)
             (generix.ui:ui-invalidate view)
             t)))))))
