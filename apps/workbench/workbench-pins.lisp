(in-package #:generix.workbench)

;;; ---------------------------------------------------------------------------
;;; Persisted Pinned Dock in the Left-Hand Mode Rail
;;;
;;; Pin files, notes, programs, commands, or live Lisp references directly into
;;; the left-hand rail. Stored atomically in ~/.config/generix/workbench-pins.sexp
;;; using pure keyword plists (*READ-EVAL* strictly NIL).
;;; ---------------------------------------------------------------------------

(defvar *workbench-pins-path* nil
  "Optional override pathname for persisted pins. When NIL, uses XDG_CONFIG_HOME/generix/workbench-pins.sexp.")

(defstruct (workbench-pin (:predicate %workbench-pin-struct-p))
  id
  kind      ; :file | :note | :program | :command | :reference
  label
  target    ; string (path, note id/title, program cmd, symbol name) or list of strings (argv)
  icon)     ; optional icon keyword

(defvar *workbench-pins* nil)
(defvar *workbench-pins-loaded-path* :unloaded)

(defun effective-pins-path ()
  (or (and *workbench-pins-path* (pathname *workbench-pins-path*))
      (let ((xdg (sb-ext:posix-getenv "XDG_CONFIG_HOME")))
        (if (and xdg (plusp (length xdg)))
            (merge-pathnames "generix/workbench-pins.sexp"
                             (uiop:ensure-directory-pathname xdg))
            (merge-pathnames ".config/generix/workbench-pins.sexp"
                             (user-homedir-pathname))))))

(defun %pin-default-icon (kind)
  (case kind
    (:file :workbench)
    (:note :notes)
    (:program :lisp-shell)
    (:command :repl)
    (:reference :docs)
    (otherwise :pin)))

(defun %pin-key (kind target)
  (cons kind (if (pathnamep target) (namestring target) target)))

(defun %serialize-pin (pin)
  (list :id (workbench-pin-id pin)
        :kind (workbench-pin-kind pin)
        :label (workbench-pin-label pin)
        :target (workbench-pin-target pin)
        :icon (workbench-pin-icon pin)))

(defun %deserialize-pin (plist)
  (when (and (listp plist) (keywordp (getf plist :kind)) (getf plist :target))
    (make-workbench-pin
     :id (or (getf plist :id) (format nil "~(~A~):~A" (getf plist :kind) (getf plist :target)))
     :kind (getf plist :kind)
     :label (or (getf plist :label) (princ-to-string (getf plist :target)))
     :target (getf plist :target)
     :icon (getf plist :icon))))

(defun %load-pins-from-disk (&optional force)
  (let ((path (effective-pins-path)))
    (when (or force (not (equal path *workbench-pins-loaded-path*)))
      (setf *workbench-pins-loaded-path* path
            *workbench-pins* nil)
      (when (ignore-errors (probe-file path))
        (handler-case
            (with-open-file (in path :external-format :utf-8)
              (let* ((*read-eval* nil)
                     (*package* (find-package :keyword))
                     (form (read in nil nil)))
                (when (and (listp form) (eq (getf form :schema) :generix-workbench-pins))
                  (setf *workbench-pins*
                        (remove nil (mapcar #'%deserialize-pin (getf form :pins)))))))
          (error () nil))))
    *workbench-pins*))

(defun %save-pins-to-disk ()
  (let* ((path (effective-pins-path))
         (tmp (make-pathname :name (format nil ".~A.tmp" (pathname-name path)) :defaults path)))
    (ignore-errors
      (ensure-directories-exist path)
      (with-open-file (out tmp :direction :output :if-exists :supersede
                               :if-does-not-exist :create :external-format :utf-8)
        (let ((*print-pretty* t) (*print-circle* nil) (*print-readably* nil)
              (*package* (find-package :keyword)))
          (prin1 (list :schema :generix-workbench-pins :version 1
                       :pins (mapcar #'%serialize-pin *workbench-pins*))
                 out)
          (terpri out)))
      (rename-file tmp path))))

(defun list-workbench-pins ()
  "Return the list of persisted WORKBENCH-PIN entries."
  (%load-pins-from-disk)
  (copy-list *workbench-pins*))

(defun workbench-pin-p (kind target)
  "Return the matching WORKBENCH-PIN if (KIND, TARGET) is pinned, or NIL."
  (%load-pins-from-disk)
  (let ((norm (if (pathnamep target) (namestring target) target)))
    (find-if (lambda (p) (and (eq kind (workbench-pin-kind p))
                              (equal norm (workbench-pin-target p))))
             *workbench-pins*)))

(defun %refresh-all-pin-uis ()
  (refresh-workbench-extensions)
  (maphash (lambda (app ignored) (declare (ignore ignored)) (refresh-pin-buttons app))
           *live-workbenches*))

(defun pin-workbench-item (kind target &key label icon)
  "Pin TARGET of KIND (:FILE, :NOTE, :PROGRAM, :COMMAND, :REFERENCE) into the left rail."
  (check-type kind (member :file :note :program :command :reference))
  (%load-pins-from-disk)
  (let* ((norm (if (pathnamep target) (namestring target) target))
         (existing (workbench-pin-p kind norm)))
    (when existing (return-from pin-workbench-item existing))
    (let* ((auto-label (or label
                           (case kind
                             (:file (file-namestring (pathname norm)))
                             (:program (if (consp norm) (file-namestring (pathname (first norm)))
                                           (file-namestring (pathname norm))))
                             (otherwise (princ-to-string norm)))))
           (pin (make-workbench-pin
                 :id (format nil "~(~A~):~A" kind norm)
                 :kind kind
                 :label (if (> (length auto-label) 14)
                            (concatenate 'string (subseq auto-label 0 12) "…")
                            auto-label)
                 :target norm
                 :icon (or icon (%pin-default-icon kind)))))
      (setf *workbench-pins* (append *workbench-pins* (list pin)))
      (%save-pins-to-disk)
      (%refresh-all-pin-uis)
      (generix.jewel:jewel-sound :click)
      pin)))

(defun unpin-workbench-item (id-or-target &optional kind)
  "Remove a pin by its pin struct, ID string, or (TARGET KIND). Returns T if removed."
  (%load-pins-from-disk)
  (let* ((norm (if (pathnamep id-or-target) (namestring id-or-target) id-or-target))
         (match (find-if (lambda (p)
                           (or (eq p id-or-target)
                               (and (null kind) (equal norm (workbench-pin-id p)))
                               (and kind (eq kind (workbench-pin-kind p))
                                    (equal norm (workbench-pin-target p)))))
                         *workbench-pins*)))
    (when match
      (setf *workbench-pins* (remove match *workbench-pins* :test #'eq))
      (%save-pins-to-disk)
      (%refresh-all-pin-uis)
      (generix.jewel:jewel-sound :click)
      t)))

(defun %resolve-symbol-spec (spec)
  (cond ((symbolp spec) spec)
        ((stringp spec)
         (let ((colon (position #\: spec)))
           (if colon
               (let* ((pkg-name (string-upcase (subseq spec 0 colon)))
                      (sym-name (string-upcase (string-left-trim ":" (subseq spec (1+ colon)))))
                      (pkg (find-package (if (zerop (length pkg-name)) :keyword pkg-name))))
                 (and pkg (find-symbol sym-name pkg)))
               (or (find-symbol (string-upcase spec) :generix.workbench)
                   (find-symbol (string-upcase spec) :generix.protocol)
                   (find-symbol (string-upcase spec) :cl-user)))))))

(defun activate-workbench-pin (app pin)
  "Open or execute PIN inside APP."
  (handler-case
      (let ((target (workbench-pin-target pin)))
        (ecase (workbench-pin-kind pin)
          (:file
           (open-document app target)
           (status app (format nil "Pinned file: ~A" (workbench-pin-label pin))))
          (:note
           (select-mode app :notes)
           (let* ((state (notes-model app))
                  (pages (when state
                           (append (local-pages state) (remote-pages state)
                                   (external-note-pages app))))
                  (page (find-if (lambda (p)
                                   (or (equal target (page-id p))
                                       (equal target (page-title p))))
                                 pages)))
             (if page
                 (visit-note app page)
                 (status app (format nil "Pinned note not found: ~A" target)))))
          (:program
           (let ((argv (if (consp target) target (list "/bin/sh" "-c" target))))
             (select-mode app :lisp-shell)
             (let ((host (%get-term-host app :lisp-shell)))
               (when host
                 (add-terminal-tab host :argv argv :label (workbench-pin-label pin))))
             (status app (format nil "Launched ~A" (workbench-pin-label pin)))))
          (:command
           (let ((sym (%resolve-symbol-spec target)))
             (if (and sym (find-command sym))
                 (progn (invoke-command sym nil)
                        (status app (format nil "Ran ~A" sym)))
                 (status app (format nil "Unknown command: ~A" target)))))
          (:reference
           (let* ((sym (%resolve-symbol-spec target))
                  (obj (or (and sym (or (find-protocol sym) (find-command sym)
                                        (find-application sym) (find-keymap sym)
                                        (find-setting sym)))
                           sym target)))
             (inspect-value app obj)
             (status app (format nil "Inspecting pin: ~A" (workbench-pin-label pin))))))
        (generix.jewel:jewel-sound :click)
        t)
    (error (c)
      (status app (format nil "Pin error: ~A" c))
      nil)))

(defun %current-context-pin-spec (app)
  "Determine (VALUES kind target label) for the user's current context in APP."
  (case (workbench-mode app)
    (:code
     (let* ((view (workbench-code app))
            (buf (and (slot-boundp view 'buffer) (code-buffer view)))
            (path (and buf (ed:buffer-pathname buf))))
       (when path
         (values :file (namestring (or (ignore-errors (truename path)) path))
                 (ed:buffer-name buf)))))
    (:notes
     (let* ((nv (widget app :note-view))
            (buf (and nv (ui-visible-p nv) (slot-boundp nv 'buffer) (code-buffer nv)))
            (state (notes-model app))
            (entry (and state buf (find buf (note-entries state) :key #'entry-buffer)))
            (page (and entry (entry-page entry))))
       (cond (page (values :note (or (page-id page) (page-title page)) (page-title page)))
             ((and buf (ed:buffer-pathname buf))
              (values :file (namestring (ed:buffer-pathname buf)) (ed:buffer-name buf))))))
    ((:lisp-shell :terminal)
     (let* ((host (%get-term-host app (workbench-mode app)))
            (tab (and host (%active-term-tab host))))
       (when tab
         (values :program (term-tab-argv tab) (term-tab-label tab)))))
    (otherwise
     (let ((insp (and (inspector app) (tour:inspector-object (inspector app)))))
       (when insp
         (let ((sym (typecase insp
                      (symbol insp)
                      (protocol-descriptor (protocol-name insp))
                      (command-descriptor (command-name insp))
                      (application-descriptor (application-name insp))
                      (keymap-descriptor (keymap-name insp))
                      (setting-descriptor (setting-name insp)))))
           (when sym
             (values :reference
                     (format nil "~A:~A" (package-name (symbol-package sym)) (symbol-name sym))
                     (string-downcase (symbol-name sym))))))))))

(defmethod pin-current-context ((app workbench-app))
  (multiple-value-bind (kind target label) (%current-context-pin-spec app)
    (cond
      ((null kind)
       (status app "Save the buffer or select a note/reference before pinning")
       nil)
      ((workbench-pin-p kind target)
       (unpin-workbench-item target kind)
       (status app (format nil "Unpinned ~A" label))
       nil)
      (t
       (prog1 (pin-workbench-item kind target :label label)
         (status app (format nil "Pinned ~A to rail" label)))))))

(defmethod refresh-pin-buttons ((app workbench-app))
  (multiple-value-bind (kind target) (%current-context-pin-spec app)
    (let ((pinned (and kind (workbench-pin-p kind target)))
          (cbtn (widget app :code-pin))
          (nbtn (widget app :note-pin)))
      (when cbtn
        (let ((lbl (if (and (eq (workbench-mode app) :code) pinned) "UNPIN" "PIN")))
          (unless (equal lbl (ui-label-text cbtn)) (setf (ui-label-text cbtn) lbl))))
      (when nbtn
        (let ((lbl (if (and (eq (workbench-mode app) :notes) pinned) "UNPIN" "PIN")))
          (unless (equal lbl (ui-label-text nbtn)) (setf (ui-label-text nbtn) lbl)))))))

;;; Pin rail button: left-click activates, right-click unpins.
(defclass pin-button (ui-button)
  ((app :initarg :app :reader pin-button-app)
   (pin :initarg :pin :reader pin-button-pin)))

(defmethod ui-measure ((node pin-button) w h)
  (declare (ignore w h))
  (if (rail-slim-p (pin-button-app node))
      (values 28 24)
      (values (+ 14 +rail-icon-size+ 4 (measure-text (ui-label-text node) :font :ui-small)) 24)))

(defmethod ui-pointer-action ((node pin-button) (button (eql 273)))
  (values :unpin "Unpin from left rail"))

(defmethod ui-handle-pointer ((node pin-button) phase x y button mods)
  (if (and (eq phase :press) (= button 273))
      (let ((app (pin-button-app node)) (pin (pin-button-pin node)))
        (unpin-workbench-item pin)
        (status app (format nil "Unpinned ~A" (workbench-pin-label pin)))
        t)
      (call-next-method)))

(defmethod ui-render ((node pin-button) canvas theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root)) (w (ui-w node)) (h (ui-h node))
         (slim (rail-slim-p (pin-button-app node)))
         (pressed (ui-pressed-p node))
         (hovered (eq node (ui-hovered-node root)))
         (litho (litho-theme-p theme))
         (ramp (if hovered (theme-active-ramp theme) (theme-chrome-ramp theme)))
         (fg (if litho
                 (bevel-ramp-fg (theme-chrome-ramp theme))
                 (bevel-ramp-fg ramp)))
         (icon-id (or (workbench-pin-icon (pin-button-pin node)) :pin)))
    (if litho
        (progn
          (canvas-fill-rect canvas x y w h
                            (if (or hovered pressed)
                                (theme-surface-2 theme)
                                (theme-surface-0 theme)))
          (when (> h 1)
            (canvas-fill-rect canvas x (+ y h -1) w 1 (theme-rule-muted theme))))
        (canvas-fill-bevel-rect canvas x y w h (bevel-ramp-base ramp) (bevel-ramp-hi ramp)
                                (bevel-ramp-lo ramp) :sunken-p pressed))
    (if slim
        (draw-workbench-icon canvas icon-id
                             (+ x (max 2 (floor (- w +rail-icon-size+) 2)))
                             (+ y (max 2 (floor (- h +rail-icon-size+) 2)))
                             :size +rail-icon-size+)
        (let ((room (if (draw-workbench-icon canvas icon-id (+ x 4)
                                             (+ y (floor (- h 14) 2)) :size 14)
                        18 0)))
          (with-widget-clip (canvas (+ x 3) (+ y 2) (max 0 (- w 6)) (max 0 (- h 4)))
            (canvas-draw-text canvas (ui-label-text node) (+ x 4 room)
                              (+ y (max 1 (floor (- h 13) 2)))
                              fg :font :ui-small))))))

(defclass rail-section-label (ui-label)
  ((app :initarg :app :reader section-label-app)))
(defmethod ui-measure ((node rail-section-label) w h)
  (declare (ignore w h))
  (if (rail-slim-p (section-label-app node))
      (values 24 6)
      (values 48 18)))
(defmethod ui-render ((node rail-section-label) canvas theme root)
  (unless (rail-slim-p (section-label-app node))
    (let* ((x (ui-draw-x node root))
           (y (ui-draw-y node root))
           (w (ui-w node))
           (h (ui-h node))
           (litho (litho-theme-p theme))
           (fg (if litho
                   (theme-chrome-muted-fg theme)
                   (bevel-ramp-fg (theme-chrome-ramp theme)))))
      (canvas-draw-text canvas (ui-label-text node)
                        (+ x 4) (+ y 2)
                        fg :font :ui-small)
      (when (and litho (> w 0) (> h 1))
        (canvas-fill-rect canvas x (+ y h -1) w 1 (theme-rule-muted theme))))))

(defmethod rail-pin-nodes ((app workbench-app))
  (let ((pins (list-workbench-pins)))
    (when pins
      (append
       (list (make-instance 'rail-divider :min-h 2)
             (make-instance 'rail-section-label :app app :text "PINNED"))
       (loop for pin in pins
             collect (let ((p pin))
                       (make-instance 'pin-button
                         :id (list :rail-pin (workbench-pin-id p))
                         :app app :pin p
                         :min-h 24
                         :label (workbench-pin-label p)
                         :hint (format nil "Pin (~(~A~)): ~A · right-click to unpin"
                                       (workbench-pin-kind p) (workbench-pin-target p))
                         :action (lambda (node) (declare (ignore node))
                                   (activate-workbench-pin app p)))))))))
