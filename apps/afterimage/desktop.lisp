;;;; Share a portable GLisp scene with the desktop compositor or Screensaver.
;;;; No live desktop shader retains a patch window, recording or audio input.
(in-package #:generix.afterimage)

(defvar *scene-slots* nil)
(defstruct scene-slot name program prior active)

(defun scene-setting (kind)
  (ecase kind (:backdrop :backdrop-shader) (:screensaver :screensaver-scene)))

(defun scene-slot-for (kind)
  (or (cdr (assoc kind *scene-slots*))
      (let* ((name (loop for suffix from 1
                         for key = (intern (format nil "AFTERIMAGE-~A-~D" kind suffix) :keyword)
                         unless (gx.shader:find-shader key) return key))
             (slot (make-scene-slot :name name)))
        (push (cons kind slot) *scene-slots*)
        slot)))

(defun desktop-source (app name kind)
  (let* ((patch (current-patch app)) (view (preview app))
         (forms (read-data (patch-text patch) t))
         (body (if (named-form-p (first forms) :define-shader) (cdddr (first forms)) forms))
         (controls nil) (motion nil) (dry nil))
    (when (uses-media-p patch)
      (error "Media needs its input window. Use Projector or export a PNG instead."))
    ;; Bind a direct sine route to the scene's own clock. All other controls
    ;; start from the complete current value, including envelopes and macros.
    (loop for m in (links view)
          for id = (mapping-id m) for key = (mapping-source m)
          for signal = (and key (find-signal (patch-graph patch) key)) do
      (if (and signal (eq :sine (unit-op signal)) (not (adjustable-p signal))
               (not (instrument-link-p m)))
          (let ((rate (* +tau+ (/ (unit-a signal) +dt+)))
                (base (+ (mapping-base m) (or (cdr (assoc id (biases view))) 0f0))))
            (push (list (intern (symbol-name id) :cl-user)
                        `(clamp (+ ,base (* ,(mapping-depth m)
                                             (+ 0.5 (* 0.5 (sin (* ,rate cl-user::u-time))))))
                                ,(mapping-lo m) ,(mapping-hi m)))
                  motion))
          (push (list id :float :min (mapping-lo m) :max (mapping-hi m)
                      :default (current-value view m)) controls)))
    ;; A desktop surface has no history input. Keep the dry signal and
    ;; make this visible to the user. Other unsupported samplers fail closed.
    (labels ((timed-p (form)
               (cond ((consp form) (some #'timed-p form))
                     ((symbolp form) (string-equal form "U-TIME"))))
             (dry-pass (form)
               (cond ((atom form) form)
                     ((and (named-form-p form "SAMPLE") (symbolp (second form))
                           (string-equal (second form) "FEEDBACK"))
                      (setf dry t)
                      '(cl-user::vec4 0.0 0.0 0.0 1.0))
                     (t (mapcar #'dry-pass form)))))
      (let ((output (dry-pass body)))
        (values
         (code-string
          (list* 'cl-user::define-shader name
                 (list :title (format nil "Afterimage / ~A" (if (eq kind :screensaver) "Saver" "Backdrop"))
                       :kind kind :animated-p (or (not (null motion)) (timed-p output))
                       :uniforms (nreverse controls))
                 (if motion (list (list* 'let (nreverse motion) output)) output)) t)
         dry)))))

(defun choose-desktop-scene (kind key)
  (ecase kind
    (:backdrop (session:set-backdrop-shader key))
    (:screensaver (setf (setting-value :screensaver-scene :by :command) key))))

;; Settings saves a selected name. Store only the compiled scene's GLisp
;; beside the patch directory so that name still resolves at the next login.
(defun scene-file (kind)
  (merge-pathnames (ecase kind (:backdrop "scenes/backdrop.sexp")
                              (:screensaver "scenes/screensaver.sexp"))
                   (patch-directory)))

(defun save-scene-source (kind name prior source)
  (let ((path (scene-file kind)))
    (ensure-directories-exist path)
    (uiop:with-temporary-file (:stream out :pathname tmp :directory (uiop:pathname-directory-pathname path)
                               :prefix ".afterimage-" :type "tmp" :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* nil))
          (write (list :afterimage-scene 1 kind name prior source) :stream out)))
      (finish-output out)
      (when (> (file-length out) 524288) (error "Scene exceeds 512 KiB"))
      (close out)
      (uiop:rename-file-overwriting-target tmp path))))

(defun validate-scene-source (kind name source)
  (let* ((form (read-data source)) (prefix (format nil "AFTERIMAGE-~A-" kind)))
    (unless (and (keywordp name)
                 (eql 0 (search prefix (symbol-name name)))
                 (> (length (symbol-name name)) (length prefix))
                 (every #'digit-char-p (subseq (symbol-name name) (length prefix)))
                 (named-form-p form :define-shader) (eq name (second form))
                 (eq kind (getf (third form) :kind)))
      (error "Unrecognized Afterimage scene."))
    ;; Use a private registry. Failed candidates cannot change the desktop.
    (let ((program (patch-program (compile-program (compile-graph nil) source nil))))
      (when (find :sampler2d (gx.shader:shader-uniform-specs program) :key #'gx.shader:shader-uniform-type)
        (error "Desktop scenes cannot open a sampler.")))))

(defun register-saved-scene (kind)
  ;; Registration never touches Settings. Its normal config loader chooses
  ;; what appears. Only a free name in this app's own namespace is eligible.
  (unless (assoc kind *scene-slots*)
    (with-open-file (in (scene-file kind) :if-does-not-exist nil :external-format :utf-8)
      (when in
        (when (> (file-length in) 524288) (error "Scene exceeds 512 KiB"))
        (destructuring-bind (tag version saved-kind key prior source)
            (read-data (uiop:slurp-stream-string in))
          (unless (and (eq tag :afterimage-scene) (eql version 1) (eq kind saved-kind)
                       (or (and (eq kind :backdrop) (null prior)) (keywordp prior))
                       (not (eq key prior)) (stringp source))
            (error "Invalid saved scene."))
          (validate-scene-source kind key source)
          (unless (gx.shader:find-shader key)
            (multiple-value-bind (program ok reason) (gx.shader:compile-shader-from-string source :name key :kind kind)
              (unless ok (error "~A" reason))
              (push (cons kind (make-scene-slot :name key :prior prior :active t :program program)) *scene-slots*)
              program)))))))

(defun share-scene (app kind)
  (let* ((setting (scene-setting kind))
         (slot (scene-slot-for kind)) (name (scene-slot-name slot)))
    (unless (find-setting setting) (error "Install Screensaver to use this destination."))
    (when (and (gx.shader:find-shader name) (not (eq (scene-slot-program slot) (gx.shader:find-shader name))))
      (error "Another shader now uses this scene name."))
    (multiple-value-bind (source dry) (desktop-source app name kind)
      (validate-scene-source kind name source)
      (let* ((current (setting-value setting))
             (prior (if (eq name current)
                        (or (scene-slot-prior slot) (when (eq kind :screensaver) :horizon))
                        current)))
        (save-scene-source kind name prior source)
        (setf (scene-slot-prior slot) prior))
      (multiple-value-bind (program ok reason) (gx.shader:compile-shader-from-string source :name name :kind kind)
        (unless ok (error "~A" reason))
        (setf (scene-slot-program slot) program)
        (choose-desktop-scene kind name)
        (setf (scene-slot-active slot) t)
        (message-line app (format nil "~A saved. ~A~A. Restore to undo."
                                  (if (eq kind :screensaver) "Screensaver" "Backdrop")
                                  (if (gx.shader:shader-animated-p program)
                                      "Clock runs, other controls captured" "Still picture")
                                  (if dry ", feedback bypassed" "")))
        program))))

(defun restore-scene (app kind)
  (let ((slot (cdr (assoc kind *scene-slots*))))
    (unless (and slot (scene-slot-active slot)
                 (eq (setting-value (scene-setting kind)) (scene-slot-name slot)))
      (error "No active Afterimage scene here. Leaving the current choice alone."))
    (let ((prior (scene-slot-prior slot)))
      (choose-desktop-scene kind
        (if (and prior (not (gx.shader:find-shader prior)))
            (when (eq kind :screensaver) :horizon)
            prior)))
    (setf (scene-slot-active slot) nil)
    (message-line app (if (eq kind :backdrop) "Restored the previous backdrop." "Restored the previous screensaver."))
    t))

;; A damaged file should never stop the package or the other destination.
(dolist (kind '(:backdrop :screensaver))
  (handler-case (register-saved-scene kind)
    (error (e) (format *error-output* "~&Afterimage skipped ~A | ~A~%" kind e))))
