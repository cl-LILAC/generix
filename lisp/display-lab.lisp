;;;; Live KMS output filters and GPU pointer tuning.
(defpackage #:generix.display-lab
  (:nicknames #:gx.display-lab)
  (:use #:cl #:generix.ui #:generix.protocol #:generix.windows #:generix.session
        #:generix.display-emulation)
  (:export #:display-lab-app #:open-display-lab #:toggle-display-emulation
           #:cycle-display-preset #:bypass-display-here #:use-default-display-here
           #:apply-display-preset-here))

(in-package #:generix.display-lab)

(defclass display-lab-app (ui-window-app)
  ((body :initform (ui-col :gap 5 :padding 8) :reader lab-body)
   (target :initform :initial :accessor lab-target)
   (name :initform (make-instance 'ui-text-input :id :dlab-name :weight 1 :min-w 96)
         :reader lab-name)
   (selection :initform nil :accessor lab-selection)
   (confirm :initform nil :accessor lab-confirm)
   (notice :initform nil :accessor lab-notice)
   (output-gen :initform -1 :accessor lab-output-gen)
   (library-gen :initform -1 :accessor lab-library-gen))
  (:default-initargs :title "Display Lab")
  (:documentation "Select the desktop default or a single output, then tune and save named profiles."))

(defun lab-library ()
  (and *active-session* (generix.session::session-display-library *active-session*)))

(defun focused-head (heads)
  (when *active-session*
    (let ((id (generix.tier1::new-window-output-id (session-engine *active-session*))))
      (find id heads :key (lambda (h) (getf h :id))))))

(defun lab-profile (key)
  (or (and key (output-profile (lab-library) key)) (default-display-profile)))

(defun store-target (key profile)
  (cond (key
         ;; Resolve the immutable monitor identity again, even if a retained
         ;; control received a click in the middle of a hotplug.
         (unless (find key (display-heads (session-backend *active-session*) (lab-library))
                       :key (lambda (head) (getf head :key)) :test #'equal)
           (error "Display disconnected. Select a connected display."))
         (unless (equal (output-profile (lab-library) key) profile)
           (set-output-profile (lab-library) key profile)
           (generix.session::refresh-display-profiles *active-session*)))
        (profile (apply-default-display-profile profile))))

(defun %lab-action (app fn)
  (handler-case
      (setf (lab-notice app) (funcall fn))
    (error (e) (setf (lab-notice app) (princ-to-string e))))
  (%rebuild-display-lab app))

(defun %lab-button (app id label fn &key active hint (enabled t) (weight 0) primary)
  (ui-btn label (lambda ()
                  (setf (lab-confirm app) nil)
                  (%lab-action app fn))
          :id id :weight weight :align :center :enabled-p enabled
          :latched active :hint hint :primary primary))

(defun %edit-target (app change)
  (let ((key (lab-target app)))
    (store-target key (funcall change (lab-profile key)))
    nil))

(defun %change-value (app key value)
  (%edit-target app (lambda (profile) (setf (getf profile key) value) profile)))

(defun %target-row (app heads override)
  (let ((key (lab-target app)))
    (flet ((select-target (next)
             (setf (lab-target app) next (lab-confirm app) nil)
             nil))
      (apply #'ui-row :gap 5 :padding 0
             (ui-lbl "Edit" :font :ui-bold :color-role :accent :min-w 52)
             (%lab-button app :dlab-default "Default" (lambda () (select-target nil))
                          :active (null key) :hint "Edit all displays without a local override")
             (append
              (if (<= (length heads) 3)
                  (loop for head in heads for i from 1
                        collect (let ((target (getf head :key)))
                                  (%lab-button app (intern (format nil "DLAB-OUTPUT-~D" i) :keyword)
                                               (format nil "~D  ~A" i (getf head :name))
                                               (lambda () (select-target target))
                                               :active (equal key target) :hint (getf head :model))))
                  (list (make-instance 'ui-cycle-button :id :dlab-outputs :value key
                          :options (cons (cons nil "Select display")
                                         (loop for h in heads collect (cons (getf h :key) (getf h :name))))
                          :on-change (lambda (node next)
                                       (declare (ignore node))
                                       (%lab-action app (lambda () (select-target next)))))))
              (list (ui-lbl "" :weight 1 :shrink-p t)
                    (%lab-button app :dlab-inherit "Use default"
                                 (lambda () (store-target key nil) "Following the desktop default.")
                                 :enabled (not (null override))
                                 :hint "Remove only this display's override")))))))

(defun %save-name (app)
  (let* ((name (string-trim " " (ui-value (lab-name app))))
         (exists (assoc name (gx.display::display-library-presets (lab-library)) :test #'string-equal))
         (confirm (list :replace name)))
    (cond ((not (gx.display::valid-name-p name)) "Enter a name of 1 to 40 characters.")
          ((and exists (not (equal (lab-confirm app) confirm)))
           (setf (lab-confirm app) confirm)
           (format nil "Save again to replace ~A." name))
          (t
           (save-display-preset (lab-library) name (lab-profile (lab-target app)))
           (setf (lab-selection app) name (lab-confirm app) nil (ui-value (lab-name app)) "")
           (format nil "Saved ~A. Select a display and choose Apply to copy it." name)))))

(defun %saved-row (app saved)
  (let* ((selected (or (assoc (lab-selection app) saved :test #'equal) (first saved)))
         (name (car selected))
         (confirm (list :delete name)))
    (setf (lab-selection app) name)
    (ui-row :gap 5 :padding 0
      (ui-lbl "Saved" :font :ui-bold :color-role :accent :min-w 52)
      (make-instance 'ui-cycle-button :id :dlab-saved :weight 2 :value name
        :prefix (when (rest saved)
                  (format nil "~D/~D " (1+ (position selected saved)) (length saved)))
        :options (if saved (loop for (label) in saved collect (cons label label)) '((nil . "No presets")))
        :enabled-p (not (null saved)) :hint "Click to select the next preset. Right-click for previous."
        :on-change (lambda (node next)
                     (declare (ignore node))
                     (setf (lab-selection app) next (lab-confirm app) nil (lab-notice app) nil)
                     (%rebuild-display-lab app)))
      (%lab-button app :dlab-apply "Apply"
                   (lambda ()
                     (store-target (lab-target app) (cdr selected))
                     (format nil "Applied ~A to ~A." name (if (lab-target app) "this display" "the default")))
                   :enabled (not (null saved)) :primary t)
      (ui-btn (if (equal confirm (lab-confirm app)) "Confirm" "Delete")
              (lambda ()
                (%lab-action app
                  (lambda ()
                    (if (equal confirm (lab-confirm app))
                        (progn (save-display-preset (lab-library) name nil)
                               (setf (lab-confirm app) nil)
                               "Preset removed. Assigned displays keep their settings.")
                        (progn (setf (lab-confirm app) confirm)
                               (format nil "Confirm to delete ~A." name))))))
              :id :dlab-delete :enabled-p (not (null saved)))
      (ui-lbl "Name" :color-role :muted)
      (lab-name app)
      (ui-btn "Save" (lambda () (%lab-action app (lambda () (%save-name app))))
              :id :dlab-save :hint "Save a snapshot of this target under the entered name"))))

(defparameter *steps*
  '((:dlab-scanline "Scanlines" :display-scanline 5 "~D%")
    (:dlab-mask "Mask / grid" :display-mask 5 "~D%")
    (:dlab-pitch "Cell pitch" :display-pitch 0.25f0 "~,2F px")
    (:dlab-curv "Curvature" :display-curvature 0.5f0 "~,1F%")
    (:dlab-conv "Convergence" :display-convergence 5 "~D%")
    (:dlab-bloom "Bloom" :display-bloom 5 "~D%")
    (:dlab-persist "Persistence" :display-persistence 5 "~D%")
    (:dlab-vig "Vignette" :display-vignette 5 "~D%")
    (:dlab-tint "Tint" :display-tint-amount 10 "~D%")
    (:dlab-split "A/B split" :display-ab-split 10 "~D%")
    (:dlab-ptr-diam "Diameter" :gpu-ui-pointer-diameter 20 "~D px")
    (:dlab-ptr-int "Intensity" :gpu-ui-pointer-intensity 10 "~D%")))

(defun %stepper (app profile spec)
  (destructuring-bind (id label key delta fmt) spec
    (let* ((desc (find-setting key))
           (bounds (setting-value-type desc))
           (value (getf profile key)))
      (flet ((step-button (direction sign)
               (%lab-button app (intern (format nil "~A-~A" id direction) :keyword)
                            (if (plusp sign) "+" "-")
                            (lambda ()
                              (%edit-target app
                                (lambda (current)
                                  (setf (getf current key)
                                        (max (second bounds)
                                             (min (third bounds) (+ (getf current key) (* delta sign)))))
                                  current)))
                            :hint (setting-documentation desc))))
        (ui-row :gap 4 :padding 0 :weight 1
          (ui-lbl label :weight 1 :min-w 112)
          (step-button :dec -1)
          (make-instance 'ui-badge :caption (format nil fmt value)
                         :surface :sunken-well :color-role :accent :min-w 70)
          (step-button :inc 1))))))

(defun %preset-row (app profile presets)
  (apply #'ui-row :gap 4 :padding 0
         (loop for p in presets
               collect (let ((id (display-preset-id p)))
                         (%lab-button app (intern (format nil "DLAB-PRESET-~A" id) :keyword)
                                      (display-preset-name p)
                                      (lambda () (%edit-target app
                                                   (lambda (current) (profile-with-preset current id))))
                                      :weight 1 :active (eq id (getf profile :display-emulation))
                                      :hint (display-preset-subtitle p))))))

(defun %choices (app profile key choices)
  (loop for (id value label) in choices
        collect (let ((v value))
                  (%lab-button app id label (lambda () (%change-value app key v))
                               :weight 1 :active (eq v (getf profile key))
                               :hint (setting-documentation (find-setting key))))))

(defun %tuning-rows (app profile)
  (let ((presets (list-display-presets)))
    (append
     (list
      (%preset-row app profile (subseq presets 0 5))
      (%preset-row app profile (nthcdr 5 presets))
      (apply #'ui-row :gap 4 :padding 0
             (ui-lbl "Quality" :font :ui-bold :color-role :accent :min-w 84)
             (append (%choices app profile :display-quality
                               '((:dlab-qual-light :light "Light")
                                 (:dlab-qual-rich :rich "Rich")
                                 (:dlab-qual-ultra :ultra "Ultra")))
                     (list (%lab-button app :dlab-reset "Reset tuning"
                                        (lambda ()
                                          (%edit-target app
                                            (lambda (cur)
                                              (profile-with-preset cur (getf cur :display-emulation)
                                                                   :reset t))))
                                        :hint "Restore the factory tuning and clear the A/B split")))))
     (loop for (left right) on *steps* by #'cddr
           when (eq (first left) :dlab-ptr-diam)
             collect (apply #'ui-row :gap 4 :padding 0
                            (ui-lbl "Pointer" :font :ui-bold :color-role :accent :min-w 84)
                            (%choices app profile :gpu-ui-pointer-style
                                      '((:dlab-ptr-auto :auto "Auto")
                                        (:dlab-ptr-off :off "Off")
                                        (:dlab-ptr-white :white "White")
                                        (:dlab-ptr-warm :warm "Warm")
                                        (:dlab-ptr-prism :prismatic "Prismatic"))))
           collect (ui-row :gap 22 :padding 0
                     (%stepper app profile left)
                     (%stepper app profile right))))))

(defun %rebuild-display-lab (app)
  (let* ((library (lab-library))
         (root (ui-app-root app))
         (focused (ui-focused-node root))
         (focus-id (and focused (ui-id focused)))
         (engine (and *active-session* (session-engine *active-session*)))
         (backend (and engine (session-backend *active-session*)))
         (heads (and backend (display-heads backend library)))
         (focus (focused-head heads)))
    (when (eq (lab-target app) :initial)
      (setf (lab-target app) (and focus (getf focus :key))))
    (let* ((key (lab-target app))
           (head (find key heads :key (lambda (h) (getf h :key)) :test #'equal))
           (local (and key (output-profile library key)))
           (profile (or local (default-display-profile)))
           (current (display-preset-name (find-display-preset (getf profile :display-emulation))))
           (missing (and key (not head)))
           (error-p (and library (gx.display::display-library-error library)))
           (notice (cond
                     (error-p "Cannot read display-lab.sexp. Saving is disabled.")
                     (missing "Display disconnected. Choose another target.")
                     ((lab-notice app))
                     ((not (and backend (gx.shader-hal:hal-display-filter-supported-p backend)))
                      "KMS required for live filters. You can still save presets.")
                     (head (format nil "~A   /   ~A   /   ~A" (getf head :model) current
                                   (if local "Independent" "Following default. Edits affect only this display.")))
                     (t (format nil "~A   /   Applies to all displays without an override." current)))))
      (setf (lab-output-gen app) (and engine (generix.tier1:engine-output-generation engine))
            (lab-library-gen app) (and library (gx.display::display-library-generation library)))
      (ui-rebuild-children (lab-body app)
        (list* (%target-row app heads local)
               (ui-status-bar
                (ui-lbl notice :id :dlab-status :weight 1 :shrink-p t
                               :color-role (if (or missing error-p) :warn :fg)))
               (unless missing
                 (append (when (and library (not error-p))
                           (list (%saved-row app (gx.display::display-library-presets library))))
                         (%tuning-rows app profile)))))
      (when focus-id
        (let ((replacement (ui-find-node root focus-id)))
          (when (and replacement (ui-enabled-p replacement))
            (ui-focus root replacement))))
      (ui-invalidate root :layout t))))

(defmethod app-render :before ((app display-lab-app) pane)
  (declare (ignore pane))
  (let ((library (lab-library)))
    (when (and library
               (or (not (eql (lab-library-gen app) (gx.display::display-library-generation library)))
                   (not (eql (lab-output-gen app)
                             (generix.tier1:engine-output-generation (session-engine *active-session*))))))
      (setf (lab-notice app) nil (lab-confirm app) nil)
      (%rebuild-display-lab app))))

(defmethod initialize-instance :after ((app display-lab-app) &key)
  (ui-attach (ui-app-root app) (ui-scroll (lab-body app) :auto-hide-p t))
  (setf (ui-action (lab-name app))
        (lambda (input) (declare (ignore input))
          (%lab-action app (lambda () (%save-name app)))))
  (%rebuild-display-lab app))

(define-application display-lab (:title "Display Lab" :default-activity :dev)
  "Tune the desktop default or one monitor and save named filter and pointer presets."
  (make-instance 'display-lab-app))

(define-command open-display-lab () ()
  "Open Display Lab to tune a single monitor, select a saved preset or edit the default."
  (open-session-tool 'display-lab))

(defun %apply-here (key profile)
  (handler-case
      (progn
        (unless key (error "A connected KMS display is required."))
        (store-target key profile)
        t)
    (error (e)
      (generix.notifications:push-notification
       :app-name "Display Lab" :summary "Could not change the display" :body (princ-to-string e))
      nil)))

(defun current-display ()
  (when *active-session*
    (focused-head (display-heads (session-backend *active-session*) (lab-library)))))

(define-command apply-display-preset-here () ()
  "Search saved Display Lab presets and apply one to this monitor only."
  (let* ((head (current-display))
         (key (getf head :key))
         (library (lab-library)))
    (when *active-session*
      (if (null key)
          (%apply-here nil nil)
          (generix.palette:open-meta-run-picker
           (format nil "Apply preset to ~A" (getf head :name))
           (loop for (name . profile) in (gx.display::display-library-presets library)
                 collect (let ((snapshot profile))
                           (make-instance 'generix.palette:palette-item :kind :cmd :label name
                             :detail (display-preset-name
                                      (find-display-preset (getf snapshot :display-emulation)))
                             :action-fn (lambda () (%apply-here key snapshot)))))
           "No matching presets. Save one in Display Lab.")))))

(define-command bypass-display-here () ()
  "Bypass the KMS filter on the focused display only. Use USE-DEFAULT-DISPLAY-HERE to follow the default."
  (let ((key (getf (current-display) :key)))
    (%apply-here key (and key (profile-with-preset (lab-profile key) :off)))))

(define-command use-default-display-here () ()
  "Remove this display's filter and pointer override and follow the desktop default."
  (%apply-here (getf (current-display) :key) nil))

(define-command toggle-display-emulation () ()
  "Toggle the default filter without resetting custom tuning or overriding any monitor."
  (let ((current (setting-value :display-emulation)))
    (unless (eq current :off) (setf *last-active-display-preset* current))
    (let ((next (if (eq current :off) (or *last-active-display-preset* :sony-pvm) :off)))
      (setf (setting-value :display-emulation :by :command) next)
      (find-display-preset next))))

(define-command cycle-display-preset () ()
  "Cycle through curated display filters for monitors that follow the desktop default."
  (apply-display-preset (next-display-preset) :by :command))
