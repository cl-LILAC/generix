;;;; Display Lab snapshots. Monitor assignments are independent copies.
(in-package #:generix.display-emulation)

(defparameter *profile-settings*
  '(:display-emulation :display-quality :display-ab-split
    :display-scanline :display-mask :display-pitch :display-curvature
    :display-convergence :display-bloom :display-persistence :display-vignette
    :display-tint-amount :gpu-ui-pointer-style :gpu-ui-pointer-diameter
    :gpu-ui-pointer-intensity))

(defun default-display-profile ()
  "Snapshot the current desktop filter and GPU pointer settings, including custom tuning."
  (loop for key in *profile-settings* append (list key (setting-value key))))

(defun check-profile (profile)
  ;; Reject unknown/duplicate keys, partial snapshots and invalid settings before
  ;; applying anything. Values are scalar and use the ordinary setting schema.
  (unless (and (listp profile) (eql (list-length profile) (* 2 (length *profile-settings*)))
               (loop for key in *profile-settings*
                     for value = (getf profile key :missing)
                     always (and (not (eq value :missing))
                                 (typep value (generix.protocol:setting-value-type
                                               (generix.protocol:find-setting key))))))
    (error "Invalid Display Lab preset."))
  profile)

(defun profile-with-preset (profile id &key reset)
  "Return a new profile with curated ID. Off preserves the last tuning until RESET."
  (let ((copy (copy-list profile))
        (p (find-display-preset id)))
    (setf (getf copy :display-emulation) (display-preset-id p))
    (when (or reset (not (eq id :off)))
      (loop for (k v) on (preset-tunables p) by #'cddr do (setf (getf copy k) v)))
    (when reset (setf (getf copy :display-ab-split) 0))
    copy))

(defun apply-default-display-profile (profile)
  "Set the desktop default as one batch, preserving independent monitor assignments."
  (check-profile profile)
  (let ((*applying-display-preset-p* t)
        (generix.settings::*suppress-config-autosave* t))
    (dolist (key (rest *profile-settings*))
      (unless (eql (setting-value key) (getf profile key))
        (setf (setting-value key :by :display-lab) (getf profile key)))))
  ;; One observer notification to the compositor and one settings file write.
  (setf (setting-value :display-emulation :by :display-lab) (getf profile :display-emulation)))

(defun display-profile-path ()
  "Return the Display Lab data file next to the generated settings file."
  (make-pathname :name "display-lab" :type "sexp" :defaults (generix.settings:settings-default-config-path)))

(defstruct display-library
  (path (display-profile-path))
  (presets nil)
  (outputs nil)
  (error nil)
  (generation 0 :type fixnum))

(defun valid-name-p (name)
  (and (stringp name) (<= 1 (length name) 40)
       (every #'graphic-char-p name)
       (plusp (length (string-trim " " name)))))

(defun display-output-key (head &optional heads library)
  "Key a HAL probe by make, model and unit serial. Disambiguate missing or
duplicated serials with the connector. Keep using the connector if LIBRARY
knows a duplicate even when its peer is unplugged. Never persist output handles."
  (flet ((field (h k) (string-trim " " (or (getf h k) ""))))
    (let* ((serial (field head :serial))
           (unit (list (field head :make) (field head :model) serial))
           (unique (and (not (every (lambda (c) (char= c #\0)) serial))
                        (not (string-equal serial "unknown"))
                        (not (and library
                                  (loop for (key) in (display-library-outputs library)
                                        thereis (and (plusp (length (fourth key)))
                                                     (every #'equal unit key)))))
                        (notany (lambda (other)
                                  (and (not (eql (getf other :id) (getf head :id)))
                                       (equal unit (list (field other :make) (field other :model)
                                                         (field other :serial)))))
                                heads))))
      (append unit (list (if unique "" (field head :name)))))))

(defun valid-key-p (key)
  (and (listp key) (eql (list-length key) 4)
       (every (lambda (s) (and (stringp s) (<= (length s) 128))) key)
       (or (plusp (length (third key))) (plusp (length (fourth key))))))

(defun checked-records (records valid-p test)
  (unless (and (listp records) (<= (list-length records) 256))
    (error "Invalid Display Lab collection."))
  (loop for (record . rest) on records
        unless (and (consp record) (funcall valid-p (car record))
                    (not (assoc (car record) rest :test test)) (check-profile (cdr record)))
          do (error "Invalid or duplicate Display Lab entry."))
  records)

(defun load-display-library (&optional (path (display-profile-path)))
  "Read the private preset file as data. Never replace a file that failed validation."
  (let ((library (make-display-library :path path)))
    (handler-case
        (when (probe-file path)
          (with-open-file (in path :external-format :utf-8)
            (with-standard-io-syntax
              (let ((*read-eval* nil))
                (when (> (file-length in) 1048576) (error "Display Lab file is too large."))
                (let ((data (read in)))
                  (unless (and (eql (list-length data) 6) (eql (getf data :version) 1)
                               (eq (read in nil in) in))
                    (error "Unknown Display Lab format."))
                  (let ((saved (checked-records (getf data :presets :missing) #'valid-name-p #'string-equal))
                        (outputs (checked-records (getf data :outputs :missing) #'valid-key-p #'equal)))
                    (setf (display-library-presets library) saved
                          (display-library-outputs library) outputs)))))))
      (error (condition)
        (setf (display-library-error library) condition)
        (warn "Display Lab ignored ~A: ~A" path condition)))
    library))

(defun store-library (library presets outputs)
  ;; Commit to disk before replacing either live collection.
  (when (display-library-error library)
    (error "Repair display-lab.sexp and reload before saving."))
  (checked-records presets #'valid-name-p #'string-equal)
  (checked-records outputs #'valid-key-p #'equal)
  (let ((path (display-library-path library)))
    (ensure-directories-exist path)
    (generix.settings::call-with-private-config path
      (lambda (out)
        (with-standard-io-syntax
          (write (list :version 1 :presets presets :outputs outputs) :stream out)
          (terpri out)))))
  (setf (display-library-presets library) presets
        (display-library-outputs library) outputs)
  (incf (display-library-generation library))
  library)

(defun update-record (records key profile test)
  (let ((others (remove key records :key #'car :test test)))
    (if profile (acons key (copy-list (check-profile profile)) others) others)))

(defun save-display-preset (library name profile)
  "Save an independent named PROFILE, or forget NAME when PROFILE is NIL."
  (store-library library (update-record (display-library-presets library) name profile #'string-equal)
                 (display-library-outputs library)))

(defun set-output-profile (library key profile)
  "Persist a monitor snapshot. NIL restores the desktop default for KEY."
  (store-library library (display-library-presets library)
                 (update-record (display-library-outputs library) key profile #'equal)))

(defun output-profile (library key)
  "Return a copy of KEY's explicit profile, or NIL for inheritance."
  (copy-list (cdr (assoc key (display-library-outputs library) :test #'equal))))

(defun display-heads (backend &optional library)
  "Return live display probes with persistent keys for LIBRARY on a capable backend."
  (when (gx.shader-hal:hal-output-display-filter-supported-p backend)
    (let ((heads (generix.hal:backend-probe-outputs backend)))
      (loop for head in heads when (getf head :enabled)
            collect (list* :key (display-output-key head heads library) head)))))

(defun sync-output-profiles (library engine)
  "Resolve monitor identities to live handles on edits and hotplug, never at idle."
  (let* ((backend (generix.tier1:engine-backend engine))
         (heads (display-heads backend library)))
    (dolist (head heads)
      (let* ((id (getf head :id))
             (out (generix.tier1:engine-find-output engine id))
             (profile (cdr (assoc (getf head :key) (display-library-outputs library) :test #'equal))))
        (when (if profile
                  (sync-display-emulation-to-backend backend :output-id id :profile profile)
                  (gx.shader-hal:hal-inherit-display-filter backend id))
          (when out
            (setf (getf (generix.tier1:output-entry-ext out) :display-profile) profile)))))
    heads))
