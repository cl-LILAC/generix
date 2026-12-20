(in-package #:generix.sheet)

;;; ===========================================================================
;;; Live Desktop & System Data Sources (Zero Duplication Over Generix Models)
;;; ===========================================================================

;;; ---------------------------------------------------------------------------
;;; 1. Generix Protocol Registries (Commands, Protocols, Settings, Apps, Types, Keymaps)
;;; ---------------------------------------------------------------------------

(defclass protocol-registry-source (tabular-source)
  ((registry :initarg :registry :initform :commands :reader protocol-source-registry)
   (rows :initform #() :accessor %registry-rows))
  (:documentation "Live tabular adapter over GENERIX.PROTOCOL registries (:COMMANDS, :PROTOCOLS, :SETTINGS, :APPLICATIONS, :PRESENTATION-TYPES, :KEYMAPS)."))

(defun %registry-columns (reg)
  (ecase reg
    (:commands
     (vector (make-column-spec :key :name :label "Command" :type :string :width 210 :color-role :accent)
             (make-column-spec :key :keybinding :label "Keybinding" :type :string :width 120)
             (make-column-spec :key :args :label "Args" :type :integer :align :right :width 54)
             (make-column-spec :key :doc :label "Documentation" :type :string :width 340)
             (make-column-spec :key :source :label "Source" :type :string :width 180 :color-role :muted)))
    (:protocols
     (vector (make-column-spec :key :name :label "Protocol" :type :string :width 210 :color-role :accent)
             (make-column-spec :key :ops :label "Ops" :type :integer :align :right :width 56)
             (make-column-spec :key :doc :label "Documentation" :type :string :width 360)
             (make-column-spec :key :source :label "Source" :type :string :width 180 :color-role :muted)))
    (:settings
     (vector (make-column-spec :key :name :label "Setting" :type :string :width 200 :color-role :accent)
             (make-column-spec :key :value :label "Value" :type :any :width 150)
             (make-column-spec :key :default :label "Default" :type :any :width 140 :color-role :muted)
             (make-column-spec :key :modified-by :label "Modified" :type :string :width 90)
             (make-column-spec :key :doc :label "Documentation" :type :string :width 300)))
    (:applications
     (vector (make-column-spec :key :name :label "App" :type :string :width 180 :color-role :accent)
             (make-column-spec :key :title :label "Title" :type :string :width 180)
             (make-column-spec :key :activity :label "Activity" :type :string :width 90)
             (make-column-spec :key :doc :label "Documentation" :type :string :width 340)))
    (:presentation-types
     (vector (make-column-spec :key :name :label "Type" :type :string :width 200 :color-role :accent)
             (make-column-spec :key :supertype :label "Supertype" :type :string :width 160)
             (make-column-spec :key :doc :label "Documentation" :type :string :width 360)))
    (:keymaps
     (vector (make-column-spec :key :name :label "Keymap" :type :string :width 200 :color-role :accent)
             (make-column-spec :key :bindings :label "Bindings" :type :integer :align :right :width 80)
             (make-column-spec :key :doc :label "Documentation" :type :string :width 360)))))

(defun %refresh-protocol-registry (src)
  (let* ((reg (protocol-source-registry src))
         (items (ecase reg
                  (:commands (list-commands))
                  (:protocols (list-protocols))
                  (:settings (list-settings))
                  (:applications (list-applications))
                  (:presentation-types (list-presentation-types))
                  (:keymaps (list-keymaps))))
         (sorted (sort (copy-list items) #'string-lessp
                       :key (lambda (d)
                              (string-downcase
                               (symbol-name
                                (ecase reg
                                  (:commands (command-name d))
                                  (:protocols (protocol-name d))
                                  (:settings (setting-name d))
                                  (:applications (application-name d))
                                  (:presentation-types (presentation-type-name d))
                                  (:keymaps (keymap-name d)))))))))
    (setf (%registry-rows src) (coerce sorted 'vector))
    t))

(defmethod initialize-instance :after ((s protocol-registry-source) &key)
  (let ((reg (protocol-source-registry s)))
    (setf (%source-title s) (format nil "Registry: ~A" (string-capitalize (substitute #\Space #\- (symbol-name reg))))
          (%source-columns s) (%registry-columns reg))
    (%refresh-protocol-registry s)))

(defmethod source-row-count ((s protocol-registry-source)) (length (%registry-rows s)))
(defmethod source-row-at ((s protocol-registry-source) idx) (aref (%registry-rows s) idx))
(defmethod source-refresh ((s protocol-registry-source) &key async-channel)
  (declare (ignore async-channel))
  (%refresh-protocol-registry s))

(defun %short-src-path (p)
  (if (pathnamep p) (file-namestring p) ""))

(defmethod source-cell-value ((s protocol-registry-source) row column)
  (let ((dfn (column-derived-fn column)))
    (when dfn (return-from source-cell-value (funcall dfn row))))
  (let ((key (column-key column)))
    (ecase (protocol-source-registry s)
      (:commands
       (case key
         (:name (string-downcase (symbol-name (command-name row))))
         (:keybinding (or (command-keybinding-hint row) ""))
         (:args (length (command-arg-specs row)))
         (:doc (or (command-documentation row) ""))
         (:source (%short-src-path (command-source-location row)))))
      (:protocols
       (case key
         (:name (string-downcase (symbol-name (protocol-name row))))
         (:ops (length (protocol-operations row)))
         (:doc (or (protocol-documentation row) ""))
         (:source (%short-src-path (protocol-source-location row)))))
      (:settings
       (case key
         (:name (string-downcase (symbol-name (setting-name row))))
         (:value (setting-display-value row))
         (:default (setting-display-value row :default-p t))
         (:modified-by (string-downcase (symbol-name (setting-modified-by row))))
         (:doc (or (setting-documentation row) ""))))
      (:applications
       (case key
         (:name (string-downcase (symbol-name (application-name row))))
         (:title (or (application-title row) ""))
         (:activity (string-downcase (symbol-name (application-default-activity row))))
         (:doc (or (application-documentation row) ""))))
      (:presentation-types
       (case key
         (:name (string-downcase (symbol-name (presentation-type-name row))))
         (:supertype (string-downcase (symbol-name (presentation-type-supertype row))))
         (:doc (or (presentation-type-documentation row) ""))))
      (:keymaps
       (case key
         (:name (string-downcase (symbol-name (keymap-name row))))
         (:bindings (hash-table-count (keymap-bindings row)))
         (:doc (or (keymap-documentation row) "")))))))

(defmethod source-drill-down ((s protocol-registry-source) row column)
  (declare (ignore column))
  (case (protocol-source-registry s)
    (:protocols
     (let ((ops (protocol-operations row)))
       (when ops
         (make-tabular-source ops :title (format nil "Protocol: ~A" (protocol-name row))))))
    (:keymaps
     (let ((rows nil))
       (maphash (lambda (chord action)
                  (push (list :chord (format-key-chord (car chord) (cdr chord))
                              :command (car action)
                              :arg (cdr action))
                        rows))
                (keymap-bindings row))
       (when rows
         (make-tabular-source (sort rows #'string< :key (lambda (r) (getf r :chord)))
                              :title (format nil "Keymap: ~A" (keymap-name row))))))
    (otherwise nil)))

;;; ---------------------------------------------------------------------------
;;; 2. Live /proc Processes (via GENERIX.PROCESS-INSPECTOR, Privacy-Safe)
;;; ---------------------------------------------------------------------------

(defclass process-table-source (tabular-source)
  ((rows :initform #() :accessor %process-rows))
  (:documentation "Live tabular adapter over Linux /proc OS-PROCESS presentations with FD/Map/Thread drill-down."))

(defun %refresh-processes (src)
  (let* ((procs (generix.process-inspector:list-processes))
         (sorted (sort (copy-list procs) #'> :key #'generix.process-inspector:process-rss)))
    (setf (%process-rows src) (coerce sorted 'vector))
    t))

(defmethod initialize-instance :after ((s process-table-source) &key)
  (setf (%source-title s) "Live Processes (/proc)"
        (%source-columns s)
        (vector (make-column-spec :key :pid :label "PID" :type :integer :align :right :width 68)
                (make-column-spec :key :ppid :label "PPID" :type :integer :align :right :width 68 :color-role :muted)
                (make-column-spec :key :name :label "Name" :type :string :width 190 :color-role :accent)
                (make-column-spec :key :state :label "St" :type :string :align :center :width 42)
                (make-column-spec :key :cpu :label "CPU %" :type :float :align :right :width 90
                                  :bar-max 100.0 :bar-role :warn)
                (make-column-spec :key :rss :label "RSS" :type :bytes :align :right :width 110
                                  :bar-max :auto :bar-role :accent)
                (make-column-spec :key :threads :label "Thr" :type :integer :align :right :width 52)
                (make-column-spec :key :nice :label "NI" :type :integer :align :right :width 44)))
  (%refresh-processes s))

(defmethod source-row-count ((s process-table-source)) (length (%process-rows s)))
(defmethod source-row-at ((s process-table-source) idx) (aref (%process-rows s) idx))
(defmethod source-refresh ((s process-table-source) &key async-channel)
  (declare (ignore async-channel))
  (%refresh-processes s))

(defmethod source-cell-value ((s process-table-source) row column)
  (let ((dfn (column-derived-fn column)))
    (when dfn (return-from source-cell-value (funcall dfn row))))
  (case (column-key column)
    (:pid (generix.process-inspector:process-pid row))
    (:ppid (generix.process-inspector:process-ppid row))
    (:name (generix.process-inspector:process-name row))
    (:state (generix.process-inspector:process-state row))
    (:cpu (or (generix.process-inspector:process-delta-cpu row)
              (generix.process-inspector:process-cpu row) 0.0))
    (:rss (generix.process-inspector:process-rss row))
    (:threads (generix.process-inspector:process-threads row))
    (:nice (generix.process-inspector:process-nice row))))

(defmethod source-drill-down ((s process-table-source) row column)
  (declare (ignore column))
  (let* ((pid (generix.process-inspector:process-pid row))
         (detail (ignore-errors (generix.process-inspector:read-process-detail pid))))
    (when detail
      (let ((fds (generix.process-inspector::process-detail-fds detail))
            (threads (generix.process-inspector::process-detail-tasks detail)))
        (cond
          (fds (make-tabular-source fds :title (format nil "PID ~D (~A) FDs" pid (generix.process-inspector:process-name row))))
          (threads (make-tabular-source threads :title (format nil "PID ~D (~A) Threads" pid (generix.process-inspector:process-name row))))
          (t nil))))))

;;; ---------------------------------------------------------------------------
;;; 3. Hardware Device Tree (/sys via GENERIX.PROCESS-INSPECTOR)
;;; ---------------------------------------------------------------------------

(defclass device-tree-source (tabular-source)
  ((rows :initform #() :accessor %device-rows))
  (:documentation "Live tabular adapter over Linux /sys HW-DEVICE presentations."))

(defun %refresh-devices (src)
  (let ((devs (ignore-errors (generix.process-inspector:scan-device-tree))))
    (setf (%device-rows src) (coerce (or devs nil) 'vector))
    t))

(defmethod initialize-instance :after ((s device-tree-source) &key)
  (setf (%source-title s) "Hardware Devices (/sys)"
        (%source-columns s)
        (vector (make-column-spec :key :subsystem :label "Bus" :type :string :width 76 :color-role :accent)
                (make-column-spec :key :id :label "Device ID" :type :string :width 150)
                (make-column-spec :key :name :label "Name" :type :string :width 220)
                (make-column-spec :key :driver :label "Driver" :type :string :width 130)
                (make-column-spec :key :summary :label "Summary" :type :string :width 260 :color-role :muted)))
  (%refresh-devices s))

(defmethod source-row-count ((s device-tree-source)) (length (%device-rows s)))
(defmethod source-row-at ((s device-tree-source) idx) (aref (%device-rows s) idx))
(defmethod source-refresh ((s device-tree-source) &key async-channel)
  (declare (ignore async-channel))
  (%refresh-devices s))

(defmethod source-cell-value ((s device-tree-source) row column)
  (let ((dfn (column-derived-fn column)))
    (when dfn (return-from source-cell-value (funcall dfn row))))
  (case (column-key column)
    (:subsystem (string-downcase (symbol-name (generix.process-inspector:hw-device-subsystem row))))
    (:id (generix.process-inspector:hw-device-id row))
    (:name (generix.process-inspector:hw-device-name row))
    (:driver (or (generix.process-inspector:hw-device-driver row) ""))
    (:summary (or (generix.process-inspector:hw-device-summary row) ""))))

(defmethod source-drill-down ((s device-tree-source) row column)
  (declare (ignore column))
  (let ((attrs (generix.process-inspector:hw-device-attributes row)))
    (when attrs
      (make-tabular-source attrs :title (format nil "Device: ~A" (generix.process-inspector:hw-device-name row))))))

;;; ---------------------------------------------------------------------------
;;; 4. Directory Listing (via GENERIX.FILE-BROWSER FS-ENTRY Presentations)
;;; ---------------------------------------------------------------------------

(defclass directory-table-source (tabular-source)
  ((directory :initarg :directory :initform (user-homedir-pathname) :accessor directory-source-path)
   (rows :initform #() :accessor %dir-rows))
  (:documentation "Live tabular adapter over GENERIX.FILE-BROWSER FS-ENTRY objects with directory drill-down."))

(defun %refresh-directory (src)
  (let* ((dir (uiop:ensure-directory-pathname (directory-source-path src)))
         (entries (ignore-errors (generix.file-browser::directory-entries dir))))
    (setf (%source-title src) (format nil "Dir: ~A" (namestring dir))
          (%dir-rows src) (coerce (or entries nil) 'vector))
    t))

(defmethod initialize-instance :after ((s directory-table-source) &key)
  (setf (%source-columns s)
        (vector (make-column-spec :key :name :label "Name" :type :string :width 240 :color-role :accent)
                (make-column-spec :key :kind :label "Kind" :type :string :width 88)
                (make-column-spec :key :size :label "Size" :type :bytes :align :right :width 116
                                  :bar-max :auto :bar-role :ok)
                (make-column-spec :key :mode :label "Mode" :type :string :width 96 :color-role :muted)
                (make-column-spec :key :hidden-p :label "Hidden" :type :boolean :align :center :width 66)))
  (%refresh-directory s))

(defmethod source-row-count ((s directory-table-source)) (length (%dir-rows s)))
(defmethod source-row-at ((s directory-table-source) idx) (aref (%dir-rows s) idx))
(defmethod source-refresh ((s directory-table-source) &key async-channel)
  (declare (ignore async-channel))
  (%refresh-directory s))

(defmethod source-cell-value ((s directory-table-source) row column)
  (let ((dfn (column-derived-fn column)))
    (when dfn (return-from source-cell-value (funcall dfn row))))
  (case (column-key column)
    (:name (generix.file-browser:entry-name row))
    (:kind (generix.file-browser:entry-kind row))
    (:size (generix.file-browser:entry-size row))
    (:mode (generix.file-browser::entry-rwx-mode row))
    (:hidden-p (if (generix.file-browser::entry-hidden-p row) t :false))))

(defmethod source-location-of-row ((s directory-table-source) row)
  (unless (typep row 'generix.file-browser:fs-directory)
    (generix.file-browser:entry-path row)))

(defmethod source-drill-down ((s directory-table-source) row column)
  (declare (ignore column))
  (when (typep row 'generix.file-browser:fs-directory)
    (make-instance 'directory-table-source :directory (generix.file-browser:entry-path row))))

;;; ---------------------------------------------------------------------------
;;; 5. Switchyard Fleet Inventory (Async CLI JSON, Raw Numeric Fields Preserved)
;;; ---------------------------------------------------------------------------

(defvar *switchyard-fetch-fn* nil
  "Optional test override (LAMBDA (TOPIC)) returning a parsed JSON hash-table for SWITCHYARD-TABLE-SOURCE.")

(defclass switchyard-table-source (tabular-source)
  ((topic :initarg :topic :initform :hosts :reader switchyard-source-topic)
   (rows :initform #() :accessor %sy-rows)
   (last-error :initform nil :accessor switchyard-source-error))
  (:documentation "Tabular adapter over Switchyard CLI JSON inventory (:HOSTS, :LEASES, :COMPUTE, :ARTIFACTS) preserving raw numeric fields."))

(defun %sy-topic-spec (topic)
  (ecase topic
    (:hosts     (values '("switchyard" "hosts" "--json") "hosts" "Switchyard Hosts"))
    (:leases    (values '("switchyard" "lease" "list" "--json") "ledgers" "Switchyard Leases"))
    (:compute   (values '("switchyard" "compute" "hosts" "--json") "hosts" "Switchyard Compute Pool"))
    (:artifacts (values '("switchyard" "artifact" "list" "--json") "artifacts" "Switchyard Artifacts"))))

(defun %fetch-switchyard-records (topic)
  (multiple-value-bind (argv key title) (%sy-topic-spec topic)
    (declare (ignore title))
    (let ((parsed
            (if *switchyard-fetch-fn*
                (funcall *switchyard-fetch-fn* topic)
                (multiple-value-bind (out err code)
                    (generix.async:run-bounded-command argv :timeout 5 :ignore-error-status t)
                  (if (and (eql code 0) (plusp (length out)))
                      (parse-json out)
                      (error "switchyard exited ~A: ~A" code (string-trim '(#\Newline #\Space) err)))))))
      (if (hash-table-p parsed)
          (let ((recs (json-field parsed key)))
            (if (vectorp recs) recs #()))
          #()))))

(defun %apply-sy-records (src records)
  (let ((vec (coerce records 'vector)))
    (setf (%sy-rows src) vec
          (switchyard-source-error src) nil)
    (when (plusp (length vec))
      (setf (%source-columns src) (%discover-columns vec :hash-table))))
  t)

(defmethod initialize-instance :after ((s switchyard-table-source) &key (eager-p nil))
  (multiple-value-bind (argv key title) (%sy-topic-spec (switchyard-source-topic s))
    (declare (ignore argv key))
    (setf (%source-title s) title
          (%source-columns s) (vector (make-column-spec :key "id" :label "ID" :width 140)
                                      (make-column-spec :key "status" :label "Status" :width 140))))
  (when (or eager-p *switchyard-fetch-fn*)
    (handler-case (%apply-sy-records s (%fetch-switchyard-records (switchyard-source-topic s)))
      (error (c) (setf (switchyard-source-error s) (princ-to-string c))))))

(defmethod source-row-count ((s switchyard-table-source)) (length (%sy-rows s)))
(defmethod source-row-at ((s switchyard-table-source) idx) (aref (%sy-rows s) idx))
(defmethod source-cell-value ((s switchyard-table-source) row column)
  (let ((dfn (column-derived-fn column)))
    (when dfn (return-from source-cell-value (funcall dfn row))))
  (when (hash-table-p row)
    (let ((k (column-key column)))
      (if (%sensitive-key-p k) "[redacted]" (gethash k row)))))

(defmethod source-refresh ((s switchyard-table-source) &key async-channel)
  (let ((topic (switchyard-source-topic s)))
    (if async-channel
        (progn
          (generix.async:submit-async-job
           (lambda () (%fetch-switchyard-records topic))
           :channel async-channel
           :name "Sheet Switchyard fetch")
          t)
        (handler-case (%apply-sy-records s (%fetch-switchyard-records topic))
          (error (c) (setf (switchyard-source-error s) (princ-to-string c)) nil)))))

;;; ---------------------------------------------------------------------------
;;; Built-in Source Catalog
;;; ---------------------------------------------------------------------------

(defparameter *builtin-source-specs*
  '((:commands     "Commands"     "Registered Generix desktop commands")
    (:settings     "Settings"     "Live typed Generix desktop settings")
    (:protocols    "Protocols"    "Registered CLOS protocols")
    (:applications "Apps"         "Registered native Generix applications")
    (:keymaps      "Keymaps"      "Live introspectable desktop keymaps")
    (:processes    "Processes"    "Live Linux /proc processes")
    (:devices      "Devices"      "Live Linux /sys hardware device tree")
    (:directory    "Files (~)"    "Home directory entries (FS-ENTRY)")
    (:switchyard   "Switchyard"   "Switchyard fleet hosts inventory"))
  "Ordered catalog of built-in live sources accessible from Lisp Sheet's source selector.")

(defun list-builtin-sources ()
  "Return the catalog of built-in live sources as ((ID LABEL DESCRIPTION) ...)."
  (copy-list *builtin-source-specs*))

(defun open-builtin-source (id &key directory)
  "Instantiate and return a built-in live TABULAR-SOURCE identified by keyword ID."
  (ecase id
    ((:commands :protocols :settings :applications :presentation-types :keymaps)
     (make-instance 'protocol-registry-source :registry id))
    (:processes (make-instance 'process-table-source))
    (:devices (make-instance 'device-tree-source))
    (:directory (make-instance 'directory-table-source :directory (or directory (user-homedir-pathname))))
    (:switchyard (make-instance 'switchyard-table-source :topic :hosts :eager-p nil))
    (:switchyard-leases (make-instance 'switchyard-table-source :topic :leases :eager-p nil))
    (:switchyard-compute (make-instance 'switchyard-table-source :topic :compute :eager-p nil))
    (:switchyard-artifacts (make-instance 'switchyard-table-source :topic :artifacts :eager-p nil))))
