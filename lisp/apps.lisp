(in-package #:generix.apps)

;;; ---------------------------------------------------------------------------
;;; 1. Presentation Listener Application (Graduated to Tileable Native Window)
;;; ---------------------------------------------------------------------------

(defclass presentation-listener-app ()
  ((input-buffer   :initform "" :accessor listener-app-input-buffer)
   (history        :initform nil :accessor listener-app-history)
   (last-action    :initform "Click CL-USER> to type, or click any pill to inspect/splice."
                   :accessor listener-app-last-action)
   (focused-p      :initform nil :accessor listener-app-focused-p)
   (splice-table   :initform (make-hash-table :test #'eql) :accessor listener-app-splice-table)
   (next-splice-id :initform 0 :accessor %listener-next-splice-id)))

(defmethod app-title ((app presentation-listener-app))
  (declare (ignore app))
  "Presentation Listener")

(defun listener-app-push-history (app input output-label &key objects error-p)
  (push (make-listener-entry :input input
                             :output-label output-label
                             :objects objects
                             :error-p error-p)
        (listener-app-history app))
  (when (> (length (listener-app-history app)) 20)
    (setf (listener-app-history app) (subseq (listener-app-history app) 0 20))))

(defun listener-app-splice-object (app obj label)
  (let ((sid (incf (%listener-next-splice-id app))))
    (setf (gethash sid (listener-app-splice-table app)) obj
          (listener-app-input-buffer app)
          (concatenate 'string (listener-app-input-buffer app) (format nil "(%obj ~D)" sid))
          (listener-app-last-action app) (format nil "Spliced ~A as (%obj ~D)" label sid))
    sid))

(defmethod app-render ((app presentation-listener-app) pane)
  (let* ((eng (pane-ctx-engine pane))
         (win (pane-ctx-window pane))
         (active (engine-list-active-surfaces eng)))
    (pane-header pane "Presentation Listener" :badge "LISTENER")
    (pane-input-box pane "CL-USER> " (listener-app-input-buffer app)
                    :focused-p (listener-app-focused-p app)
                    :action-fn (lambda (h e)
                                 (declare (ignore h))
                                 (setf (listener-app-focused-p app) t
                                       (engine-focused-surface-id e)
                                       (surface-entry-id (window-entry win)))
                                 (backend-set-input-grab (engine-backend e) +hal-grab-keyboard+)))
    ;; Recent evaluated Listener history
    (when (listener-app-history app)
      (dolist (entry (subseq (listener-app-history app)
                             0 (min 3 (length (listener-app-history app)))))
        (pane-text-line pane (format nil "> ~A" (listener-entry-input entry)) :color #x7A849EFF)
        (if (listener-entry-objects entry)
            (pane-pill-row pane
                           (mapcar (lambda (spec)
                                     (destructuring-bind (obj ptype lbl) spec
                                       (list lbl obj ptype
                                             (cond ((eq ptype 'worker-result) #x9ECE6AFF)
                                                   ((eq ptype 'desktop-setting) #x7DCFFFFF)
                                                   (t #xBB9AF7FF)))))
                                   (listener-entry-objects entry))
                           :indent 6)
            (pane-text-line pane (listener-entry-output-label entry)
                            :color (if (listener-entry-error-p entry) #xF7768EFF #x9ECE6AFF)
                            :indent 8)))
      (pane-divider pane))
    ;; Live Activity windows as clickable Presentations
    (pane-text-line pane (format nil "ACTIVE WINDOWS [~S]:" (engine-active-activity eng))
                    :font :ui-bold)
    (pane-scroll-list
     pane active
     (lambda (p entry)
       (let ((lbl (format nil "#<~A ~X ~S ~Dx~D~A>"
                          (if (eq (surface-entry-kind entry) :native) "NATIVE-WIN" "WAYLAND-WIN")
                          (surface-entry-id entry)
                          (surface-entry-title entry)
                          (surface-entry-width entry)
                          (surface-entry-height entry)
                          (if (surface-entry-floating-p entry) " FLOAT" ""))))
         (pane-pill p lbl entry 'desktop-window
                    :border-rgba (if (= (surface-entry-id entry) (engine-focused-surface-id eng))
                                     #x7DCFFFFF
                                     (if (eq (surface-entry-kind entry) :native) #xBB9AF7FF #x64B5F6FF))))))
    (pane-divider pane)
    (pane-text-line pane (listener-app-last-action app) :font :ui-small)))

(defmethod app-handle-click ((app presentation-listener-app) win eng box)
  (declare (ignore win eng))
  (let ((obj (presentation-box-object box)))
    (cond
      ((and (listener-app-focused-p app)
            (> (length (listener-app-input-buffer app)) 0)
            obj)
       (listener-app-splice-object app obj (presentation-box-label box)))
      ((typep obj 'surface-entry)
       (invoke-command 'focus-window obj))
      (obj
       (invoke-command 'inspect-anything obj)))))

(defmethod app-handle-key ((app presentation-listener-app) win eng kc ks mods st)
  (declare (ignore win kc))
  (when (and (= st +hal-key-pressed+) (listener-app-focused-p app))
    (let ((ctrl-p (logtest mods #x04)))
      (cond
        ((= ks #xFF1B)
         (setf (listener-app-focused-p app) nil)
         (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
         t)
        ((= ks #xFF0D)
         (invoke-command 'eval-listener app)
         t)
        ((= ks #xFF08)
         (let ((buf (listener-app-input-buffer app)))
           (when (> (length buf) 0)
             (setf (listener-app-input-buffer app) (subseq buf 0 (1- (length buf))))))
         t)
        ((and ctrl-p (= ks #x76)) ;; Ctrl+V -> paste first line from Wayland clipboard
         (let ((clip (and eng (engine-backend eng)
                          (backend-clipboard-get (engine-backend eng)))))
           (when (and clip (> (length clip) 0))
             (let* ((nl (position-if (lambda (c) (or (char= c #\Newline) (char= c #\Return))) clip))
                    (seg (if nl (subseq clip 0 nl) clip)))
               (setf (listener-app-input-buffer app)
                     (concatenate 'string (listener-app-input-buffer app) seg)))))
         t)
        ((and (>= ks #x20) (<= ks #x7E) (not ctrl-p))
         (setf (listener-app-input-buffer app)
               (concatenate 'string (listener-app-input-buffer app) (string (code-char ks))))
         t)
        (t nil)))))

(define-application presentation-listener
    (:title "Presentation Listener" :default-activity :dev)
  "Interactive Genera-style Common Lisp Listener with typed presentations and splicing."
  (make-instance 'presentation-listener-app))

;;; ---------------------------------------------------------------------------
;;; Open CLOS Object Inspection Methods (INSPECT-OBJECT generic)
;;; Any application or user class can specialize (INSPECT-OBJECT OBJ PANE) live!
;;; ---------------------------------------------------------------------------

(defmethod inspect-object ((obj null) pane)
  (declare (ignore obj))
  (pane-text-line pane "No object selected." :font :ui-bold)
  (pane-text-line pane "Click any presentation button or press Super+? to probe a window.")
  (pane-divider pane)
  (pane-text-line pane (format nil "PROTOCOLS: ~D  APPS: ~D  COMMANDS: ~D  SETTINGS: ~D  KEYMAPS: ~D  THEMES: ~D"
                               (length (list-protocols))
                               (length (list-applications))
                               (length (list-commands))
                               (length (list-settings))
                               (length (list-keymaps))
                               (length (list-themes)))
                  :font :mono-small))

(defmethod inspect-object ((obj motif-theme) pane)
  (let ((cr (theme-chrome-ramp obj))
        (ar (theme-active-ramp obj)))
    (pane-text-line pane (format nil "THEME:    ~S" (theme-name obj)) :font :ui-bold)
    (pane-text-line pane (theme-documentation obj) :font :ui-small)
    (pane-text-line pane (format nil "ACTIVE:   #x~8,'0X   CHROME:   #x~8,'0X"
                                 (theme-active-base obj) (theme-chrome-base obj)) :font :mono-small)
    (pane-text-line pane (format nil "BACKDROP: #x~8,'0X (~S)  WELL: #x~8,'0X"
                                 (theme-backdrop-base obj) (theme-backdrop-pattern obj)
                                 (theme-well-base obj)) :font :mono-small)
    (pane-text-line pane (format nil "RAMPS:    chrome hi=#x~8,'0X lo=#x~8,'0X | active hi=#x~8,'0X"
                                 (bevel-ramp-hi cr) (bevel-ramp-lo cr) (bevel-ramp-hi ar)) :font :mono-small)
    (pane-divider pane)
    (pane-pill-row
     pane
     (list (list "[ACTIVATE THEME]" obj 'presentation-object #x7DCFFFFF
                 (lambda (h e) (declare (ignore h e))
                   (setf (setting-value :active-theme :by :inspector) (theme-name obj))))
           (list "[EDIT SOURCE]" obj 'presentation-object #xBB9AF7FF
                 (lambda (h e) (declare (ignore h e))
                   (invoke-command 'edit-source obj)))))))

;;; Open Genera Mouse-Documentation pointer action descriptions for core desktop objects
(defmethod describe-pointer-actions ((obj surface-entry))
  (values (format nil "#<~A ~S ~Dx~D>"
                  (if (eq (surface-entry-kind obj) :native) "NATIVE-WIN" "WAYLAND-WIN")
                  (surface-entry-title obj) (surface-entry-width obj) (surface-entry-height obj))
          "Focus Window / Drag if Floating"
          "Splice Window into Listener"
          "Inspect / Toggle Float"))

(defmethod describe-pointer-actions ((obj command-descriptor))
  (values (format nil "#<COMMAND ~A>" (command-name obj))
          "Inspect Command"
          "Splice into Listener"
          "Edit Command Source"))

(defmethod describe-pointer-actions ((obj setting-descriptor))
  (values (format nil "#<SETTING ~S = ~S>" (setting-name obj) (setting-value (setting-name obj)))
          "Inspect / Adjust Setting"
          "Splice into Listener"
          "Reset / Edit Source"))

(defmethod describe-pointer-actions ((obj sbcl-worker))
  (values (format nil "#<SBCL-WORKER ~S pid=~D ~S>"
                  (worker-name obj) (worker-pid obj) (worker-status obj))
          "Inspect Sandbox Worker"
          "Splice Worker into Listener"
          "Kill / Respawn Worker"))

(defmethod inspect-object (obj pane)
  "Generic fallback inspector for any Lisp / CLOS object via SB-MOP."
  (pane-text-line pane (format nil "TYPE: ~S" (type-of obj)) :font :ui-bold)
  (pane-text-line pane (format nil "VALUE: ~S" obj) :font :mono-small)
  (when (typep obj 'standard-object)
    (pane-divider pane)
    (let ((slots (sb-mop:class-slots (class-of obj))))
      (pane-scroll-list
       pane slots
       (lambda (p sd)
         (let* ((sname (sb-mop:slot-definition-name sd))
                (val (if (slot-boundp obj sname) (slot-value obj sname) :unbound)))
           (pane-text-line p (format nil "  ~S: ~S" sname val) :font :mono-small)))))))

(defmethod inspect-object ((obj surface-entry) pane)
  (pane-text-line pane (format nil "TYPE:     ~A (~A)"
                               'desktop-window (surface-entry-kind obj))
                  :font :ui-bold)
  (pane-text-line pane (format nil "HANDLE:   0x~X" (surface-entry-id obj)) :font :mono-small)
  (pane-text-line pane (format nil "APP-ID:   ~S" (surface-entry-app-id obj)) :font :mono-small)
  (pane-text-line pane (format nil "TITLE:    ~S" (surface-entry-title obj)))
  (pane-text-line pane (format nil "ACTIVITY: ~S   MODE: ~A   GEOM: (~D,~D) ~Dx~D"
                               (surface-entry-activity obj)
                               (if (surface-entry-floating-p obj)
                                   (format nil "FLOAT(z=~D)" (surface-entry-z-order obj))
                                   "TILED")
                               (surface-entry-x obj) (surface-entry-y obj)
                               (surface-entry-width obj) (surface-entry-height obj))
                  :font :mono-small)
  (pane-divider pane)
  (pane-pill-row
   pane
   (list (list (if (surface-entry-floating-p obj) "[TILE]" "[FLOAT]")
               obj 'presentation-object #xBB9AF7FF
               (lambda (h e) (declare (ignore h e)) (invoke-command 'toggle-floating obj)))
         (list "[PROMOTE MASTER]" obj 'presentation-object #x7DCFFFFF
               (lambda (h e) (declare (ignore h e)) (invoke-command 'promote-master obj)))
         (list "[MOVE -> :WEB]" obj 'presentation-object #xE0AF68FF
               (lambda (h e) (declare (ignore h e)) (invoke-command 'move-window-to-activity obj :web)))
         (list "[CLOSE]" obj 'presentation-object #xF7768EFF
               (lambda (h e) (declare (ignore h e)) (invoke-command 'close-window obj))))))

(defmethod inspect-object ((obj setting-descriptor) pane)
  (let* ((sname (setting-name obj))
         (val (setting-value sname)))
    (pane-text-line pane (format nil "SETTING:  ~S" sname) :font :ui-bold)
    (pane-text-line pane (format nil "VALUE:    ~S  (default ~S)" val (setting-default-value obj)) :font :mono-small)
    (pane-text-line pane (format nil "TYPE:     ~S  (by ~S)"
                                 (setting-value-type obj) (setting-modified-by obj)) :font :mono-small)
    (pane-text-line pane (setting-documentation obj) :font :ui-small)
    (pane-divider pane)
    (let ((pills (list (list "[EDIT SOURCE]" obj 'presentation-object #xBB9AF7FF
                             (lambda (h e) (declare (ignore h e)) (invoke-command 'edit-source obj))))))
      (when (eq sname :window-gap)
        (push (list "[GAP -8]" :gap-dec 'presentation-object #x7DCFFFFF
                    (lambda (h e)
                      (declare (ignore h e))
                      (setf (setting-value :window-gap :by :inspector)
                            (max 0 (- (setting-value :window-gap) 8)))))
              pills)
        (push (list "[GAP +8]" :gap-inc 'presentation-object #x7DCFFFFF
                    (lambda (h e)
                      (declare (ignore h e))
                      (setf (setting-value :window-gap :by :inspector)
                            (min 64 (+ (setting-value :window-gap) 8)))))
              pills))
      (pane-pill-row pane pills))))

(defmethod inspect-object ((obj protocol-descriptor) pane)
  (pane-text-line pane (format nil "PROTOCOL: ~A" (protocol-name obj)) :font :ui-bold)
  (pane-text-line pane (format nil "SOURCE:   ~A" (protocol-source-location obj)) :font :mono-small)
  (pane-pill pane "[EDIT SOURCE]" obj 'presentation-object
             :border-rgba #xBB9AF7FF
             :action-fn (lambda (h e) (declare (ignore h e)) (invoke-command 'edit-source obj)))
  (pane-text-line pane (format nil "OPS (~D):" (length (protocol-operations obj))) :font :ui-bold)
  (pane-scroll-list
   pane (protocol-operations obj)
   (lambda (p op)
     (pane-text-line p (format nil "  ~A ~S" (getf op :name) (getf op :lambda-list))
                     :font :mono-small))))

(defmethod inspect-object ((obj application-descriptor) pane)
  (pane-text-line pane (format nil "APPLICATION: ~A" (application-name obj)) :font :ui-bold)
  (pane-text-line pane (format nil "TITLE:       ~S" (application-title obj)))
  (pane-text-line pane (application-documentation obj) :font :ui-small)
  (pane-divider pane)
  (pane-pill-row
   pane
   (list (list "[LAUNCH APPLICATION]" obj 'presentation-object #x9ECE6AFF
               (lambda (h e) (declare (ignore h)) (launch-application (application-name obj) e)))
         (list "[EDIT SOURCE]" obj 'presentation-object #xBB9AF7FF
               (lambda (h e) (declare (ignore h e)) (invoke-command 'edit-source obj))))))

(defmethod inspect-object ((obj command-descriptor) pane)
  (pane-text-line pane (format nil "COMMAND:  ~A" (command-name obj)) :font :ui-bold)
  (pane-text-line pane (format nil "KEYBIND:  ~A" (or (command-keybinding-hint obj) "-")) :font :mono-small)
  (pane-text-line pane (format nil "ARGS:     ~S" (command-arg-specs obj)) :font :mono-small)
  (pane-text-line pane (command-documentation obj) :font :ui-small)
  (pane-divider pane)
  (pane-pill pane "[EDIT SOURCE]" obj 'presentation-object
             :border-rgba #xBB9AF7FF
             :action-fn (lambda (h e) (declare (ignore h e)) (invoke-command 'edit-source obj))))

(defmethod inspect-object ((obj keymap-descriptor) pane)
  (pane-text-line pane (format nil "KEYMAP:   ~A (~D bindings)"
                               (keymap-name obj) (hash-table-count (keymap-bindings obj)))
                  :font :ui-bold)
  (pane-text-line pane (keymap-documentation obj) :font :ui-small)
  (pane-divider pane)
  (let ((entries '()))
    (maphash (lambda (k v) (push (cons k v) entries)) (keymap-bindings obj))
    (pane-scroll-list
     pane (nreverse entries)
     (lambda (p pair)
       (pane-text-line p (format nil "  ~18A -> ~A~@[ ~S~]"
                                 (format-key-chord (caar pair) (cdar pair))
                                 (cadr pair) (cddr pair))
                       :font :mono-small)))))

(defmethod inspect-object ((obj sbcl-worker) pane)
  (pane-text-line pane (format nil "WORKER:   ~S (pid=~D)" (worker-name obj) (worker-pid obj))
                  :font :ui-bold)
  (pane-text-line pane (format nil "STATUS:   ~S   LIMIT: ~DMB   JOBS: ~D"
                               (worker-status obj) (worker-memory-mb obj) (worker-job-count obj))
                  :font :mono-small)
  (when (member (worker-status obj) '(:ready :busy))
    (pane-divider pane)
    (pane-pill pane "[KILL WORKER]" obj 'presentation-object
               :border-rgba #xF7768EFF
               :action-fn (lambda (h e) (declare (ignore h e)) (kill-worker obj)))))

(defmethod inspect-object ((obj worker-eval-result) pane)
  (pane-text-line pane (format nil "WORKER RESULT [~A] (~Dms)"
                               (worker-eval-result-worker-name obj)
                               (worker-eval-result-elapsed-ms obj))
                  :font :ui-bold)
  (pane-text-line pane (format nil "EXPR: ~A" (worker-eval-result-expr obj)) :font :mono-small)
  (pane-text-line pane (format nil "VAL:  ~A" (worker-eval-result-value-str obj)) :font :mono-small))

;;; ---------------------------------------------------------------------------
;;; 2. Live Object & Fault Recovery Inspector Application
;;; ---------------------------------------------------------------------------

(defclass object-inspector-app ()
  ((target      :initform nil :accessor inspector-app-target)
   (target-type :initform nil :accessor inspector-app-target-type)))

(defmethod app-title ((app object-inspector-app))
  (declare (ignore app))
  "Object Inspector")

(defmethod app-render ((app object-inspector-app) pane)
  (let* ((eng (pane-ctx-engine pane))
         (hook (engine-layout-hook eng))
         (tripped (guarded-hook-tripped-p hook))
         (obj (inspector-app-target app)))
    (pane-header pane (if tripped "Fault Recovery Inspector" "Object Inspector")
                 :badge (if tripped "FALLBACK" "INSPECT")
                 :accent-rgba (if tripped #xF7768EFF #xBB9AF7FF))
    (if tripped
        (progn
          (pane-text-line pane "CIRCUIT BREAKER TRIPPED - ROLLED BACK TO LAST-GOOD" :color #xF7768EFF)
          (pane-text-line pane (format nil "HOOK:   ~S   FAULTS: ~D"
                                       (guarded-hook-name hook) (guarded-hook-fault-count hook))
                          :color #xFFD0D8FF)
          (pane-text-line pane (format nil "ERROR:  ~A" (guarded-hook-last-condition-message hook))
                          :color #xFFE5B4FF)
          (pane-divider pane)
          (pane-pill-row
           pane
           (list (list "[EDIT SOURCE]" hook 'presentation-object #xBB9AF7FF
                       (lambda (h e) (declare (ignore h e)) (invoke-command 'edit-source hook)))
                 (list "[RESET-HOOK]" hook 'presentation-object #xF7768EFF
                       (lambda (h e) (declare (ignore h e)) (invoke-command 'reset-layout-hook hook))))))
        (inspect-object obj pane))))

(defmethod app-handle-click ((app object-inspector-app) win eng box)
  (declare (ignore app win eng box))
  nil)

(defmethod app-handle-key ((app object-inspector-app) win eng kc ks mods st)
  (declare (ignore app win eng kc ks mods st))
  nil)

(define-application object-inspector
    (:title "Object Inspector" :default-activity :dev)
  "Live CLOS/struct Object Inspector and automatic Fault Recovery Inspector."
  (make-instance 'object-inspector-app))

;;; ---------------------------------------------------------------------------
;;; 3. Live Document Examiner Application (Option B Graduated to Native Window)
;;; ---------------------------------------------------------------------------

(defclass document-examiner-app ()
  ((section :initform :protocols :accessor examiner-app-section)))

(defmethod app-title ((app document-examiner-app))
  (declare (ignore app))
  "Document Examiner")

(defmethod app-render ((app document-examiner-app) pane)
  (let ((sec (examiner-app-section app)))
    (pane-header pane "Document Examiner" :badge "DOCS" :accent-rgba #xE0AF68FF)
    (pane-pill-row
     pane
     (list (list "[PROTOCOLS]" :protocols 'presentation-object
                 (if (eq sec :protocols) #x7DCFFFFF #x344363FF)
                 (lambda (h e) (declare (ignore h e)) (setf (examiner-app-section app) :protocols)))
           (list "[APPS]" :apps 'presentation-object
                 (if (eq sec :apps) #x7DCFFFFF #x344363FF)
                 (lambda (h e) (declare (ignore h e)) (setf (examiner-app-section app) :apps)))
           (list "[SETTINGS]" :settings 'presentation-object
                 (if (eq sec :settings) #x7DCFFFFF #x344363FF)
                 (lambda (h e) (declare (ignore h e)) (setf (examiner-app-section app) :settings)))
           (list "[COMMANDS]" :commands 'presentation-object
                 (if (eq sec :commands) #x7DCFFFFF #x344363FF)
                 (lambda (h e) (declare (ignore h e)) (setf (examiner-app-section app) :commands)))
           (list "[KEYMAPS]" :keymaps 'presentation-object
                 (if (eq sec :keymaps) #x7DCFFFFF #x344363FF)
                 (lambda (h e) (declare (ignore h e)) (setf (examiner-app-section app) :keymaps)))
           (list "[WORKERS]" :workers 'presentation-object
                 (if (eq sec :workers) #x7DCFFFFF #x344363FF)
                 (lambda (h e) (declare (ignore h e)) (setf (examiner-app-section app) :workers)))))
    (pane-divider pane)
    (case sec
      (:protocols
       (pane-scroll-list
        pane (list-protocols)
        (lambda (p proto)
          (pane-pill p (format nil "PROTOCOL ~A (~D generics)"
                               (protocol-name proto) (length (protocol-operations proto)))
                     proto 'desktop-protocol :border-rgba #x7AA2F7FF))))
      (:apps
       (pane-scroll-list
        pane (list-applications)
        (lambda (p adesc)
          (pane-pill p (format nil "APP ~A (~S) [~S]"
                               (application-name adesc) (application-title adesc)
                               (application-default-activity adesc))
                     adesc 'desktop-application :border-rgba #xBB9AF7FF))))
      (:settings
       (pane-scroll-list
        pane (list-settings)
        (lambda (p sdesc)
          (pane-pill p (format nil "SETTING ~S = ~S (by ~S)"
                               (setting-name sdesc) (setting-value (setting-name sdesc))
                               (setting-modified-by sdesc))
                     sdesc 'desktop-setting :border-rgba #x7DCFFFFF))))
      (:commands
       (pane-scroll-list
        pane (list-commands)
        (lambda (p cdesc)
          (pane-pill p (format nil "~A (~A) - ~A"
                               (command-name cdesc)
                               (or (command-keybinding-hint cdesc) "-")
                               (command-documentation cdesc))
                     cdesc 'desktop-command :border-rgba #xE0AF68FF))))
      (:keymaps
       (pane-scroll-list
        pane (list-keymaps)
        (lambda (p km)
          (pane-pill p (format nil "KEYMAP ~A (~D bindings)"
                               (keymap-name km) (hash-table-count (keymap-bindings km)))
                     km 'presentation-object :border-rgba #x7DCFFFFF))))
      (:workers
       (let ((ws (list-workers)))
         (if (null ws)
             (pane-text-line pane "No active Layer 2 SBCL workers." :color #x7A849EFF)
             (pane-scroll-list
              pane ws
              (lambda (p wk)
                (pane-pill p (format nil "WORKER ~S pid=~D ~DMB ~A jobs=~D"
                                     (worker-name wk) (worker-pid wk)
                                     (worker-memory-mb wk) (worker-status wk)
                                     (worker-job-count wk))
                           wk 'worker-handle
                           :border-rgba (if (eq (worker-status wk) :ready) #x9ECE6AFF #xE0AF68FF))))))))))

(defmethod app-handle-click ((app document-examiner-app) win eng box)
  (declare (ignore app win eng))
  (when (presentation-box-object box)
    (invoke-command 'inspect-anything (presentation-box-object box))))

(defmethod app-handle-key ((app document-examiner-app) win eng kc ks mods st)
  (declare (ignore app win eng kc ks mods st))
  nil)

(define-application document-examiner
    (:title "Document Examiner" :default-activity :dev)
  "Genera-style live hypertext Document Examiner for protocols, apps, settings, commands, and workers."
  (make-instance 'document-examiner-app))

;;; ---------------------------------------------------------------------------
;;; 4. Slim 28px Top Genera Status & Activity Bar
;;; ---------------------------------------------------------------------------

(defvar *top-bar-hit-boxes* nil)

(defun render-top-status-bar (canvas engine &key (display-name "") (probe-p nil)
                                                 on-switch-activity on-cycle-layout on-toggle-probe)
  "Render the optional slim 24px Motif top status strip (used when :chrome-mode = :front-panel+top-strip)."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (hook (engine-layout-hook engine))
         (tripped (guarded-hook-tripped-p hook))
         (all-wins (engine-list-all-active-surfaces engine))
         (cur-act (engine-active-activity engine))
         (boxes '())
         (x 8))
    (flet ((rec (lx ly bw bh obj ptype lbl fn)
             (push (make-presentation-box :x lx :y ly :w bw :h bh
                                          :object obj :ptype ptype :label lbl :action-fn fn)
                   boxes)))
      (canvas-fill-bevel-rect canvas 0 0 w h
                              (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2)
      ;; Brand
      (let* ((brand "GENERIX")
             (bw (+ (measure-text brand :font :ui-bold) 12)))
        (canvas-fill-bevel-rect canvas x 3 bw (- h 6)
                                (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                                :bevel 1)
        (canvas-draw-text canvas brand (+ x 6) 5 (bevel-ramp-fg ar) :font :ui-bold)
        (incf x (+ bw 8)))

      ;; Clickable Activity buttons
      (dolist (act (engine-activities engine))
        (let* ((cnt (count act all-wins :key #'surface-entry-activity))
               (active-p (eq act cur-act))
               (lbl (format nil "~S (~D)" act cnt))
               (bw (+ (measure-text lbl :font :mono-small) 12))
               (r (if active-p ar cr)))
          (canvas-fill-bevel-rect canvas x 3 bw (- h 6)
                                  (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                                  :bevel 1 :sunken-p active-p)
          (canvas-draw-text canvas lbl (+ x 6) 6 (bevel-ramp-fg r) :font :mono-small)
          (let ((target-act act))
            (rec x 3 bw (- h 6) target-act 'desktop-activity lbl
                 (lambda (hh e)
                   (declare (ignore hh e))
                   (if on-switch-activity
                       (funcall on-switch-activity target-act)
                       (invoke-command 'switch-activity target-act)))))
          (incf x (+ bw 5))))

      ;; Clickable Layout Mode button
      (incf x 4)
      (let* ((mlbl (format nil "[~A]" (engine-layout-mode engine)))
             (mw (+ (measure-text mlbl :font :mono-small) 10)))
        (canvas-fill-bevel-rect canvas x 3 mw (- h 6)
                                (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                :bevel 1)
        (canvas-draw-text canvas mlbl (+ x 5) 6 (bevel-ramp-fg cr) :font :mono-small)
        (rec x 3 mw (- h 6) (engine-layout-mode engine) 'presentation-object mlbl
             (lambda (hh e)
               (declare (ignore hh e))
               (if on-cycle-layout
                   (funcall on-cycle-layout)
                   (invoke-command 'switch-layout-mode :cycle))))
        (incf x (+ mw 5)))

      ;; Clickable [PROBE] toggle
      (let* ((plbl (if probe-p "[PROBE:ON]" "[PROBE]"))
             (pw (+ (measure-text plbl :font :mono-small) 10))
             (r (if probe-p ar cr)))
        (canvas-fill-bevel-rect canvas x 3 pw (- h 6)
                                (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                                :bevel 1 :sunken-p probe-p)
        (canvas-draw-text canvas plbl (+ x 5) 6 (bevel-ramp-fg r) :font :mono-small)
        (rec x 3 pw (- h 6) :probe 'presentation-object plbl
             (lambda (hh e)
               (declare (ignore hh e))
               (if on-toggle-probe
                   (funcall on-toggle-probe)
                   (invoke-command 'toggle-probe-mode nil)))))

      ;; Right-aligned recessed Tier 1 telemetry well
      (let* ((stat (format nil "~A | FRAMES:~D  GC:~DB  ARENA:~DB  HOOK:~A"
                           display-name
                           (engine-frame-count engine)
                           (engine-last-gc-bytes engine)
                           (engine-last-arena-bytes engine)
                           (if tripped "FAULT" "OK")))
             (sw (+ (measure-text stat :font :mono-small) 14))
             (sx (max (+ x 8) (- w sw 8))))
        (canvas-fill-bevel-rect canvas sx 3 sw (- h 6)
                                (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                :bevel 1 :sunken-p t)
        (canvas-draw-text canvas stat (+ sx 7) 6
                          (if tripped (theme-err-fg th) (theme-ok-fg th))
                          :font :mono-small)))
    (setf *top-bar-hit-boxes* (nreverse boxes))))
