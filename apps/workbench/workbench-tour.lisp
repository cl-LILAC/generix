(in-package #:generix.workbench-tour)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(preview-theme preview-workspace lesson-card)))

(defstruct (card (:constructor card (id title prompt target revert-scope source &optional setting)))
  id title prompt target revert-scope source setting)

(defun card-targets (card)
  "Targets the lesson supports. Definitions with sandbox-scoped Revert stay isolated."
  (if (eq (card-id card) :arithmetic) '(:sandbox :live) (list (card-target card))))

(defun tour-cards ()
  "Ordered lessons; the target and scope are suitable for the Run/Revert controls."
  (list
   (card :arithmetic "Your first form"
         "Run the sum, then change one operand and run again. Revert restores the snippet."
         :sandbox :snippet "(+ 20 22)")
   (card :functions "Teach Lisp a function"
         "Evaluate the definition and its call. Try another argument. Revert starts a fresh sandbox and keeps your text."
         :sandbox :sandbox "(defun square (n) (* n n))
(mapcar #'square '(1 2 3 4))")
   (card :objects "Inspect a live command"
         "Run the form and inspect its result. Follow the name and function slots, then step back. Revert restores the snippet."
         :live :snippet "(generix.protocol:find-command 'generix.protocol:open-editor)")
   (card :setting "Change the window gap"
         "Run to queue a gap change on the desktop thread. Revert restores the window gap recorded before your first run."
         :live :setting "(generix.workbench-eval:queue-desktop-command
 (lambda ()
   (setf (generix.protocol:setting-value :window-gap) 20)))" :window-gap)
   (card :restarts "Resume a stopped calculation"
         "Run the form. At the stop select USE-VALUE and enter 21. The calculation continues and returns 42. Revert starts a fresh sandbox."
         :sandbox :sandbox "(* 2 (restart-case (error \"Choose a value for the calculation\")
       (use-value (n) :report \"Supply the missing factor\" n)))")
   (card :themes "Try two desktop themes"
         "Run twice to try Genera BeOS and Amiga Workbench. Revert restores your theme and backdrop. The preview is not saved."
         :live :theme "(generix.workbench-tour:preview-theme)")
   (card :keymaps "Follow a live keybinding"
         "Look up Super+E (#x40 and #x65) in the live keymap. Inspect the command or click ? in the header to check your bindings. Revert resets the snippet."
         :live :snippet "(let ((binding (generix.protocol:lookup-key :global-wm #x40 #x65)))
  (generix.protocol:find-command binding))")
   (card :workspace "Route a window to an Activity"
         "Create a tiled Activity and match a demo window against its routing rule. Inspect the returned Activity and rule. Revert removes the unchanged rule and unused Activity."
         :live :workspace "(generix.workbench-tour:preview-workspace :app-id \"tour.notebook\")")))

(defstruct (lesson (:constructor %make-lesson))
  card buffer (evaluator (ev:make-evaluator)) recorded-p recorded-value closed-p)

(defvar *preview-lessons* (make-hash-table :test 'eq :synchronized t))
(defvar *workspace-sequence* 0)

(defun on-lesson-desktop (function)
  "Run a lesson preview on the desktop thread and return its live result to the evaluator."
  (let* ((lesson (and ev::*live-job* (gethash (ev::job-owner ev::*live-job*) *preview-lessons*)))
         (ready (sb-thread:make-semaphore)) value fault)
    (unless lesson (error "Run this preview from its live Tour card."))
    (ev:queue-desktop-command
     (lambda ()
       (unwind-protect
            (handler-case (setf value (funcall function lesson))
              (error (condition) (setf fault condition)))
         (sb-thread:signal-semaphore ready))))
    (sb-thread:wait-on-semaphore ready)
    (if fault (error fault) value)))

(defstruct theme-preview theme theme-by backdrop backdrop-by last)

(defun preview-theme ()
  "Alternate the two Tour themes without writing desktop configuration."
  (on-lesson-desktop
   (lambda (lesson)
     (unless (eq :theme (card-revert-scope (lesson-card lesson))) (error "Select the themes card."))
     (let* ((generix.settings::*suppress-config-autosave* t)
            (current (registry:setting-value :active-theme))
            (next (if (eq current :genera-beos) :amiga-wb3 :genera-beos)))
       (unless (lesson-recorded-p lesson)
         (setf (lesson-recorded-value lesson) (make-theme-preview
                 :theme current :theme-by (registry:setting-modified-by (registry:find-setting :active-theme))
                 :backdrop (registry:setting-value :backdrop-pattern)
                 :backdrop-by (registry:setting-modified-by (registry:find-setting :backdrop-pattern)))
               (lesson-recorded-p lesson) t))
       (setf (theme-preview-last (lesson-recorded-value lesson)) next
             (registry:setting-value :active-theme :by :tour) next)
       (generix.theme:active-theme)))))

(defstruct workspace-preview session name activity rule)

(defun preview-workspace (&key (app-id "tour.notebook"))
  "Return the live Activity and a matching rule for the supplied example app-id."
  (check-type app-id string)
  (unless (plusp (length app-id)) (error "Supply an app-id for the rule."))
  (on-lesson-desktop
   (lambda (lesson)
     (declare (special generix.session:*active-session*))
     (unless (eq :workspace (card-revert-scope (lesson-card lesson))) (error "Select the Activity card."))
     (let* ((session generix.session:*active-session*)
            (engine (generix.session:session-engine session))
            (demo (or (lesson-recorded-value lesson)
                      (let ((name (loop for key = (intern (format nil "TOUR-STUDIO-~D" (incf *workspace-sequence*))
                                                         :keyword)
                                        unless (or (generix.tier1:engine-find-activity engine key)
                                                   (assoc key (generix.session::list-window-rules)))
                                          return key)))
                        (setf (lesson-recorded-value lesson)
                              (make-workspace-preview :session session :name name :activity
                                (generix.session::create-activity name :session session :layout :bsp)))))))
       (unless (workspace-preview-rule demo)
         (let ((name (workspace-preview-name demo)))
           (generix.session::register-window-rule name :app-id app-id :activity name)
           (setf (workspace-preview-rule demo) (assoc name (generix.session::list-window-rules)))))
       (list (workspace-preview-activity demo) (generix.session::match-window-rules app-id ""))))))

(defun restore-preview (lesson)
  (let ((record (lesson-recorded-value lesson)))
    (when record
      (case (card-revert-scope (lesson-card lesson))
        (:theme
         (when (and (eq (theme-preview-last record) (registry:setting-value :active-theme))
                    (eq :tour (registry:setting-modified-by (registry:find-setting :active-theme))))
           (let ((generix.settings::*suppress-config-autosave* t))
             (setf (registry:setting-value :active-theme :by (theme-preview-theme-by record))
                   (theme-preview-theme record)
                   (registry:setting-value :backdrop-pattern :by (theme-preview-backdrop-by record))
                   (theme-preview-backdrop record)))))
        (:workspace
         (let* ((session (workspace-preview-session record))
                (engine (generix.session:session-engine session))
                (name (workspace-preview-name record)))
           (when (and (workspace-preview-rule record)
                      (equal (workspace-preview-rule record) (assoc name (generix.session::list-window-rules))))
             (generix.session::remove-window-rule name))
           ;; Leave an Activity that the user renamed, selected or populated.
           (when (and (eq (workspace-preview-activity record) (generix.tier1:engine-find-activity engine name))
                      (not (eq name (generix.tier1:engine-active-activity engine)))
                      (eq :bsp (generix.tier1:activity-layout (workspace-preview-activity record)))
                      (not (find name (generix.session::list-window-rules)
                                 :key (lambda (rule) (getf (cdr rule) :activity))))
                      (not (find name (generix.tier1:engine-list-all-active-surfaces engine)
                                 :key #'generix.tier1:surface-entry-activity)))
             (generix.session::delete-activity name :session session)))))
      (setf (lesson-recorded-value lesson) nil (lesson-recorded-p lesson) nil))))

(defun open-lesson (card)
  "Start a lesson with a fresh editable copy of its card source."
  (%make-lesson :card card :buffer (editor:make-editor-buffer
                                    :name (card-title card) :text (card-source card))))

(defun target-refusal (lesson target)
  (let ((card (lesson-card lesson)))
    (unless (member target (card-targets card))
      (format nil "Use RUN ~A for this lesson" (card-target card)))))

(defun submit-lesson-source (lesson source target package)
  "Use this lesson's sandbox and record its declared setting before a live run."
  (when (lesson-closed-p lesson) (error "Lesson closed"))
  ;; Editor form submissions also use this path. Reject before recording state.
  (let ((refusal (target-refusal lesson target)))
    (when refusal (error "~A" refusal)))
  (when (and (eq target :live) (member (card-revert-scope (lesson-card lesson)) '(:theme :workspace)))
    (setf (gethash (lesson-evaluator lesson) *preview-lessons*) lesson))
  (let ((setting (card-setting (lesson-card lesson))))
    (when (and (eq target :live) setting (not (lesson-recorded-p lesson)))
      (setf (lesson-recorded-value lesson) (registry:setting-value setting)
            (lesson-recorded-p lesson) t)))
  (ev:submit-evaluation (lesson-evaluator lesson) source :target target :package package
                        :revision (editor:buffer-revision (lesson-buffer lesson))))

(defun run-lesson (lesson &key (target (card-target (lesson-card lesson))))
  "Evaluate the current lesson buffer on one of the card's supported targets."
  (let ((buffer (lesson-buffer lesson)))
    (submit-lesson-source lesson (editor:buffer-text buffer) target (editor:buffer-package-name buffer))))

(defun revert-lesson (lesson)
  "Restore the card's declared scope and return the scope keyword."
  (when (lesson-closed-p lesson) (error "Lesson closed"))
  (let ((card (lesson-card lesson)))
    (ecase (card-revert-scope card)
      (:snippet (editor:buffer-replace-text (lesson-buffer lesson) (card-source card)))
      (:sandbox (ev:reset-sandbox (lesson-evaluator lesson)))
      ((:theme :workspace)
       (remhash (lesson-evaluator lesson) *preview-lessons*)
       (ev:close-evaluator (lesson-evaluator lesson))
       (setf (lesson-evaluator lesson) (ev:make-evaluator))
       (restore-preview lesson))
      (:setting
       ;; Revoke pending desktop commands before restoring the captured value.
       (ev:close-evaluator (lesson-evaluator lesson))
       (setf (lesson-evaluator lesson) (ev:make-evaluator))
       (when (lesson-recorded-p lesson)
         (setf (registry:setting-value (card-setting card)) (lesson-recorded-value lesson)
               (lesson-recorded-p lesson) nil))))
    (card-revert-scope card)))

(defun close-lesson (lesson)
  "Close the lesson evaluator and release any live preview it owns."
  (setf (lesson-closed-p lesson) t)
  (remhash (lesson-evaluator lesson) *preview-lessons*)
  (ev:close-evaluator (lesson-evaluator lesson))
  (when (member (card-revert-scope (lesson-card lesson)) '(:workspace :theme)) (restore-preview lesson)))

;;; Row values retain live identity. The UI can select NIL and distinguish a
;;; missing slot; it never needs to read a value back out of its printed label.
(defstruct row label value preview (bound-p t))

(defun object-preview (object)
  "Bounded structural preview. Never dispatch PRINT-OBJECT on a user's object."
  (labels ((clip (s) (if (> (length s) 48) (concatenate 'string (subseq s 0 45) "...") s))
           (preview (x depth parents)
             (typecase x
               (null "NIL")
               (symbol (clip (symbol-name x)))
               (string (write-to-string (clip x)))
               (character (write-to-string x))
               (integer (if (> (integer-length x) 128) "<large integer>" (write-to-string x)))
               (float (write-to-string x))
               (cons (cond ((member x parents :test #'eq) "<cycle>")
                           ((zerop depth) "(...)")
                           (t
                            (with-output-to-string (out)
                              (write-char #\( out)
                              (loop with tail = x and seen = parents
                                    for i below 4 do
                                      (when (member tail seen :test #'eq)
                                        (write-string " . <cycle>" out) (return))
                                      (push tail seen)
                                      (when (> i 0) (write-char #\Space out))
                                      (write-string (preview (car tail) (1- depth) seen) out)
                                      (setf tail (cdr tail))
                                      (cond ((null tail) (return))
                                            ((atom tail)
                                             (write-string " . " out)
                                             (write-string (preview tail (1- depth) seen) out)
                                             (return)))
                                    finally (write-string " ..." out))
                              (write-char #\) out)))))
               (vector (format nil "<vector, ~D elements>" (length x)))
               (hash-table (format nil "<hash table, ~D entries>" (hash-table-count x)))
               (otherwise (let ((name (class-name (class-of x))))
                            (if (symbolp name) (clip (symbol-name name)) "<object>"))))))
    (let ((s (preview object 2 nil)))
      (if (> (length s) 128) (concatenate 'string (subseq s 0 125) "...") s))))

(defun value-row (label value)
  (make-row :label label :value value :preview (object-preview value)))

(defun explorer-rows (&optional group)
  "Root rows identify registries. Expand a group to refresh its descriptors."
  (if (null group)
      (loop for key in '(:protocols :commands :settings :keymaps)
            collect (value-row (string-capitalize (symbol-name key)) key))
      (multiple-value-bind (objects name)
          (ecase group
            (:protocols (values (registry:list-protocols) #'registry:protocol-name))
            (:commands (values (registry:list-commands) #'registry:command-name))
            (:settings (values (registry:list-settings) #'registry:setting-name))
            (:keymaps (values (registry:list-keymaps) #'registry:keymap-name)))
        (sort (loop for desc in objects collect (value-row (symbol-name (funcall name desc)) desc))
              #'string< :key #'row-label))))

(defun inspector-rows (object &key (limit 32))
  "Build only the current expansion. Cons cells expose CAR/CDR so cycles and
improper lists are navigable. Limit work even for a large container."
  (check-type limit (integer 0 256))
  (typecase object
    (cons (subseq (list (value-row "CAR" (car object)) (value-row "CDR" (cdr object)))
                  0 (min 2 limit)))
    (hash-table
     (loop for key being the hash-keys of object using (hash-value value) repeat limit
           collect (value-row (object-preview key) value)))
    (array
     (loop for i below (min limit (if (vectorp object) (length object) (array-total-size object)))
           collect (value-row (princ-to-string i) (row-major-aref object i))))
    ((or standard-object structure-object)
     (loop for slot in (sb-mop:class-slots (class-of object)) repeat limit
           for name = (sb-mop:slot-definition-name slot)
           collect (cond
                     ;; Rows carry their own drill-down target. Do not capture
                     ;; either value behind a redacted preview.
                     ((and (typep object 'generix.ui:ui-secret-input)
                           (eq name 'generix.ui::storage))
                      (make-row :label (symbol-name name) :bound-p nil :preview "[redacted]"))
                     ((and (typep object 'registry:setting-descriptor)
                           (member name '(registry::value registry::default-value))
                           (registry:sensitive-setting-p object))
                      (make-row :label (symbol-name name) :bound-p nil
                                :preview (registry:setting-display-value
                                          object :default-p (eq name 'registry::default-value))))
                     ((slot-boundp object name)
                      (value-row (symbol-name name) (slot-value object name)))
                     (t (make-row :label (symbol-name name) :bound-p nil :preview "<unbound>")))))
    (otherwise (when (plusp limit) (list (value-row "Value" object))))))

(defstruct (inspector (:constructor %make-inspector)) path)

(defun make-inspector (object)
  "Start a breadcrumb history rooted at OBJECT, including NIL."
  (%make-inspector :path (list (value-row (object-preview object) object))))

(defun inspector-object (inspector)
  "Return the live object at the current Inspector breadcrumb."
  (row-value (first (inspector-path inspector))))

(defun inspector-breadcrumbs (inspector)
  "Return breadcrumb labels from the root to the current object."
  (reverse (mapcar #'row-label (inspector-path inspector))))

(defun inspect-row (inspector row)
  "Descend into a bound row and retain up to 24 levels of navigation history."
  (when (row-bound-p row)
    (push row (inspector-path inspector))
    (let ((tail (nthcdr 23 (inspector-path inspector))))
      (when tail (setf (cdr tail) nil)))
    t))

(defun inspector-back (inspector)
  "Move to the parent breadcrumb, returning true if there was a parent."
  (when (rest (inspector-path inspector))
    (pop (inspector-path inspector))
    t))

;;; Documentation rows use the Examiner's presentation objects and labels.
;;; Snapshots below are only rebuilt on interaction or a registry change.
(defun table-change-test (table)
  (let ((entries (loop for k being the hash-keys of table using (hash-value v) collect (cons k v)))
        (count (hash-table-count table)))
    (lambda ()
      (or (/= count (hash-table-count table))
          (loop for (k . v) in entries thereis (not (eq v (gethash k table))))))))

(defun docs-change-test (section)
  (let ((tests nil))
    (case section
      (:workers
       (let ((workers generix.worker::*workers*))
         (push (lambda () (not (eq workers generix.worker::*workers*))) tests)
         (dolist (w workers)
           (let ((worker w) (status (generix.worker:worker-status w)) (jobs (generix.worker:worker-job-count w)))
             (push (lambda () (or (not (eq status (generix.worker:worker-status worker)))
                                  (/= jobs (generix.worker:worker-job-count worker)))) tests)))))
      (otherwise
       (push (table-change-test
              (ecase section
                (:protocols registry::*protocols*) (:apps registry::*applications*)
                (:settings registry::*settings*) (:commands registry::*commands*) (:keymaps registry::*keymaps*)))
             tests)
       (case section
         (:settings
          (dolist (s (registry:list-settings))
            (let ((value (registry:setting-display-value s))
                  (descriptor s) (by (registry:setting-modified-by s)))
              (push (lambda () (or (not (eql value (registry:setting-display-value descriptor)))
                                   (not (eq by (registry:setting-modified-by descriptor))))) tests))))
         (:keymaps
          (push (table-change-test registry::*commands*) tests)
          (dolist (map (registry:list-keymaps))
            (push (table-change-test (registry:keymap-bindings map)) tests))))))
    (lambda () (loop for changed in tests thereis (funcall changed)))))

(defun doc-definition (object)
  "Return the registered source, defining operator and unqualified definition name."
  (typecase object
    (registry:protocol-descriptor
     (values (registry:protocol-source-location object) "define-protocol" (registry:protocol-name object)))
    (registry:application-descriptor
     (values (registry:application-source-location object) "define-application" (registry:application-name object)))
    (registry:command-descriptor
     (values (registry:command-source-location object) "define-command" (registry:command-name object)))
    (registry:setting-descriptor
     (values (registry:setting-source-location object) "define-setting" (registry:setting-name object)))
    (registry:keymap-descriptor
     (values (registry::keymap-source-location object) "define-keymap" (registry:keymap-name object)))
    (generix.worker:sbcl-worker
     (values (editor::%find-symbol-source-location 'generix.worker:sbcl-worker) "defclass" 'generix.worker:sbcl-worker))
    (symbol (values (editor::%find-symbol-source-location object) nil object))))

(defun doc-definition-line (buffer operator name)
  ;; Registry definitions can be nested in initialization forms or wrap their
  ;; name onto the next line. Match whole tokens (e.g. OPEN vs OPEN-EDITOR).
  (if (null operator)
      (editor:buffer-definition-line buffer (symbol-name name))
      (let ((lines (editor:buffer-lines buffer)))
        (labels ((head (s)
                   (let* ((clean (string-left-trim '(#\Space #\Tab) s))
                          (end (position-if (lambda (c) (find c '(#\Space #\Tab #\( #\) #\;))) clean)))
                     (values (subseq clean 0 end) (and end (subseq clean end))))))
          (loop for line across lines for i from 0 for start = (string-left-trim '(#\Space #\Tab) line)
                when (and (plusp (length start)) (char= #\( (char start 0))) do
                  (multiple-value-bind (op rest) (head (subseq start 1))
                    (when (string-equal op operator)
                      (let ((token (loop for j from i below (length lines)
                                         for text = (if (= j i) (or rest "") (aref lines j))
                                         for word = (head text)
                                         when (plusp (length word)) return word)))
                        (when (and token (string-equal (symbol-name name) token
                                                      :start2 (1+ (or (position #\: token :from-end t) -1))))
                          (return (1+ i)))))))))))

(defun keymap-rows (map)
  (let ((bindings
          (loop for chord being the hash-keys of (registry:keymap-bindings map) using (hash-value binding)
                for (command . arg) = binding
                for object = (or (registry:find-command command)
                                 (and (eq command :prefix) (registry:find-keymap arg)) command)
                collect (list object (registry:format-key-chord (car chord) (cdr chord))
                              (format nil "~A~@[ ~A~]" command arg)))))
    (cons (list map (string (registry:keymap-name map)) (registry:keymap-documentation map))
          (sort bindings #'string-lessp :key #'second))))

(defun docs-rows (section)
  (if (eq section :keymaps)
      (let* ((maps (sort (registry:list-keymaps) #'string-lessp :key #'registry:keymap-name))
             (global (registry:find-keymap :global-wm)))
        (loop for map in (if global (cons global (remove global maps)) maps) append (keymap-rows map)))
      (sort (loop for entry in (generix.apps::examiner-items section)
                  when (consp entry) collect (list (second entry) (first entry)))
            #'string-lessp :key #'second)))

;; Public readers generated by DEFCLASS or DEFSTRUCT.
(setf (documentation 'card-id 'function)
      "Return the stable keyword identifying this Tour card."
      (documentation 'card-title 'function)
      "Return the title shown in the lesson chooser."
      (documentation 'card-prompt 'function)
      "Return the instructions displayed above the lesson buffer."
      (documentation 'card-source 'function)
      "Return the starting source copied into a newly opened lesson."
      (documentation 'card-target 'function)
      "Return the default evaluation target of this card."
      (documentation 'card-revert-scope 'function)
      "Return the scope the card promises to restore on Revert."
      (documentation 'lesson-card 'function)
      "Return the card whose exercise is open in this lesson."
      (documentation 'lesson-buffer 'function)
      "Return the editable document containing this lesson's current source."
      (documentation 'lesson-evaluator 'function)
      "Return the evaluator that owns the lesson's jobs and sandbox."
      (documentation 'row-label 'function)
      "Return the display name of this Explorer or Inspector row."
      (documentation 'row-value 'function)
      "Return the live object behind the row. Consult ROW-BOUND-P for unbound slots."
      (documentation 'row-bound-p 'function)
      "Return true when this row holds a value, including NIL."
      (documentation 'row-preview 'function)
      "Return the bounded textual preview prepared for this row.")
