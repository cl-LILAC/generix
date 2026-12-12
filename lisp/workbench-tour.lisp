(defpackage #:generix.workbench-tour
  (:use #:cl)
  (:local-nicknames (#:editor #:generix.editor) (#:ev #:generix.workbench-eval)
                    (#:registry #:generix.protocol))
  (:export #:tour-cards #:card-id #:card-title #:card-prompt #:card-source #:card-target
           #:card-targets #:card-revert-scope #:open-lesson #:lesson-buffer #:lesson-evaluator
           #:run-lesson #:revert-lesson #:close-lesson
           #:explorer-rows #:inspector-rows #:object-preview #:row-label #:row-value
           #:row-bound-p #:row-preview #:make-inspector #:inspector-object
           #:inspect-row #:inspector-back #:inspector-breadcrumbs))

(in-package #:generix.workbench-tour)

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
       (use-value (n) :report \"Supply the missing factor\" n)))")))

(defstruct (lesson (:constructor %make-lesson))
  card buffer (evaluator (ev:make-evaluator)) recorded-p recorded-value closed-p)

(defun open-lesson (card)
  (%make-lesson :card card :buffer (editor:make-editor-buffer
                                    :name (card-title card) :text (card-source card))))

(defun run-lesson (lesson &key (target (card-target (lesson-card lesson))))
  "Call from the view. Each lesson owns its document and evaluator."
  (when (lesson-closed-p lesson) (error "Lesson closed"))
  (let* ((card (lesson-card lesson)) (setting (card-setting card))
         (buffer (lesson-buffer lesson)))
    (unless (member target (card-targets card)) (error "Unsupported lesson target ~S" target))
    (when (and setting (not (lesson-recorded-p lesson)))
      (setf (lesson-recorded-value lesson) (registry:setting-value setting)
            (lesson-recorded-p lesson) t))
    (ev:submit-evaluation (lesson-evaluator lesson) (editor:buffer-text buffer)
                          :target target :revision (editor:buffer-revision buffer))))

(defun revert-lesson (lesson)
  (when (lesson-closed-p lesson) (error "Lesson closed"))
  (let ((card (lesson-card lesson)))
    (ecase (card-revert-scope card)
      (:snippet (editor:buffer-replace-text (lesson-buffer lesson) (card-source card)))
      (:sandbox (ev:reset-sandbox (lesson-evaluator lesson)))
      (:setting
       ;; Revoke pending desktop commands before restoring the captured value.
       (ev:close-evaluator (lesson-evaluator lesson))
       (setf (lesson-evaluator lesson) (ev:make-evaluator))
       (when (lesson-recorded-p lesson)
         (setf (registry:setting-value (card-setting card)) (lesson-recorded-value lesson)
               (lesson-recorded-p lesson) nil))))
    (card-revert-scope card)))

(defun close-lesson (lesson)
  (setf (lesson-closed-p lesson) t)
  (ev:close-evaluator (lesson-evaluator lesson)))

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
           collect (if (slot-boundp object name)
                       (value-row (symbol-name name) (slot-value object name))
                       (make-row :label (symbol-name name) :bound-p nil :preview "<unbound>"))))
    (otherwise (when (plusp limit) (list (value-row "Value" object))))))

(defstruct (inspector (:constructor %make-inspector)) path)

(defun make-inspector (object)
  (%make-inspector :path (list (value-row (object-preview object) object))))

(defun inspector-object (inspector)
  (row-value (first (inspector-path inspector))))

(defun inspector-breadcrumbs (inspector)
  (reverse (mapcar #'row-label (inspector-path inspector))))

(defun inspect-row (inspector row)
  (when (row-bound-p row)
    (push row (inspector-path inspector))
    (let ((tail (nthcdr 23 (inspector-path inspector))))
      (when tail (setf (cdr tail) nil)))
    t))

(defun inspector-back (inspector)
  (when (rest (inspector-path inspector))
    (pop (inspector-path inspector))
    t))
