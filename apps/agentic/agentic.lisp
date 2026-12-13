;;;; Desktop-wide agentic integration primitives.
;;;;
;;;; Any desktop object can be turned into a bounded context packet
;;;; (SERIALIZE-FOR-AGENT), handed to a registered agent session
;;;; (PRESENT-TO-AGENT), and every agent that needs the user lands in one
;;;; attention queue shown by the Front Panel badge and the Agent Desk.
;;;;
;;;; Loads on top of generix/core. Shared state changes on the compositor
;;;; thread only: another thread's change is queued and applied by AGENTIC-POLL.

(defpackage #:generix.agentic
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:fp #:generix.front-panel) (#:t1 #:generix.tier1)
                    (#:win #:generix.windows) (#:session #:generix.session)
                    (#:side2 #:generix.side2))
  (:export
   ;; Context packets
   #:serialize-for-agent #:agent-context-packet #:packet-kind #:packet-title #:packet-fields
   #:packet-body #:packet-language #:packet-detail-level #:packet-truncated-p #:packet-object
   #:packet-markdown #:packet-sexp #:packet-sexp-string #:render-packet #:make-context-packet
   #:context-fields #:*detail-budgets* #:detail-budget #:estimate-tokens
   #:agent-backtrace #:capture-backtrace #:process-ref #:make-process-ref #:process-ref-pid
   #:install-optional-serializers
   ;; Targets
   #:agent-target #:agent-target-id #:agent-target-name #:agent-target-harness
   #:agent-target-state #:agent-target-transport-fn #:agent-target-workspace-path
   #:agent-target-format #:agent-target-detail #:agent-target-window #:agent-target-jump-fn
   #:agent-target-source #:agent-harness #:agent-state
   #:register-agent-target #:unregister-agent-target #:list-agent-targets #:find-agent-target
   #:default-agent-target #:jump-to-agent
   ;; Dispatch
   #:present-to-agent #:agent-dispatch-record #:dispatch-id #:dispatch-target #:dispatch-object
   #:dispatch-packet #:dispatch-prompt #:dispatch-message #:dispatch-status #:dispatch-detail
   #:dispatch-response #:dispatch-created-ms #:list-dispatch-history #:complete-dispatch
   #:*dispatch-history-limit* #:stage-for-agent #:unstage-agent-object #:staged-agent-object
   ;; Transports
   #:make-inbox-transport #:make-command-transport #:make-harness-transport
   #:make-side2-transport #:*harness-commands*
   ;; Attention queue
   #:agent-attention-item #:attention-item-id #:attention-item-agent-id
   #:attention-item-agent-name #:attention-item-harness #:attention-item-kind
   #:attention-item-title #:attention-item-summary #:attention-item-payload-object
   #:attention-item-actions #:attention-item-created-ms #:attention-item-status
   #:attention-item-resolution #:enqueue-attention-item #:list-pending-attention
   #:find-attention-item #:resolve-attention-item #:pending-attention-count
   #:approve-attention-item #:deny-attention-item
   ;; Desktop integration
   #:agentic-desk #:agentic-desk-app #:open-agentic-desk #:show-agentic-desk
   #:register-agentic-front-panel-widget #:agentic-poll #:post-to-desktop
   #:sync-side2-agents #:*side2-bridge-p* #:reset-agentic-state))
(in-package #:generix.agentic)

;;; ---------------------------------------------------------------------------
;;; 1. Text helpers
;;; ---------------------------------------------------------------------------

(defun now-ms ()
  "Unix time in milliseconds."
  (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
    (+ (* 1000 seconds) (floor microseconds 1000))))

(defun clock-label (ms)
  (multiple-value-bind (second minute hour) (decode-universal-time (+ (floor ms 1000) 2208988800))
    (format nil "~2,'0D:~2,'0D:~2,'0D" hour minute second)))

(defun iso-time (unix-seconds)
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time (+ unix-seconds 2208988800) 0)
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0DZ" year month day hour minute second)))

(defun clip (text limit)
  (if (<= (length text) limit) text
      (concatenate 'string (subseq text 0 (max 0 (1- limit))) "…")))

(defun one-line (text limit)
  "TEXT on one line, runs of whitespace collapsed, at most LIMIT characters."
  (let ((text (if (stringp text) text (princ-to-string text))) (count 0) (gap nil))
    (clip (with-output-to-string (out)
            (loop for ch across text while (<= count limit) do
              (cond ((or (char= ch #\Space) (< (char-code ch) 32) (char= ch #\Rubout))
                     (setf gap (plusp count)))
                    (t (when gap (write-char #\Space out) (incf count) (setf gap nil))
                       (write-char ch out) (incf count)))))
          limit)))

(defun split-string (text separator)
  (loop for start = 0 then (1+ end)
        for end = (position separator text :start start)
        collect (subseq text start end)
        while end))

(defun replace-all (text old new)
  (let ((hit (search old text)))
    (if (null hit) text
        (with-output-to-string (out)
          (loop with start = 0
                while hit do (write-string text out :start start :end hit)
                             (write-string new out)
                             (setf start (+ hit (length old)) hit (search old text :start2 start))
                finally (write-string text out :start start))))))

(defun safe-print (object &optional (limit 240))
  "A bounded, single-line readable rendering that never signals."
  (handler-case
      (let ((*print-circle* t) (*print-length* 12) (*print-level* 4) (*print-pretty* nil)
            (*print-readably* nil) (*print-escape* t))
        (one-line (prin1-to-string (if (and (stringp object) (> (length object) limit))
                                       (subseq object 0 limit) object))
                  limit))
    (error () (format nil "#<unprintable ~A>" (type-of object)))))

(defun safe-princ (object &optional (limit 400))
  (handler-case (let ((*print-circle* t) (*print-length* 12) (*print-level* 4))
                  (one-line (princ-to-string object) limit))
    (error () (format nil "#<unprintable ~A>" (type-of object)))))

(defparameter *sensitive-name-fragments*
  '("password" "passwd" "secret" "token" "apikey" "api-key" "api_key" "credential"
    "private-key" "private_key" "cookie" "authorization")
  "A slot, key or file whose name contains one of these never has its value sent.")

(defun sensitive-name-p (name)
  (let ((text (string-downcase (if (stringp name) name (princ-to-string name)))))
    (some (lambda (fragment) (search fragment text)) *sensitive-name-fragments*)))

(defun guarded-value (name value limit)
  (if (sensitive-name-p name) "[redacted]" (safe-print value limit)))

;;; ---------------------------------------------------------------------------
;;; 2. Context packets
;;; ---------------------------------------------------------------------------

(defparameter *detail-budgets* '(:brief 600 :standard 2400 :full 9600)
  "Largest rendered packet in characters per detail level, about four per token.")
(deftype detail-level () '(member :brief :standard :full))
(defvar *detail-level* :standard)

(defun detail-budget (&optional (level *detail-level*))
  (or (getf *detail-budgets* level) (error "Unknown detail level ~S" level)))
(defun by-detail (brief standard full)
  (ecase *detail-level* (:brief brief) (:standard standard) (:full full)))
(defun estimate-tokens (text) (ceiling (length text) 4))

(defclass agent-context-packet ()
  ((kind :initarg :kind :reader packet-kind)
   (title :initarg :title :accessor packet-title)
   (fields :initarg :fields :initform nil :accessor packet-fields)
   (body :initarg :body :initform nil :accessor packet-body)
   (language :initarg :language :initform "" :reader packet-language)
   (detail :initform nil :accessor packet-detail-level)
   (truncated :initarg :truncated-p :initform nil :accessor packet-truncated-p)
   (object :accessor packet-object)
   (markdown :initform "" :accessor packet-markdown))
  (:documentation "What an agent is told about one desktop object: a title,
label/value fields and an optional text body, already cut to its budget."))

(defun make-context-packet (kind title &key fields body (language "") truncated-p)
  "For SERIALIZE-FOR-AGENT methods. FIELDS is an alist of label and value strings."
  (make-instance 'agent-context-packet :kind kind :title title :fields fields :body body
                                       :language language :truncated-p truncated-p))

(defun context-fields (&rest pairs)
  "An alist of the label/value PAIRS whose value is not NIL. Strings pass
through; any other value is printed readably and bounded."
  (loop for (label value) on pairs by #'cddr
        when value collect (cons label (if (stringp value) value (safe-print value)))))

(defun render-markdown (packet)
  (with-output-to-string (out)
    (format out "### ~A: ~A~%" (string-capitalize (packet-kind packet)) (packet-title packet))
    (loop for (label . value) in (packet-fields packet)
          do (format out "- **~A**: ~A~%" label value))
    (when (packet-body packet)
      (format out "```~A~%~A~%```~%" (packet-language packet) (packet-body packet)))
    (when (packet-truncated-p packet)
      (format out "_Truncated to the ~(~S~) context budget._~%" (packet-detail-level packet)))))

(defun finalize-packet (packet object level)
  "Cut PACKET to LEVEL's budget. Whole fields are dropped from the end, then
the body is cut at a line break where one is close."
  (let* ((budget (detail-budget level))
         (title (one-line (packet-title packet) 100))
         (value-cap (max 80 (floor budget 5)))
         (used (+ 8 (length (symbol-name (packet-kind packet))) (length title) 48))
         (truncated (packet-truncated-p packet))
         (kept nil))
    (dolist (field (packet-fields packet))
      (let* ((raw (if (stringp (cdr field)) (cdr field) (safe-print (cdr field) value-cap)))
             (label (one-line (car field) 40)) (value (one-line raw value-cap))
             (cost (+ 9 (length label) (length value))))
        (when (> (length raw) (+ 8 (length value))) (setf truncated t))
        (when (> (+ used cost) budget) (setf truncated t) (return))
        (push (cons label value) kept)
        (incf used cost)))
    (let ((body (packet-body packet))
          (room (- budget used 9 (length (packet-language packet)))))
      (when body
        (when (> (length body) budget) (setf body (subseq body 0 budget) truncated t))
        (setf body (string-left-trim '(#\Newline #\Return)
                                     (string-right-trim '(#\Newline #\Return #\Space #\Tab)
                                                        (replace-all body "```" "'''"))))
        (cond ((zerop (length body)) (setf body nil))
              ((< room 24) (setf body nil truncated t))
              ((> (length body) room)
               (let ((line (position #\Newline body :end room :from-end t)))
                 (setf body (if (and line (> line (floor (* 6 room) 10)))
                                (subseq body 0 line)
                                (clip body room))
                       truncated t)))))
      (setf (packet-title packet) title (packet-fields packet) (nreverse kept)
            (packet-body packet) body (packet-truncated-p packet) truncated
            (packet-detail-level packet) level (packet-object packet) object))
    (setf (packet-markdown packet) (clip (render-markdown packet) budget))
    packet))

(defun packet-sexp (packet)
  "The packet as a readable property list of keywords and strings."
  (list :agent-context :kind (packet-kind packet) :title (packet-title packet)
        :detail (packet-detail-level packet) :truncated (and (packet-truncated-p packet) t)
        :fields (copy-alist (packet-fields packet)) :body (packet-body packet)))

(defun packet-sexp-string (packet)
  (with-standard-io-syntax
    (let ((*print-readably* nil)) (prin1-to-string (packet-sexp packet)))))

(defun render-packet (packet &optional (format :markdown))
  (ecase format (:markdown (packet-markdown packet)) (:sexp (packet-sexp-string packet))))

(defgeneric serialize-for-agent (object &key detail-level)
  (:documentation "Return an AGENT-CONTEXT-PACKET describing OBJECT for an AI
agent. DETAIL-LEVEL is :BRIEF, :STANDARD (the default) or :FULL and selects the
size budget in *DETAIL-BUDGETS*. A method builds its packet with
MAKE-CONTEXT-PACKET and reads the level from BY-DETAIL; the packet is cut to
the budget for it. A method that signals yields an :ERROR packet instead."))

(defmethod serialize-for-agent :around (object &key detail-level)
  (if (typep object 'agent-context-packet)
      object
      (let ((level (or detail-level :standard)))
        (check-type level detail-level)
        (let* ((*detail-level* level)
               (result (handler-case (call-next-method object :detail-level level)
                         (error (condition)
                           (make-context-packet
                            :error (format nil "Could not describe a ~A" (safe-print (type-of object) 80))
                            :fields (context-fields "Problem" (safe-princ condition)))))))
          (finalize-packet (typecase result
                             (agent-context-packet result)
                             (string (make-context-packet :text "Text" :body result))
                             (t (make-context-packet :value (safe-print result 100))))
                           object level)))))

;;; ---------------------------------------------------------------------------
;;; 3. Serializers: Lisp values
;;; ---------------------------------------------------------------------------

(defun type-label (object) (safe-print (type-of object) 80))

(defun pretty (object)
  (handler-case
      (let ((*print-circle* t) (*print-pretty* t) (*print-readably* nil) (*print-right-margin* 100)
            (*print-length* (by-detail 8 24 96)) (*print-level* (by-detail 3 5 8))
            (*print-lines* (by-detail 6 40 160)))
        (prin1-to-string object))
    (error () (format nil "#<unprintable ~A>" (type-of object)))))

(defun object-label (object)
  "The presentation label of OBJECT, or a short printed form."
  (or (ignore-errors (nth-value 1 (present-object object))) (safe-print object 80)))

(defun slot-fields (object limit)
  "Values: an alist of slot names and bounded values, and whether slots were left out."
  (let ((slots (ignore-errors (sb-mop:class-slots (class-of object)))) (cap (by-detail 80 200 400)))
    (values (loop for slot in slots repeat limit
                  for name = (sb-mop:slot-definition-name slot)
                  collect (cons (string-downcase (symbol-name name))
                                (handler-case
                                    (if (slot-boundp object name)
                                        (guarded-value name (slot-value object name) cap)
                                        "<unbound>")
                                  (error () "<unreadable>"))))
            (> (length slots) limit))))

(defun object-packet (object)
  (multiple-value-bind (ptype label) (ignore-errors (present-object object))
    (multiple-value-bind (slots more) (slot-fields object (by-detail 6 20 60))
      (make-context-packet
       :object (or label (safe-print object 100))
       :fields (append (context-fields "Class" (class-name (class-of object))
                                       "Presentation type" ptype)
                       slots)
       :truncated-p more))))

(defmethod serialize-for-agent ((object t) &key detail-level)
  (declare (ignore detail-level))
  (make-context-packet :value (type-label object) :body (pretty object) :language "lisp"))

(defmethod serialize-for-agent ((object standard-object) &key detail-level)
  (declare (ignore detail-level))
  (object-packet object))

(defmethod serialize-for-agent ((object structure-object) &key detail-level)
  (declare (ignore detail-level))
  (object-packet object))

(defmethod serialize-for-agent ((object null) &key detail-level)
  (declare (ignore detail-level))
  (make-context-packet :value "NIL" :fields (context-fields "Meaning" "the empty list, also false")))

(defmethod serialize-for-agent ((object string) &key detail-level)
  (declare (ignore detail-level))
  (make-context-packet :text (format nil "String, ~D character~:P" (length object))
                       :fields (context-fields "Lines" (1+ (count #\Newline object)))
                       :body object :language "text"))

(defun plist-p (list length)
  (and length (plusp length) (evenp length)
       (loop for key in list by #'cddr always (keywordp key))))

(defun frame-lines (frames)
  (format nil "~{~A~^~%~}"
          (loop for frame in frames for index from 0
                collect (format nil "~2D: ~A~@[  (~A)~]" index
                                (if (consp frame) (or (getf frame :name) "?") frame)
                                (and (consp frame) (getf frame :source))))))

(defun incident-packet (incident)
  "A compositor or worker incident snapshot as GENERIX.WORKER captures it."
  (make-context-packet
   :backtrace (format nil "~A in ~A / ~A" (getf incident :condition) (getf incident :owner)
                      (getf incident :phase))
   :fields (context-fields "Message" (getf incident :message)
                           "Seen" (let ((time (getf incident :time)))
                                    (and (integerp time) (iso-time (- time 2208988800))))
                           "Repeats" (getf incident :count))
   :body (frame-lines (getf incident :frames)) :language "text"))

(defmethod serialize-for-agent ((object cons) &key detail-level)
  (declare (ignore detail-level))
  (let ((length (ignore-errors (list-length object))) (limit (by-detail 6 20 60)))
    (cond ((and (plist-p object length) (getf object :condition) (listp (getf object :frames))
                (getf object :frames))
           (incident-packet object))
          ((plist-p object length)
           (make-context-packet
            :plist (format nil "Property list, ~D key~:P" (floor length 2))
            :fields (loop for (key value) on object by #'cddr repeat limit
                          collect (cons (string-downcase (symbol-name key))
                                        (guarded-value key value (by-detail 80 200 400))))
            :truncated-p (> (floor length 2) limit)))
          (t (make-context-packet
              :list (if length (format nil "List, ~D element~:P" length) "Dotted or circular list")
              :body (pretty object) :language "lisp")))))

(defmethod serialize-for-agent ((object hash-table) &key detail-level)
  (declare (ignore detail-level))
  (let ((limit (by-detail 6 20 60)) (rows nil) (seen 0))
    (block scan
      (maphash (lambda (key value)
                 (when (>= seen limit) (return-from scan))
                 (incf seen)
                 (push (cons (safe-print key 60) (guarded-value key value (by-detail 80 200 400))) rows))
               object))
    (make-context-packet
     :table (format nil "Hash table, ~D entr~:@P, test ~A" (hash-table-count object)
                    (hash-table-test object))
     :fields (nreverse rows) :truncated-p (> (hash-table-count object) limit))))

;;; Source definitions

(defun form-end (text start)
  "Index after the form opening at START. Parentheses in strings, comments and
character names do not count."
  (let ((depth 0) (i start) (end (length text)))
    (loop while (< i end) do
      (let ((ch (char text i)))
        (cond ((char= ch #\\) (incf i))
              ((char= ch #\;) (setf i (or (position #\Newline text :start i) end)))
              ((char= ch #\")
               (incf i)
               (loop while (and (< i end) (char/= (char text i) #\"))
                     do (incf i (if (char= (char text i) #\\) 2 1))))
              ((and (char= ch #\#) (< (1+ i) end) (char= (char text (1+ i)) #\|))
               (setf i (let ((close (search "|#" text :start2 (min end (+ i 2)))))
                         (if close (1+ close) end))))
              ((char= ch #\() (incf depth))
              ((char= ch #\))
               (decf depth)
               (when (<= depth 0) (return-from form-end (1+ i)))))
        (incf i)))
    nil))

(defun definition-start (text name)
  "Start of the first toplevel (def… form on a line that names NAME."
  (let ((needle (string-downcase name)) (start 0) (end (length text)))
    (loop while (< start end) do
      (let ((line-end (or (position #\Newline text :start start) end)))
        (when (and (< (+ start 4) line-end) (string-equal "(def" text :start2 start :end2 (+ start 4)))
          (let* ((hit (search needle text :start2 start :end2 line-end :test #'char-equal))
                 (after (and hit (+ hit (length needle)))))
            (when (and hit (find (char text (1- hit)) " (':")
                       (or (= after line-end) (find (char text after) " ()")))
              (return-from definition-start start))))
        (setf start (1+ line-end))))
    nil))

(defun line-start-before (text offset)
  "The nearest line at or before OFFSET that opens a toplevel form."
  (loop for i = (min offset (1- (length text))) then (1- line)
        for line = (and (>= i 0) (position #\Newline text :end (1+ i) :from-end t))
        for start = (if line (1+ line) 0)
        when (and (< start (length text)) (char= #\( (char text start))) return start
        while line))

(defun definition-sources (object)
  (ignore-errors
    (etypecase object
      (function (list (sb-introspect:find-definition-source object)))
      (symbol (loop for type in '(:function :generic-function :macro :class :structure
                                  :condition :variable :constant)
                    append (sb-introspect:find-definition-sources-by-name object type))))))

(defun source-location (object name &key excerpt)
  "Values: the defining file, and with EXCERPT (a character limit) the
1-based line and text of the defining form as the file reads now."
  (dolist (source (definition-sources object))
    (let* ((path (sb-introspect:definition-source-pathname source))
           (file (and path (ignore-errors (namestring (translate-logical-pathname path))))))
      (when file
        (let* ((text (and excerpt
                          (ignore-errors
                            (let ((stat (sb-posix:stat file)))
                              (and (sb-posix:s-isreg (sb-posix:stat-mode stat))
                                   (< (sb-posix:stat-size stat) (* 2 1024 1024))
                                   (uiop:read-file-string file :external-format :utf-8))))))
               ;; The recorded offset counts octets, so a name match is preferred.
               (offset (sb-introspect:definition-source-character-offset source))
               (start (and text (plusp (length text))
                           (or (and name (definition-start text name))
                               (and offset (line-start-before text offset))))))
          (return-from source-location
            (if start
                (values file (1+ (count #\Newline text :end start))
                        (subseq text start (min (length text) (+ start excerpt)
                                                (or (form-end text start) (length text)))))
                (values file nil nil))))))))

(defun source-fields (file line)
  (context-fields "Source" (and file (format nil "~A~@[:~D~]" file line))))

(defun arglist (function package)
  (handler-case
      (let ((*package* (or package *package*)) (*print-pretty* nil) (*print-readably* nil)
            (*print-length* 24) (*print-level* 4))
        (let ((lambda-list (sb-introspect:function-lambda-list function)))
          (if lambda-list (prin1-to-string lambda-list) "()")))
    (error () nil)))

(defun method-lines (function limit)
  (let ((methods (sb-mop:generic-function-methods function)))
    (loop for method in methods repeat limit
          collect (format nil "~{~A ~}~A"
                          (mapcar #'safe-print (method-qualifiers method))
                          (safe-print (loop for spec in (sb-mop:method-specializers method)
                                            collect (if (typep spec 'class) (class-name spec)
                                                        (list 'eql (sb-mop:eql-specializer-object spec))))
                                      160)))))

(defun doc-text (text)
  (and (stringp text) (plusp (length text)) (one-line text (by-detail 140 400 1200))))

(defmethod serialize-for-agent ((object symbol) &key detail-level)
  (declare (ignore detail-level))
  (let* ((package (symbol-package object))
         (macro (macro-function object))
         (function (and (fboundp object) (not macro) (not (special-operator-p object))
                        (fdefinition object)))
         (class (find-class object nil))
         (command (find-command object))
         (setting (find-setting object))
         (ptype (find-presentation-type object)))
    (multiple-value-bind (file line source)
        (source-location object (symbol-name object) :excerpt (by-detail nil 1400 6000))
      (make-context-packet
       :symbol (let ((*package* (find-package :keyword))) (safe-print object 100))
       :fields
       (append
        (context-fields
         "Home" (cond ((null package) "uninterned")
                      ((keywordp object) "keyword")
                      (t (format nil "~(~A~) in ~A"
                                 (nth-value 1 (find-symbol (symbol-name object) package))
                                 (package-name package))))
         "Value" (and (boundp object) (not (keywordp object))
                      (guarded-value object (symbol-value object) (by-detail 80 200 600)))
         "Function" (cond ((special-operator-p object) "special operator")
                          (macro (format nil "macro ~@[~A~]" (arglist macro package)))
                          ((typep function 'generic-function)
                           (format nil "generic function ~@[~A~], ~D method~:P" (arglist function package)
                                   (length (sb-mop:generic-function-methods function))))
                          (function (format nil "function ~@[~A~]" (arglist function package))))
         "Class" (and class
                      (format nil "~(~A~)~@[, superclasses ~{~A~^ ~}~]~@[, slots ~{~(~A~)~^ ~}~]"
                              (class-name (class-of class))
                              (mapcar #'class-name (sb-mop:class-direct-superclasses class))
                              (and (not (eq *detail-level* :brief))
                                   (ignore-errors
                                     (mapcar #'sb-mop:slot-definition-name
                                             (sb-mop:class-direct-slots class))))))
         "Command" (and command (doc-text (command-documentation command)))
         "Setting" (and setting (format nil "~A (default ~A)" (safe-print (setting-value object) 120)
                                        (safe-print (setting-default-value setting) 80)))
         "Presentation type" (and ptype (doc-text (presentation-type-documentation ptype)))
         "Documentation" (doc-text (or (ignore-errors (documentation object 'function))
                                       (ignore-errors (documentation object 'variable))
                                       (and class (ignore-errors (documentation class t))))))
        (source-fields file line))
       :body source :language "lisp"))))

(defun function-name (function)
  (if (typep function 'generic-function)
      (sb-mop:generic-function-name function)
      (nth-value 2 (function-lambda-expression function))))

(defmethod serialize-for-agent ((object function) &key detail-level)
  (declare (ignore detail-level))
  (let* ((name (function-name object))
         (symbol (cond ((symbolp name) name)
                       ((and (consp name) (eq (first name) 'setf) (symbolp (second name))) (second name))))
         (package (and symbol (symbol-package symbol)))
         (generic (typep object 'generic-function)))
    (multiple-value-bind (file line source)
        (source-location object (and symbol (symbol-name symbol)) :excerpt (by-detail nil 1400 6000))
      (make-context-packet
       :function (let ((*package* (find-package :keyword))) (safe-print name 100))
       :fields (append
                (context-fields
                 "Kind" (cond (generic (format nil "generic function, ~D method~:P"
                                               (length (sb-mop:generic-function-methods object))))
                              ((sb-kernel::closurep object) "closure")
                              (t "compiled function"))
                 "Lambda list" (arglist object package)
                 "Documentation" (doc-text (ignore-errors (documentation object t)))
                 "Methods" (and generic (not (eq *detail-level* :brief))
                                (format nil "~{~A~^; ~}" (method-lines object (by-detail 0 8 32)))))
                (source-fields file line))
       :body source :language "lisp"))))

(defmethod serialize-for-agent ((object condition) &key detail-level)
  (declare (ignore detail-level))
  (multiple-value-bind (slots more) (slot-fields object (by-detail 4 12 32))
    (make-context-packet
     :condition (type-label object)
     :fields (append
              (context-fields
               "Message" (safe-princ object (by-detail 200 600 2000))
               "Severity" (cond ((typep object 'error) "error") ((typep object 'warning) "warning")
                                ((typep object 'serious-condition) "serious condition")
                                (t "signal"))
               "Supertypes" (ignore-errors
                             (format nil "~{~A~^ ~}"
                                     (loop for class in (rest (sb-mop:class-precedence-list (class-of object)))
                                           for name = (class-name class)
                                           until (member name '(condition t)) collect name))))
              slots)
     :truncated-p more)))

(defclass agent-backtrace ()
  ((condition :initarg :condition :initform nil :reader backtrace-condition)
   (message :initarg :message :initform nil :reader backtrace-message)
   (frames :initarg :frames :initform nil :reader backtrace-frames)
   (restarts :initarg :restarts :initform nil :reader backtrace-restarts)
   (captured-ms :initform (now-ms) :reader backtrace-captured-ms))
  (:documentation "Frame names and restart names copied while a stack was live."))

(defmethod present-object ((trace agent-backtrace))
  (values 'presentation-object
          (format nil "Backtrace, ~D frame~:P~@[: ~A~]" (length (backtrace-frames trace))
                  (and (backtrace-condition trace) (type-label (backtrace-condition trace))))))

(defun capture-backtrace (&key condition (count 24))
  "Copy the current stack, for use inside a handler. Holds no frame or restart objects."
  (sb-vm:without-arena
    (let ((frames nil))
      (ignore-errors
        (sb-debug:map-backtrace
         (lambda (frame)
           (let ((path (ignore-errors
                         (sb-di:debug-source-namestring
                          (sb-di:code-location-debug-source (sb-di:frame-code-location frame))))))
             (push (list :name (safe-print (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)) 120)
                         :source (and (stringp path) (clip path 200)))
                   frames)))
         :from :current-frame :count count))
      (make-instance 'agent-backtrace
                     :condition condition :message (and condition (safe-princ condition 600))
                     :frames (nreverse frames)
                     :restarts (loop for restart in (ignore-errors (compute-restarts condition))
                                     collect (safe-print (restart-name restart) 60))))))

(defmethod serialize-for-agent ((object agent-backtrace) &key detail-level)
  (declare (ignore detail-level))
  (let ((condition (backtrace-condition object)))
    (make-context-packet
     :backtrace (if condition (type-label condition) "Stack snapshot")
     :fields (context-fields "Message" (backtrace-message object)
                             "Frames" (length (backtrace-frames object))
                             "Restarts" (and (backtrace-restarts object)
                                             (format nil "~{~A~^ ~}" (backtrace-restarts object))))
     :body (frame-lines (backtrace-frames object)) :language "text")))

(defmethod serialize-for-agent ((object command-descriptor) &key detail-level)
  (serialize-for-agent (command-name object) :detail-level detail-level))

(defmethod serialize-for-agent ((object setting-descriptor) &key detail-level)
  (declare (ignore detail-level))
  (let ((name (setting-name object)))
    (make-context-packet
     :setting (safe-print name 80)
     :fields (context-fields "Value" (guarded-value name (setting-value name) 200)
                             "Default" (guarded-value name (setting-default-value object) 200)
                             "Type" (safe-print (setting-value-type object) 200)
                             "Changed by" (setting-modified-by object)
                             "Documentation" (doc-text (setting-documentation object))))))

;;; ---------------------------------------------------------------------------
;;; 4. Serializers: files, processes, windows and activities
;;; ---------------------------------------------------------------------------

(defun read-octets-as-text (path limit)
  "Values: up to LIMIT octets of PATH as text, and whether a NUL octet was read."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let* ((buffer (make-array limit :element-type '(unsigned-byte 8)))
           (count (read-sequence buffer in)))
      (values (sb-ext:octets-to-string buffer :end count :external-format '(:utf-8 :replacement #\?))
              (and (find 0 buffer :end count) t)
              count))))

(defun sensitive-file-p (native)
  (let* ((slash (position #\/ native :from-end t))
         (name (string-downcase (subseq native (if slash (1+ slash) 0)))))
    (or (sensitive-name-p name)
        (member name '(".env" ".netrc" ".npmrc" ".pgpass" "id_rsa" "id_ed25519" "id_ecdsa" "id_dsa")
                :test #'string=)
        (and (> (length name) 5) (string= ".env." name :end2 5))
        (some (lambda (suffix)
                (and (> (length name) (length suffix))
                     (string= suffix name :start2 (- (length name) (length suffix)))))
              '(".pem" ".key" ".p12" ".pfx" ".kdbx" ".gpg" ".keystore"))
        (search "/.ssh/" native) (search "/.gnupg/" native))))

(defun read-context-file (native expected limit)
  "Read only the regular file we inspected. Fail closed on a path change."
  (let ((fd (sb-posix:open native (logior sb-posix:o-rdonly sb-posix:o-nofollow sb-posix:o-nonblock))))
    (unwind-protect
         (let* ((stat (sb-posix:fstat fd))
                ;; Check the kernel's resolved path for this very descriptor,
                ;; including any symlinked parent (e.g. an alias for ~/.ssh).
                (actual (sb-posix:readlink (format nil "/proc/self/fd/~D" fd))))
           (unless (and (sb-posix:s-isreg (sb-posix:stat-mode stat))
                        (= (sb-posix:stat-dev expected) (sb-posix:stat-dev stat))
                        (= (sb-posix:stat-ino expected) (sb-posix:stat-ino stat))
                        (not (sensitive-file-p actual)))
             (return-from read-context-file (values nil nil 0 t)))
           (let* ((bytes (make-array limit :element-type '(unsigned-byte 8)))
                  (n (sb-sys:with-pinned-objects (bytes)
                       (sb-posix:read fd (sb-sys:vector-sap bytes) limit))))
             (values (sb-ext:octets-to-string bytes :end n :external-format '(:utf-8 :replacement #\?))
                     (find 0 bytes :end n) n)))
      (sb-posix:close fd))))

(defun directory-names (native limit)
  "Values: up to LIMIT sorted entry names (directories end in /), and the entry count, capped at 10000."
  (let ((dir (sb-posix:opendir native)) (names nil) (count 0))
    (unwind-protect
         (loop for entry = (sb-posix:readdir dir)
               until (or (sb-alien:null-alien entry) (>= count 10000))
               do (let ((name (sb-posix:dirent-name entry)))
                    (unless (member name '("." "..") :test #'string=)
                      (incf count)
                      (push name names))))
      (sb-posix:closedir dir))
    (let ((shown (subseq (sort names #'string<) 0 (min limit (length names)))))
      (values (loop for name in shown
                    collect (if (ignore-errors
                                 (sb-posix:s-isdir
                                  (sb-posix:stat-mode
                                   (sb-posix:stat (format nil "~A/~A" (string-right-trim "/" native) name)))))
                                (concatenate 'string name "/") name))
              count))))

(defun file-language (native)
  (let* ((dot (position #\. native :from-end t)) (slash (or (position #\/ native :from-end t) -1))
         (type (and dot (> dot (1+ slash)) (string-downcase (subseq native (1+ dot))))))
    (cond ((member type '("lisp" "asd" "cl" "el" "scm") :test #'equal) "lisp")
          ((member type '("md" "markdown") :test #'equal) "markdown")
          ((and type (<= (length type) 6) (every #'alphanumericp type)) type)
          (t "text"))))

(defmethod serialize-for-agent ((object pathname) &key detail-level)
  (declare (ignore detail-level))
  (when (wild-pathname-p object)
    (return-from serialize-for-agent
      (make-context-packet :file (safe-print object 200) :fields (context-fields "Kind" "wild pathname"))))
  (let* ((native (sb-ext:native-namestring (merge-pathnames object) :as-file t))
         (stat (ignore-errors (sb-posix:lstat native)))
         (mode (and stat (sb-posix:stat-mode stat)))
         (target (and stat (sb-posix:s-islnk mode)
                      (ignore-errors (sb-posix:readlink native))))
         (common (and stat (context-fields "Mode" (format nil "~4,'0O" (logand #o7777 mode))
                                           "Modified" (iso-time (sb-posix:stat-mtime stat))
                                           "Link to" target))))
    (cond ((null stat)
           (make-context-packet :file native :fields (context-fields "State" "missing")))
          ((sb-posix:s-islnk mode)
           (make-context-packet :file native
                                :fields (append (context-fields "Kind" "symbolic link"
                                                                "Contents" "withheld") common)))
          ((sb-posix:s-isdir mode)
           (multiple-value-bind (names count) (directory-names native (by-detail 8 40 200))
             (make-context-packet
              :directory native
              :fields (append (context-fields "Entries" (if (>= count 10000) "10000 or more" count)) common)
              :body (format nil "~{~A~^~%~}" names) :language "text"
              :truncated-p (> count (length names)))))
          ((not (sb-posix:s-isreg mode))
           (make-context-packet :file native :fields (append (context-fields "Kind" "special file") common)))
          (t
           (let ((size (sb-posix:stat-size stat)) (limit (by-detail 0 2400 9600)))
             (multiple-value-bind (text binary shown withheld)
                 (cond ((sensitive-file-p native) (values nil nil 0 t))
                       ((zerop limit) (values nil nil 0))
                       (t (read-context-file native stat limit)))
               (make-context-packet
                :file native
                :fields (append
                         (context-fields "Size" (format nil "~:D byte~:P" size)
                                         "Contents" (cond (withheld "withheld by file policy")
                                                          (binary "binary, not shown")
                                                          ((and text (< shown size))
                                                           (format nil "first ~:D bytes" shown))))
                         common)
                :body (and text (not binary) text) :language (file-language native)
                :truncated-p (and text (not binary) (< shown size)))))))))

(defclass process-ref ()
  ((pid :initarg :pid :reader process-ref-pid)
   (start :initarg :start :initform nil :reader process-ref-start))
  (:documentation "A Linux process named by PID, read from /proc when it is described."))
(defun make-process-ref (pid &optional start)
  (check-type pid (integer 1))
  (make-instance 'process-ref :pid pid :start start))
(defmethod present-object ((process process-ref))
  (values 'presentation-object (format nil "Process ~D" (process-ref-pid process))))

(defun redact-arguments (arguments)
  "Hide the value of key=value arguments and of the argument after a flag whose name looks secret."
  (loop with hide = nil
        for argument in arguments
        for equals = (position #\= argument)
        collect (cond (hide (setf hide nil) "[redacted]")
                      ((and equals (sensitive-name-p (subseq argument 0 equals)))
                       (concatenate 'string (subseq argument 0 (1+ equals)) "[redacted]"))
                      ((and (plusp (length argument)) (char= #\- (char argument 0))
                            (sensitive-name-p argument))
                       (setf hide t) argument)
                      (t argument))))

(defun process-packet (pid)
  (let* ((status (ignore-errors (read-octets-as-text (format nil "/proc/~D/status" pid) 8192)))
         (table (and status
                     (loop for line in (split-string status #\Newline)
                           for colon = (position #\: line)
                           when colon
                             collect (cons (subseq line 0 colon)
                                           (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))))
         (command (ignore-errors (read-octets-as-text (format nil "/proc/~D/cmdline" pid) 4096))))
    (flet ((field (key) (cdr (assoc key table :test #'string=)))
           (link (name) (ignore-errors (sb-posix:readlink (format nil "/proc/~D/~A" pid name)))))
      (if (null status)
          (make-context-packet :process (format nil "PID ~D" pid)
                               :fields (context-fields "State" "not running, or not visible"))
          (make-context-packet
           :process (format nil "~A [~D]" (or (field "Name") "?") pid)
           :fields (context-fields
                    "State" (field "State") "Parent PID" (field "PPid")
                    "User ID" (let ((uid (field "Uid")))
                                (and uid (first (split-string (substitute #\Space #\Tab uid) #\Space))))
                    "Threads" (field "Threads") "Resident memory" (field "VmRSS")
                    "Executable" (link "exe") "Working directory" (link "cwd")
                    "Command line"
                    (and command (plusp (length command))
                         (one-line (format nil "~{~A~^ ~}"
                                           (redact-arguments
                                            (remove "" (split-string command (code-char 0)) :test #'string=)))
                                   (by-detail 120 400 1600)))))))))

(defmethod serialize-for-agent ((object process-ref) &key detail-level)
  (declare (ignore detail-level))
  ;; Only Process Inspector rows supply start ticks. Check both sides of
  ;; the multi-file /proc read so PID reuse cannot mix two identities.
  (let ((start (process-ref-start object)) (pid (process-ref-pid object)))
    (flet ((current-p ()
             (let ((live (ignore-errors (uiop:symbol-call :generix.process-inspector :read-process pid))))
               (and live (eql start (uiop:symbol-call :generix.process-inspector :process-start live))))))
      (if (null start) (process-packet pid)
          (let ((packet (and (current-p) (process-packet pid))))
            (if (and packet (current-p)) packet
                (make-context-packet :process (format nil "PID ~D" pid)
                                     :fields (context-fields "State" "exited or changed identity"))))))))

(defun desktop-engine ()
  (let ((s session:*active-session*)) (and s (ignore-errors (session:session-engine s)))))

(defun ui-outline (root limit)
  "Values: an indented outline of the visible widgets under ROOT, and whether it was cut at LIMIT lines."
  (let ((lines nil) (count 0))
    (labels ((visit (node depth)
               (when (ui-visible-p node)
                 (incf count)
                 (when (<= count limit)
                   (let ((label (ui-label-text node))
                         (value (ignore-errors (ui-value node))))
                     (push (format nil "~A~(~A~)~@[ ~S~]~@[ = ~A~]"
                                   (make-string (* 2 depth) :initial-element #\Space)
                                   (class-name (class-of node))
                                   (and (stringp label) (plusp (length label)) (one-line label 60))
                                   (and (or (stringp value) (numberp value) (eq value t))
                                        (safe-print value 60)))
                           lines)))
                 (dolist (child (ui-active-children node)) (visit child (1+ depth))))))
      (visit root 0))
    (values (format nil "~{~A~^~%~}" (nreverse lines)) (> count limit))))

(defmethod serialize-for-agent ((object t1:surface-entry) &key detail-level)
  (declare (ignore detail-level))
  (let* ((engine (desktop-engine)) (peer (t1:surface-entry-peer object))
         (app (and (typep peer 'win:native-lisp-window) (win:native-window-app peer)))
         (limit (by-detail 0 40 200)))
    (multiple-value-bind (outline more)
        (if (and (plusp limit) (typep app 'ui-window-app))
            (ui-outline (ui-app-root app) limit)
            (values nil nil))
      (make-context-packet
       :window (let ((title (t1:surface-entry-title object)))
                 (if (plusp (length title)) title "Untitled window"))
       :fields (context-fields
                "Kind" (if (eq (t1:surface-entry-kind object) :native) "native Lisp window" "Wayland client")
                "App ID" (let ((id (t1:surface-entry-app-id object))) (and (plusp (length id)) id))
                "Handle" (format nil "#x~X" (t1:surface-entry-id object))
                "State" (if (t1:surface-entry-active-p object) "mapped" "closed")
                "Activity" (t1:surface-entry-activity object)
                "Geometry" (format nil "~D x ~D at (~D, ~D)" (t1:surface-entry-width object)
                                   (t1:surface-entry-height object) (t1:surface-entry-x object)
                                   (t1:surface-entry-y object))
                "Placement" (if (t1:surface-entry-floating-p object)
                                (format nil "floating, z-order ~D" (t1:surface-entry-z-order object))
                                "tiled")
                "Focused" (and engine (if (= (t1:surface-entry-id object) (t1:engine-focused-surface-id engine))
                                          "yes" "no"))
                "Application" (and app (class-name (class-of app))))
       :body outline :language "text" :truncated-p more))))

(defmethod serialize-for-agent ((object win:desktop-window-base) &key detail-level)
  (serialize-for-agent (win:window-entry object) :detail-level detail-level))

(defmethod serialize-for-agent ((object t1:activity-descriptor) &key detail-level)
  (declare (ignore detail-level))
  (let* ((engine (desktop-engine)) (name (t1:activity-name object))
         (windows (and engine (remove-if-not (lambda (entry) (eq name (t1:surface-entry-activity entry)))
                                             (t1:engine-list-all-active-surfaces engine))))
         (limit (by-detail 4 24 96)))
    (make-context-packet
     :activity (safe-print name 80)
     :fields (context-fields "Layout" (t1:activity-layout object)
                             "Current" (and engine (if (eq name (t1:engine-active-activity engine)) "yes" "no"))
                             "Windows" (and engine (length windows)))
     :body (and windows
                (format nil "~{~A~^~%~}"
                        (loop for entry in windows repeat limit
                              collect (format nil "~A  (~A)" (t1:surface-entry-title entry)
                                              (t1:surface-entry-app-id entry)))))
     :language "text" :truncated-p (> (length windows) limit))))

(defun install-optional-serializers ()
  "Add methods for classes of optional subsystems that are loaded. Call it
again after loading the Process Inspector or File Browser later."
  (flet ((name-in (package name)
           (let ((package (find-package package))) (and package (find-symbol name package)))))
    (let ((process (name-in "GENERIX.PROCESS-INSPECTOR" "OS-PROCESS"))
          (pid (name-in "GENERIX.PROCESS-INSPECTOR" "PROCESS-PID"))
          (start (name-in "GENERIX.PROCESS-INSPECTOR" "PROCESS-START"))
          (entry (name-in "GENERIX.FILE-BROWSER" "FS-ENTRY"))
          (path (name-in "GENERIX.FILE-BROWSER" "ENTRY-PATH")))
      (when (and process pid start (find-class process nil) (fboundp pid) (fboundp start))
        (eval `(defmethod serialize-for-agent ((object ,process) &key detail-level)
                 (serialize-for-agent (make-process-ref (,pid object) (,start object)) :detail-level detail-level))))
      (when (and entry path (find-class entry nil) (fboundp path))
        (eval `(defmethod serialize-for-agent ((object ,entry) &key detail-level)
                 (let ((path (,path object)))
                   (serialize-for-agent (if (stringp path) (sb-ext:parse-native-namestring path) path)
                                        :detail-level detail-level)))))
      (list process entry))))
(install-optional-serializers)

;;; ---------------------------------------------------------------------------
;;; 5. Compositor-thread hand-over and change tracking
;;; ---------------------------------------------------------------------------

(defvar *desktop-thread* nil "The thread that last ran AGENTIC-POLL.")
(defvar *mailbox* nil "Function designators from other threads, newest first.")
(defvar *last-fault* nil "The last error a queued change signalled.")
(defvar *id-counter* (list 0))
(defvar *agent-targets* nil "Registered targets in registration order.")
(defvar *default-agent-target* nil "Id of the preferred target, or NIL.")
(defvar *attention-items* nil "Every retained attention item, newest first.")
(defvar *dispatch-history* nil "Dispatch records, newest first.")
(defvar *dispatch-history-limit* 64 "Dispatch records kept. Each holds its payload object.")
(defvar *resolved-limit* 32 "Resolved attention items kept.")
(defvar *staged* nil "NIL, or a one-element list holding the object the desk sends.")
(defvar *desks* nil "Open Agent Desk applications.")
(defvar *desk-window* nil)
(defvar *badges* nil "Weak pointers to mounted Front Panel badges.")
(declaim (type fixnum *pending-count*))
(defvar *pending-count* 0)
(defvar *badge-level* :quiet)
(defvar *batch-depth* 0)
(defvar *batch-dirty* nil)

(defun next-id () (1+ (sb-ext:atomic-incf (car *id-counter*))))

(defun on-desktop-thread-p ()
  (let ((thread *desktop-thread*))
    (or (null thread) (eq thread sb-thread:*current-thread*)
        (not (sb-thread:thread-alive-p thread)))))

(defun post-to-desktop (function)
  "Queue FUNCTION, a designator of no arguments, to run on the compositor thread at its next poll."
  (loop for old = *mailbox*
        until (eq old (sb-ext:compare-and-swap (symbol-value '*mailbox*) old (cons function old))))
  nil)

(defun call-on-desktop (function)
  (if (on-desktop-thread-p)
      (sb-vm:without-arena (funcall function))
      (post-to-desktop function))
  nil)

(declaim (ftype function update-desk update-badges list-pending-attention attention-item-kind))

(defun agentic-changed ()
  "Republish queue counts to the badge and every open desk."
  (if (plusp *batch-depth*)
      (setf *batch-dirty* t)
      (let ((pending (list-pending-attention)))
        (setf *pending-count* (length pending)
              *badge-level* (cond ((null pending) :quiet)
                                  ((find-if (lambda (item) (member (attention-item-kind item) '(:blocked :error)))
                                            pending)
                                   :alert)
                                  ((every (lambda (item) (eq (attention-item-kind item) :completed)) pending) :done)
                                  (t :waiting)))
        (update-badges)
        (mapc #'update-desk *desks*)))
  nil)

(defun note-change ()
  (if (on-desktop-thread-p) (agentic-changed) (post-to-desktop 'agentic-changed)))

(defmacro with-batched-changes (&body body)
  "Run BODY, then republish once if anything in it changed."
  `(progn
     (incf *batch-depth*)
     (unwind-protect (progn ,@body)
       (when (and (zerop (decf *batch-depth*)) *batch-dirty*)
         (setf *batch-dirty* nil)
         (agentic-changed)))))

(defun toast (summary body &key (urgency :normal) (timeout-ms 6000) action)
  (generix.notifications:push-notification
   :app-name "agents" :summary (one-line summary 44) :body (one-line body 96)
   :urgency urgency :timeout-ms timeout-ms :action-fn action))

;;; ---------------------------------------------------------------------------
;;; 6. Agent targets
;;; ---------------------------------------------------------------------------

(deftype agent-harness () '(member :claude :codex :agy :side2 :local))
(deftype agent-state () '(member :idle :working :waiting-approval :blocked))

(defclass agent-target ()
  ((id :initarg :id :reader agent-target-id)
   (name :initarg :name :accessor agent-target-name)
   (harness :initarg :harness :accessor agent-target-harness)
   (state :initarg :state :initform :idle :accessor agent-target-state)
   (transport-fn :initarg :transport-fn :initform nil :accessor agent-target-transport-fn)
   (workspace-path :initarg :workspace-path :initform nil :accessor agent-target-workspace-path)
   (format :initarg :format :initform :markdown :accessor agent-target-format)
   (detail :initarg :detail :initform "" :accessor agent-target-detail)
   (window :initarg :window :initform nil :accessor agent-target-window)
   (jump-fn :initarg :jump-fn :initform nil :accessor agent-target-jump-fn)
   (source :initarg :source :initform nil :accessor agent-target-source)
   (last-used-ms :initform 0 :accessor agent-target-last-used-ms))
  (:documentation "One agent session the desktop can hand objects to.
TRANSPORT-FN receives the target and an AGENT-DISPATCH-RECORD and returns true
when the message was delivered, :PENDING when it will call COMPLETE-DISPATCH
later, or NIL and a reason. FORMAT is :MARKDOWN or :SEXP. WINDOW is a
SURFACE-ENTRY, or text found in the title or app id of the agent's window.
JUMP-FN, if set, receives the target and takes the user to it."))

(define-presentation-type agent-target (presentation-object)
  "An AI agent session that desktop objects can be presented to.")
(defmethod present-object ((target agent-target))
  (values 'agent-target
          (format nil "~A (~(~A~), ~(~A~))" (agent-target-name target) (agent-target-harness target)
                  (agent-target-state target))))

(defmethod (setf agent-target-state) :around (value (target agent-target))
  (check-type value agent-state)
  (let ((old (agent-target-state target)))
    (prog1 (call-next-method)
      (unless (eq old value) (note-change)))))

(defun find-agent-target (designator)
  "DESIGNATOR is a target, a registered id, or a registered name."
  (cond ((typep designator 'agent-target) designator)
        ((null designator) nil)
        (t (or (find designator *agent-targets* :key #'agent-target-id :test #'equal)
               (and (stringp designator)
                    (find designator *agent-targets* :key #'agent-target-name :test #'string-equal))))))

(defun list-agent-targets (&key harness state)
  (loop for target in *agent-targets*
        when (and (or (null harness) (eq harness (agent-target-harness target)))
                  (or (null state) (eq state (agent-target-state target))))
          collect target))

(defun register-agent-target (id &rest initargs &key name harness state transport-fn workspace-path
                                                     format detail window jump-fn source)
  "Register the target ID, or update the one already registered under ID in
place, and return it. A new target needs :HARNESS. See AGENT-TARGET for the
other arguments."
  (declare (ignore transport-fn workspace-path detail window jump-fn source))
  (check-type harness (or null agent-harness))
  (check-type state (or null agent-state))
  (check-type format (or null (member :markdown :sexp)))
  (let ((initargs (loop for (key value) on initargs by #'cddr
                        unless (and (null value) (member key '(:name :harness :state :format :detail)))
                          append (list key value)))
        (target (find id *agent-targets* :key #'agent-target-id :test #'equal)))
    (sb-vm:without-arena
      (cond (target (apply #'reinitialize-instance target initargs))
            (t (unless harness (error "The new agent target ~S needs a :HARNESS." id))
               (setf target (apply #'make-instance 'agent-target :id id
                                   :name (or name (princ-to-string id)) initargs)
                     *agent-targets* (append *agent-targets* (list target))))))
    (note-change)
    target))

(defun unregister-agent-target (designator)
  (let ((target (find-agent-target designator)))
    (when (and target (member target *agent-targets*))
      (setf *agent-targets* (remove target *agent-targets*))
      (when (equal *default-agent-target* (agent-target-id target)) (setf *default-agent-target* nil))
      (note-change)
      t)))

(defun default-agent-target ()
  "The target chosen with (SETF DEFAULT-AGENT-TARGET), else the one used most
recently, else the first registered."
  (or (find *default-agent-target* *agent-targets* :key #'agent-target-id :test #'equal)
      (let ((recent (first (sort (copy-list *agent-targets*) #'> :key #'agent-target-last-used-ms))))
        (and recent (plusp (agent-target-last-used-ms recent)) recent))
      (first *agent-targets*)))

(defun (setf default-agent-target) (designator)
  (let ((target (find-agent-target designator)))
    (setf *default-agent-target* (and target (agent-target-id target)))
    (note-change)
    target))

(defun agent-window (target)
  (let ((engine (desktop-engine)) (key (agent-target-window target)))
    (when (and engine key)
      (if (typep key 't1:surface-entry)
          (and (t1:surface-entry-active-p key) key)
          (find-if (lambda (entry)
                     (or (search key (t1:surface-entry-title entry) :test #'char-equal)
                         (search key (t1:surface-entry-app-id entry) :test #'char-equal)))
                   (t1:engine-list-all-active-surfaces engine))))))

(declaim (ftype function show-agentic-desk))

(define-command jump-to-agent ((target agent-target)) ()
  "Go to the agent: its own jump action, else its window, else its row on the Agent Desk."
  (let ((target (find-agent-target target)))
    (when target
      (let ((entry (agent-window target)) (engine (desktop-engine)))
        (cond ((agent-target-jump-fn target) (funcall (agent-target-jump-fn target) target))
              (entry
               (unless (eq (t1:surface-entry-activity entry) (t1:engine-active-activity engine))
                 (t1:engine-set-activity engine (t1:surface-entry-activity entry)))
               (invoke-command 'session:focus-window entry))
              (t (show-agentic-desk :agents)))))
    target))

;;; ---------------------------------------------------------------------------
;;; 7. Attention queue
;;; ---------------------------------------------------------------------------

(deftype attention-kind () '(member :approval :question :blocked :completed :error))

(defclass agent-attention-item ()
  ((id :initarg :id :reader attention-item-id)
   (agent-id :initarg :agent-id :initform nil :reader attention-item-agent-id)
   (agent-name :initarg :agent-name :initform "Agent" :reader attention-item-agent-name)
   (harness :initarg :harness :initform nil :reader attention-item-harness)
   (kind :initarg :kind :reader attention-item-kind)
   (title :initarg :title :initform "" :reader attention-item-title)
   (summary :initarg :summary :initform "" :reader attention-item-summary)
   (payload-object :initarg :payload-object :initform nil :reader attention-item-payload-object)
   (actions :initarg :actions :initform nil :reader attention-item-actions)
   (action-labels :initarg :action-labels :initform nil :reader attention-item-action-labels)
   (created-ms :initarg :created-ms :reader attention-item-created-ms)
   (status :initform :pending :accessor attention-item-status)
   (resolution :initform nil :accessor attention-item-resolution)
   (resolved-ms :initform nil :accessor attention-item-resolved-ms))
  (:documentation "Something an agent needs from the user. ACTIONS is an alist
of a keyword and a function of the item. STATUS is :PENDING or :RESOLVED and
RESOLUTION is the action that resolved it."))

(define-presentation-type agent-attention-item (presentation-object)
  "An approval, question or notice from an agent that waits for the user.")
(defmethod present-object ((item agent-attention-item))
  (values 'agent-attention-item
          (format nil "~A from ~A: ~A" (attention-item-kind item) (attention-item-agent-name item)
                  (one-line (attention-item-title item) 60))))

(defparameter *passive-actions* '(:inspect :jump)
  "Actions that leave an item pending.")

(defun attention-item-agent (item)
  (find-agent-target (attention-item-agent-id item)))

(defun list-pending-attention (&key agent kind)
  "Pending items, oldest first, optionally for one agent or kind."
  (let ((id (and agent (let ((target (find-agent-target agent))) (if target (agent-target-id target) agent)))))
    (nreverse (loop for item in *attention-items*
                    when (and (eq :pending (attention-item-status item))
                              (or (null agent) (equal id (attention-item-agent-id item)))
                              (or (null kind) (eq kind (attention-item-kind item))))
                      collect item))))

(defun pending-attention-count () *pending-count*)

(defun find-attention-item (designator)
  (if (typep designator 'agent-attention-item) designator
      (find designator *attention-items* :key #'attention-item-id :test #'eql)))

(defun settle-agent-state (target &optional resolved)
  "Set TARGET's state from the items still waiting on it."
  (when target
    (let ((kinds (mapcar #'attention-item-kind (list-pending-attention :agent target))))
      (setf (agent-target-state target)
            (cond ((intersection kinds '(:blocked :error)) :blocked)
                  ((intersection kinds '(:approval :question)) :waiting-approval)
                  ((and resolved (member (attention-item-kind resolved) '(:approval :question :blocked)))
                   :working)
                  (resolved :idle)
                  (t (agent-target-state target)))))))

(defun default-actions (kind)
  (flet ((noted (item) (declare (ignore item)) nil))
    (append (if (eq kind :approval)
                (list (cons :approve #'noted) (cons :deny #'noted))
                (list (cons :dismiss #'noted)))
            (list (cons :inspect (lambda (item) (invoke-command 'session:inspect-anything item)))
                  (cons :jump (lambda (item)
                                (let ((target (attention-item-agent item)))
                                  (if target (jump-to-agent target) (show-agentic-desk :agents)))))))))

(defun publish-attention-item (item notify)
  (with-batched-changes
    (push item *attention-items*)
    (let ((target (attention-item-agent item)))
      (when target
        (if (eq (attention-item-kind item) :completed)
            (settle-agent-state target item)
            (settle-agent-state target))))
    (agentic-changed))
  (when notify
    (let ((urgent (not (eq (attention-item-kind item) :completed))))
      (toast (format nil "~A ~A" (attention-item-agent-name item)
                     (ecase (attention-item-kind item)
                       (:approval "needs approval") (:question "asks") (:blocked "is blocked")
                       (:completed "finished") (:error "hit an error")))
             (attention-item-title item)
             :urgency (if urgent :critical :normal) :timeout-ms (if urgent 12000 6000)
             :action (lambda () (show-agentic-desk :queue))))))

(defun enqueue-attention-item (&key agent agent-id agent-name harness (kind :approval) (title "")
                                    (summary "") payload-object actions action-labels (notify t))
  "Queue something an agent needs from the user and return the item.
AGENT designates a registered target and supplies AGENT-ID, AGENT-NAME and
HARNESS; an agent that is not registered passes those three itself. ACTIONS is
an alist of a keyword and a function of the item, run by RESOLVE-ATTENTION-ITEM.
Actions the caller leaves out get defaults: :APPROVE and :DENY that only record
the decision on an :APPROVAL, :DISMISS on other kinds, plus :INSPECT and :JUMP.
ACTION-LABELS is a plist of button texts for the caller's own action keys.
Called off the compositor thread, the item joins the queue at the next poll."
  (check-type kind attention-kind)
  (let* ((target (find-agent-target (or agent agent-id)))
         (item (sb-vm:without-arena
                 (make-instance
                  'agent-attention-item
                  :id (next-id)
                  :agent-id (if target (agent-target-id target) agent-id)
                  :agent-name (cond (target (agent-target-name target)) (agent-name agent-name)
                                    (agent-id (princ-to-string agent-id)) (t "Agent"))
                  :harness (if target (agent-target-harness target) harness)
                  :kind kind :title (clip (princ-to-string title) 400)
                  :summary (clip (princ-to-string summary) 2000)
                  :payload-object payload-object
                  :actions (append (copy-alist actions)
                                   (remove-if (lambda (entry) (assoc (car entry) actions))
                                              (default-actions kind)))
                  :action-labels (copy-list action-labels) :created-ms (now-ms)))))
    (call-on-desktop (lambda () (publish-attention-item item notify)))
    item))

(defun resolved-attention-items ()
  "Resolved items, the most recently resolved first."
  (stable-sort (remove :resolved *attention-items* :key #'attention-item-status :test-not #'eq)
               #'> :key (lambda (item) (or (attention-item-resolved-ms item) 0))))

(defun trim-resolved ()
  (let ((stale (nthcdr *resolved-limit* (resolved-attention-items))))
    (when stale
      (setf *attention-items* (remove-if (lambda (item) (member item stale)) *attention-items*)))))

(defun mark-resolved (item resolution)
  (with-batched-changes
    (setf (attention-item-status item) :resolved (attention-item-resolution item) resolution
          (attention-item-resolved-ms item) (now-ms))
    (trim-resolved)
    (settle-agent-state (attention-item-agent item) item)
    (agentic-changed)))

(defun resolve-attention-item (id action-key)
  "Run ACTION-KEY of the pending item ID (an id or the item) and mark it
resolved. :INSPECT and :JUMP run and leave it pending. Returns the item, or NIL
and the reason. An action that signals leaves the item pending."
  (let* ((item (find-attention-item id))
         (action (and item (cdr (assoc action-key (attention-item-actions item))))))
    (cond ((null item) (values nil "There is no such attention item."))
          ((not (eq :pending (attention-item-status item))) (values nil "That item is already resolved."))
          ((null action) (values nil (format nil "The item has no ~(~A~) action." action-key)))
          (t (handler-case
                 (sb-vm:without-arena
                   (funcall action item)
                   (unless (member action-key *passive-actions*) (mark-resolved item action-key))
                   item)
               (error (condition)
                 (values nil (format nil "~(~A~) failed: ~A" action-key (safe-princ condition 200)))))))))

(define-command approve-attention-item ((item agent-attention-item)) ()
  "Approve what the agent asked for."
  (resolve-attention-item item :approve))
(define-command deny-attention-item ((item agent-attention-item)) ()
  "Deny what the agent asked for."
  (resolve-attention-item item :deny))

(defun action-label (item key)
  (or (getf (attention-item-action-labels item) key)
      (case key (:inspect "INSPECT CONTEXT") (t (string-upcase (substitute #\Space #\- (symbol-name key)))))))

(defun ordered-action-keys (item)
  (let ((keys (mapcar #'car (attention-item-actions item)))
        (leading '(:approve :deny)) (trailing '(:inspect :jump :dismiss)))
    (append (remove-if-not (lambda (key) (member key keys)) leading)
            (remove-if (lambda (key) (or (member key leading) (member key trailing))) keys)
            (remove-if-not (lambda (key) (member key keys)) trailing))))

;;; ---------------------------------------------------------------------------
;;; 8. Presenting objects to agents
;;; ---------------------------------------------------------------------------

(defclass agent-dispatch-record ()
  ((id :initarg :id :reader dispatch-id)
   (target :initarg :target :reader dispatch-target)
   (target-name :initarg :target-name :reader dispatch-target-name)
   (object :initarg :object :reader dispatch-object)
   (packet :initarg :packet :reader dispatch-packet)
   (prompt :initarg :prompt :initform nil :reader dispatch-prompt)
   (message :initarg :message :reader dispatch-message)
   (created-ms :initarg :created-ms :reader dispatch-created-ms)
   (status :initform :pending :accessor dispatch-status)
   (detail :initform "" :accessor dispatch-detail)
   (response :initform nil :accessor dispatch-response)
   (completed-ms :initform nil :accessor dispatch-completed-ms))
  (:documentation "One PRESENT-TO-AGENT call: the object, the packet built
from it, the exact MESSAGE sent, and how delivery went. STATUS is :PENDING,
:DELIVERED or :FAILED."))

(define-presentation-type agent-dispatch-record (presentation-object)
  "A desktop object that was presented to an agent, with the message sent.")
(defmethod present-object ((record agent-dispatch-record))
  (values 'agent-dispatch-record
          (format nil "#~D ~A to ~A (~(~A~))" (dispatch-id record)
                  (one-line (packet-title (dispatch-packet record)) 40)
                  (dispatch-target-name record) (dispatch-status record))))

(define-presentation-type agent-context-packet (presentation-object)
  "The bounded description of one object that an agent receives.")
(defmethod present-object ((packet agent-context-packet))
  (values 'agent-context-packet
          (format nil "~A packet: ~A" (packet-kind packet) (packet-title packet))))

(defun list-dispatch-history () (copy-list *dispatch-history*))

(defun finish-dispatch (record status detail &optional response)
  (setf (dispatch-status record) status
        (dispatch-detail record) (if detail (one-line detail 240) "")
        (dispatch-completed-ms record) (now-ms))
  (when response (setf (dispatch-response record) (clip response 16384)))
  (agentic-changed))

(defun complete-dispatch (record status &key detail response)
  "Finish a dispatch whose transport returned :PENDING. STATUS is :DELIVERED
or :FAILED. Safe from any thread. The agent's RESPONSE, if any, is kept on the
record and announced in the attention queue."
  (check-type status (member :delivered :failed))
  (call-on-desktop
   (lambda ()
     (when (eq :pending (dispatch-status record))
       (with-batched-changes
         (finish-dispatch record status detail response)
         (let ((target (dispatch-target record)))
           (enqueue-attention-item
            :agent target :agent-name (dispatch-target-name record)
            :kind (if (eq status :delivered) :completed :error)
            :title (if (eq status :delivered)
                       (format nil "Reply to: ~A" (packet-title (dispatch-packet record)))
                       (format nil "Delivery failed: ~A" (packet-title (dispatch-packet record))))
            :summary (or (and response (plusp (length response)) response) detail "")
            :payload-object record))))))
  record)

(defun deliver (record)
  (let* ((target (dispatch-target record))
         (transport (and target (agent-target-transport-fn target))))
    (cond ((null target) (finish-dispatch record :failed "No agent target is registered."))
          ((null transport)
           (finish-dispatch record :failed (format nil "~A has no transport." (agent-target-name target))))
          (t (multiple-value-bind (result detail)
                 (handler-case (funcall transport target record)
                   (error (condition) (values nil (safe-princ condition 240))))
               (setf (agent-target-last-used-ms target) (now-ms))
               (cond ((eq result :pending)
                      (setf (dispatch-detail record) "Waiting for the agent")
                      (when (eq :idle (agent-target-state target)) (setf (agent-target-state target) :working))
                      (agentic-changed))
                     (result
                      (when (eq :idle (agent-target-state target)) (setf (agent-target-state target) :working))
                      (finish-dispatch record :delivered (and (stringp detail) detail)))
                     (t (finish-dispatch record :failed (or (and (stringp detail) detail)
                                                            "The transport refused the message.")))))))))

(defun publish-dispatch (record notify)
  (with-batched-changes
    (push record *dispatch-history*)
    (let ((tail (nthcdr (max 0 (1- *dispatch-history-limit*)) *dispatch-history*)))
      (when tail (setf (cdr tail) nil)))
    (deliver record)
    (agentic-changed))
  (when notify
    (let ((failed (eq :failed (dispatch-status record))))
      (toast (format nil "~A ~A" (ecase (dispatch-status record)
                                  (:pending "Queued for") (:delivered "Sent to") (:failed "Could not send to"))
                     (dispatch-target-name record))
             (if failed (dispatch-detail record)
                 (format nil "~A (~:D characters)" (packet-title (dispatch-packet record))
                         (length (dispatch-message record))))
             :urgency (if failed :critical :normal)
             :action (lambda () (show-agentic-desk :history))))))

(defun present-to-agent (object &key target prompt (detail-level :standard) format (notify t))
  "Describe OBJECT with SERIALIZE-FOR-AGENT and send it, after PROMPT if given,
to TARGET: an AGENT-TARGET, its id or name, or by default DEFAULT-AGENT-TARGET.
Returns the AGENT-DISPATCH-RECORD, which is also added to the history shown on
the Agent Desk. A missing target or a failed transport is recorded as a :FAILED
dispatch, not signalled. FORMAT overrides the target's :MARKDOWN or :SEXP."
  (let* ((target (if target (find-agent-target target) (default-agent-target)))
         (packet (serialize-for-agent object :detail-level detail-level))
         (prompt (and prompt (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                      (princ-to-string prompt))))
                               (and (plusp (length text)) (clip text 4000)))))
         (context (render-packet packet (or format (and target (agent-target-format target)) :markdown)))
         (record (sb-vm:without-arena
                   (make-instance 'agent-dispatch-record
                                  :id (next-id) :target target
                                  :target-name (if target (agent-target-name target) "no agent")
                                  :object object :packet packet :prompt prompt
                                  :message (if prompt (format nil "~A~2%~A" prompt context) context)
                                  :created-ms (now-ms)))))
    (call-on-desktop (lambda () (publish-dispatch record notify)))
    record))

;; DEFINE-COMMAND takes positional arguments only, so the keyword API is registered by hand.
(generix.protocol::%register-command
 'present-to-agent "Send this object, as a bounded context packet, to the default agent."
 '((:var object :type presentation-object)) nil #'present-to-agent
 #.(or *compile-file-truename* *load-truename*))

(define-command stage-for-agent ((object presentation-object)) ()
  "Stage OBJECT as the context that SEND OBJECT on the Agent Desk sends."
  (setf *staged* (list object))
  (note-change)
  object)

(defun unstage-agent-object ()
  (setf *staged* nil)
  (note-change))

(defun staged-agent-object ()
  "Values: the staged object, and whether one is staged."
  (values (car *staged*) (and *staged* t)))

;;; ---------------------------------------------------------------------------
;;; 9. Transports
;;; ---------------------------------------------------------------------------

(defun make-inbox-transport (&key directory)
  "A transport that writes each message to its own file for the agent to
read: in DIRECTORY, or in .generix/agent-inbox/ under the target's workspace."
  (lambda (target record)
    (let* ((workspace (agent-target-workspace-path target))
           (root (cond (directory (uiop:ensure-directory-pathname directory))
                       (workspace (merge-pathnames
                                   ".generix/agent-inbox/"
                                   (uiop:ensure-directory-pathname
                                    (if (stringp workspace) (sb-ext:parse-native-namestring workspace)
                                        workspace)))))))
      (if (null root)
          (values nil "The target has no workspace path for its inbox.")
          (let* ((name (format nil "~D-~D" (dispatch-created-ms record) (dispatch-id record)))
                 (file (merge-pathnames (make-pathname :name name :type (if (eq :sexp (agent-target-format target))
                                                                            "sexp" "md"))
                                        root))
                 (temporary (make-pathname :type "tmp" :defaults file)))
            (ensure-directories-exist root)
            (with-open-file (out temporary :direction :output :if-exists :supersede :external-format :utf-8)
              (write-string (dispatch-message record) out))
            (rename-file temporary file)
            (values t (format nil "Wrote ~A" (sb-ext:native-namestring file))))))))

(defun make-command-transport (argv &key (timeout 300))
  "A transport that runs ARGV, a list of strings, once per message in the
target's workspace with the message on standard input. It runs on its own
thread for at most TIMEOUT seconds; standard output becomes the dispatch
response. The whole output is read into memory before it is clipped."
  (check-type argv (cons string))
  (check-type timeout (integer 1))
  (lambda (target record)
    (let ((message (dispatch-message record))
          (directory (let ((workspace (agent-target-workspace-path target)))
                       (and workspace (uiop:ensure-directory-pathname workspace)))))
      (sb-thread:make-thread
       (lambda ()
         (handler-case
             (multiple-value-bind (output problems code)
                 (with-input-from-string (input message)
                   (uiop:run-program (list* "timeout" "-k" "2" (princ-to-string timeout) argv)
                                     :input input :output :string :error-output :string
                                     :ignore-error-status t :directory directory
                                     :external-format :utf-8))
               (if (eql code 0)
                   (complete-dispatch record :delivered :detail "The agent replied" :response output)
                   (complete-dispatch record :failed
                                      :detail (format nil "~A exited with ~A~@[: ~A~]" (first argv) code
                                                      (let ((text (if (plusp (length problems)) problems output)))
                                                        (and (plusp (length text)) (one-line text 160))))
                                      :response output)))
           (error (condition)
             (complete-dispatch record :failed :detail (safe-princ condition 200)))))
       :name (format nil "Agent dispatch ~D" (dispatch-id record)))
      :pending)))

(defparameter *harness-commands*
  '((:claude "claude" "-p")
    (:codex "codex" "exec" "-")
    (:local "ollama" "run"))
  "Headless command per harness for MAKE-HARNESS-TRANSPORT; the message arrives
on standard input. :LOCAL appends the model name. Check each line against the
CLI version installed before relying on it. :AGY and :SIDE2 have no entry.")

(defun make-harness-transport (harness &key model (timeout 300))
  "A command transport from *HARNESS-COMMANDS*. Each message starts a fresh,
non-interactive agent run that spends that provider's quota."
  (let ((argv (rest (assoc harness *harness-commands*))))
    (unless argv
      (error "No headless command is known for ~S. Use MAKE-INBOX-TRANSPORT or MAKE-COMMAND-TRANSPORT." harness))
    (when (and (eq harness :local) (null model)) (error "A :LOCAL transport needs a :MODEL."))
    (make-command-transport (if model (append argv (list model)) argv) :timeout timeout)))

(defun make-side2-transport (agent &optional (send #'side2:side2-send-to-agent))
  "A transport that pastes the message into the terminal of the Side2 AGENT.
It does not press Enter: the user submits it in side2."
  (lambda (target record)
    (declare (ignore target))
    (flet ((acknowledge (event)
             (if (eq (getf event :kind) :ack)
                 (complete-dispatch record :delivered :detail "Pasted into Side2. Submit in the terminal.")
                 (complete-dispatch record :failed :detail (or (getf event :message) "Side2 paste failed")))))
      (multiple-value-bind (queued problem) (funcall send agent (dispatch-message record) #'acknowledge)
        (if queued :pending (values nil problem))))))

;;; ---------------------------------------------------------------------------
;;; 10. Side2 bridge
;;; ---------------------------------------------------------------------------

(defvar *side2-bridge-p* t
  "Mirror live Side2 agents as targets and their open questions as attention items.")
(declaim (type fixnum *side2-seen-generation*))
(defvar *side2-seen-generation* -1)

(defun side2-target-id (agent)
  (format nil "side2:~A:~A" (side2:side2-daemon-id (side2:side2-object-daemon agent))
          (side2:side2-object-id agent)))

(defun open-mission-control (&rest ignored)
  (declare (ignore ignored))
  (ignore-errors (invoke-command 'session:open-side2-mission-control nil)))

(defun mirror-side2-prompt (prompt)
  (let ((agent (side2:side2-prompt-agent prompt)))
    (enqueue-attention-item
     :agent (and agent (side2-target-id agent)) :agent-name "Side2 agent" :harness :side2
     :kind :question :title (side2:side2-prompt-question prompt)
     :summary (format nil "~{~A~^  /  ~}" (side2:side2-prompt-options prompt))
     :payload-object prompt :notify nil
     :actions (append
               (loop for nil in (side2:side2-prompt-options prompt) for index from 0
                     collect (let ((index index))
                               (cons (intern (format nil "OPTION-~D" (1+ index)) :keyword)
                                     (lambda (item)
                                       (declare (ignore item))
                                       (multiple-value-bind (sent problem)
                                           (side2:side2-send-prompt-answer prompt index)
                                         (unless sent (error "~A" (or problem "side2d refused the answer"))))))))
               (list (cons :jump #'open-mission-control)))
     :action-labels (loop for option in (side2:side2-prompt-options prompt) for index from 0
                          append (list (intern (format nil "OPTION-~D" (1+ index)) :keyword)
                                       (string-upcase (one-line option 22)))))))

(defun sync-side2-agents (&optional (agents (side2:side2-all-agents)) (prompts (side2:side2-open-prompts)))
  "Make the registry match AGENTS and the queue match PROMPTS. Sessions that
exited lose their target; a question answered elsewhere leaves the queue."
  (with-batched-changes
    (let ((live (remove :exited agents :key #'side2:side2-agent-state)))
      (dolist (target (copy-list *agent-targets*))
        (when (and (typep (agent-target-source target) 'side2:side2-agent)
                   (not (member (agent-target-source target) live)))
          (unregister-agent-target target)))
      (dolist (agent live)
        (let* ((id (side2-target-id agent)) (known (find-agent-target id))
               (state (case (side2:side2-agent-state agent)
                        (:blocked :blocked) (:working :working) (t :idle))))
          (register-agent-target
           id :name (side2:side2-agent-name agent) :harness :side2 :source agent
           :detail (side2:side2-agent-detail agent) :jump-fn 'open-mission-control
           :transport-fn (if known (agent-target-transport-fn known) (make-side2-transport agent)))
          (unless (list-pending-attention :agent id)
            (setf (agent-target-state (find-agent-target id)) state)))))
    (dolist (item (list-pending-attention))
      (let ((prompt (attention-item-payload-object item)))
        (when (and (typep prompt 'side2:side2-prompt) (not (member prompt prompts)))
          (mark-resolved item :answered-elsewhere))))
    (dolist (prompt prompts)
      (unless (find prompt (list-pending-attention) :key #'attention-item-payload-object)
        (mirror-side2-prompt prompt)))))

;;; ---------------------------------------------------------------------------
;;; 11. Poll
;;; ---------------------------------------------------------------------------

(defun drain-mailbox ()
  (let ((batch (loop for old = *mailbox*
                     when (eq old (sb-ext:compare-and-swap (symbol-value '*mailbox*) old nil))
                       return old)))
    (sb-vm:without-arena
      (dolist (function (reverse batch))
        (handler-case (funcall function)
          (error (condition) (setf *last-fault* (safe-princ condition 400))))))))

(defun agentic-poll ()
  "Apply changes queued by other threads and follow the Side2 model. Call it
once per compositor cycle on the compositor thread. With nothing pending it
reads two variables and allocates nothing."
  (setf *desktop-thread* sb-thread:*current-thread*)
  (when *mailbox* (drain-mailbox))
  (when *side2-bridge-p*
    (let ((generation (side2:side2-model-generation)))
      (declare (type fixnum generation))
      (unless (= generation *side2-seen-generation*)
        (setf *side2-seen-generation* generation)
        (sb-vm:without-arena
          (handler-case (sync-side2-agents)
            (error (condition) (setf *last-fault* (safe-princ condition 400))))))))
  nil)

;; Standalone hook: the session reads the Front Panel's dirty bit once per
;; cycle. A session that calls AGENTIC-POLL itself makes this method redundant.
(defmethod fp:front-panel-dirty-p :around ((panel fp:front-panel-state))
  (agentic-poll)
  (call-next-method))

;;; ---------------------------------------------------------------------------
;;; 12. Inspector views
;;; ---------------------------------------------------------------------------

(defun text-rows (text limit)
  (loop for line in (split-string text #\Newline) repeat limit
        collect (clip (substitute #\Space #\Tab line) 110)))

(defmethod inspect-object ((target agent-target) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (append
     (list (format nil "Agent   ~A" (agent-target-name target))
           (format nil "Harness ~(~A~)   State ~(~A~)   Sends ~(~A~)" (agent-target-harness target)
                   (agent-target-state target) (agent-target-format target))
           (format nil "Workspace   ~A" (or (agent-target-workspace-path target) "none"))
           (format nil "Transport   ~:[none~;configured~]" (agent-target-transport-fn target)))
     (when (plusp (length (agent-target-detail target)))
       (list (clip (agent-target-detail target) 110)))
     (list (generix.apps::item "[JUMP TO AGENT]" target 'agent-target 'jump-to-agent))
     (loop for item in (list-pending-attention :agent target)
           collect (generix.apps::item (nth-value 1 (present-object item)) item 'agent-attention-item
                                       'session:inspect-anything)))))

(defmethod inspect-object ((item agent-attention-item) (body generix.apps::item-list))
  (let ((payload (attention-item-payload-object item)) (target (attention-item-agent item)))
    (generix.apps::show-rows body
      (append
       (list (format nil "~A from ~A~@[ (~(~A~))~]" (attention-item-kind item)
                     (attention-item-agent-name item) (attention-item-harness item))
             (clip (attention-item-title item) 110))
       (text-rows (attention-item-summary item) 12)
       (list (format nil "~A at ~A~@[   ~(~A~)~]" (string-capitalize (attention-item-status item))
                     (clock-label (attention-item-created-ms item)) (attention-item-resolution item)))
       (when (eq :pending (attention-item-status item))
         (append
          (when (assoc :approve (attention-item-actions item))
            (list (generix.apps::item "[APPROVE]" item 'agent-attention-item 'approve-attention-item)))
          (when (assoc :deny (attention-item-actions item))
            (list (generix.apps::item "[DENY]" item 'agent-attention-item 'deny-attention-item)))))
       (when target
         (list (generix.apps::item (format nil "Agent   ~A" (agent-target-name target)) target 'agent-target
                                   'session:inspect-anything)))
       (when payload
         (cons (generix.apps::item (format nil "Payload   ~A" (clip (object-label payload) 90)) payload
                                   'presentation-object 'session:inspect-anything)
               (text-rows (packet-markdown (serialize-for-agent payload :detail-level :brief)) 16)))))))

(defmethod inspect-object ((record agent-dispatch-record) (body generix.apps::item-list))
  (let ((target (dispatch-target record)))
    (generix.apps::show-rows body
      (append
       (list (format nil "Dispatch #~D to ~A at ~A" (dispatch-id record) (dispatch-target-name record)
                     (clock-label (dispatch-created-ms record)))
             (format nil "~A~@[   ~A~]" (string-capitalize (dispatch-status record))
                     (and (plusp (length (dispatch-detail record))) (dispatch-detail record)))
             (format nil "~:D characters, about ~:D tokens" (length (dispatch-message record))
                     (estimate-tokens (dispatch-message record))))
       (when target
         (list (generix.apps::item (format nil "Agent   ~A" (agent-target-name target)) target 'agent-target
                                   'session:inspect-anything)))
       (list (generix.apps::item (format nil "Payload   ~A" (clip (object-label (dispatch-object record)) 90))
                                 (dispatch-object record) 'presentation-object 'session:inspect-anything)
             "Message sent")
       (text-rows (dispatch-message record) 60)
       (when (dispatch-response record)
         (cons "Agent response" (text-rows (dispatch-response record) 40)))))))

(defmethod inspect-object ((packet agent-context-packet) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (cons (format nil "~A packet, ~(~A~) detail, ~:D characters~:[~;, truncated~]" (packet-kind packet)
                  (packet-detail-level packet) (length (packet-markdown packet)) (packet-truncated-p packet))
          (text-rows (packet-markdown packet) 80))))

;;; ---------------------------------------------------------------------------
;;; 13. Front Panel badge
;;; ---------------------------------------------------------------------------

(defclass attention-badge (ui-button) ()
  (:documentation "Front Panel bay: an LED and the count of pending attention items."))

(defun badge-text ()
  (if (zerop *pending-count*) "Agents" (format nil "Agents ~D" *pending-count*)))

(defmethod ui-measure ((node attention-badge) w h)
  (values (+ 30 (measure-text (ui-label-text node) :font :ui)) 24))

(defmethod ui-render ((node attention-badge) canvas theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root)) (ramp (theme-chrome-ramp theme))
         (middle (+ y (floor (ui-h node) 2))))
    (canvas-fill-bevel-rect canvas x y (ui-w node) (ui-h node) (bevel-ramp-base ramp) (bevel-ramp-hi ramp)
                            (bevel-ramp-lo ramp) :sunken-p (generix.ui::pressed-p node))
    (canvas-fill-rect canvas (+ x 7) (- middle 5) 10 10
                      (ecase *badge-level*
                        (:quiet (theme-muted-fg theme)) (:done (theme-ok-fg theme))
                        (:waiting (theme-warn-fg theme)) (:alert (theme-err-fg theme))))
    (canvas-stroke-rect canvas (+ x 7) (- middle 5) 10 10 1 (bevel-ramp-lo ramp))
    (canvas-draw-text canvas (ui-label-text node) (+ x 23) (- middle 8) (bevel-ramp-fg ramp) :font :ui)))

(defmethod ui-mouse-doc ((node attention-badge))
  (values (format nil "~D agent item~:P waiting" *pending-count*) "Open the Attention Queue"
          "Splice into Listener" "Inspect"))

(defun build-attention-badge ()
  (let ((node (make-instance 'attention-badge :id :agent-attention :label (badge-text)
                                              :action (lambda (node)
                                                        (declare (ignore node))
                                                        (show-agentic-desk :queue)))))
    (push (sb-ext:make-weak-pointer node) *badges*)
    node))

(defun update-badges ()
  (let ((text (badge-text)))
    (setf *badges* (delete-if-not #'sb-ext:weak-pointer-value *badges*))
    (dolist (pointer *badges*)
      (let ((node (sb-ext:weak-pointer-value pointer)))
        (when node
          (if (string= text (ui-label-text node))
              (ui-invalidate node)
              (setf (ui-label-text node) text)))))))

(defun register-agentic-front-panel-widget (&key (bar :front-panel) (slot :left) (order 0) (width 116))
  "Mount the attention badge on a desktop bar: an LED, the live count of
pending items, and a click that opens the Attention Queue. Calling it again
replaces the mounted badge and keeps the user's bar layout."
  (fp:define-bar-widget :agent-attention :bar bar :slot slot :order order :width width
                                         :builder 'build-attention-badge
                                         :doc "Agents waiting for approval or an answer. Open the Attention Queue."))

;;; ---------------------------------------------------------------------------
;;; 14. Agent Desk
;;; ---------------------------------------------------------------------------

(defgeneric led-ink (object theme)
  (:documentation "The LED colour that stands for OBJECT's state."))
(defmethod led-ink ((object t) theme) (theme-muted-fg theme))
(defmethod led-ink ((target agent-target) theme)
  (ecase (agent-target-state target)
    (:idle (theme-muted-fg theme)) (:working (theme-ok-fg theme))
    (:waiting-approval (theme-warn-fg theme)) (:blocked (theme-err-fg theme))))
(defmethod led-ink ((item agent-attention-item) theme)
  (cond ((eq :resolved (attention-item-status item)) (theme-muted-fg theme))
        ((eq :completed (attention-item-kind item)) (theme-ok-fg theme))
        ((member (attention-item-kind item) '(:approval :question)) (theme-warn-fg theme))
        (t (theme-err-fg theme))))
(defmethod led-ink ((record agent-dispatch-record) theme)
  (ecase (dispatch-status record)
    (:delivered (theme-ok-fg theme)) (:pending (theme-warn-fg theme)) (:failed (theme-err-fg theme))))

(defclass state-led (ui-node) ()
  (:default-initargs :min-w 16 :min-h 24)
  (:documentation "A square lamp coloured by LED-INK of the node's object."))
(defmethod ui-render ((node state-led) canvas theme root)
  (let ((x (+ 3 (ui-draw-x node root))) (y (+ 7 (ui-draw-y node root))))
    (canvas-fill-rect canvas x y 10 10 (led-ink (ui-object node) theme))
    (canvas-stroke-rect canvas x y 10 10 1 (bevel-ramp-lo (theme-chrome-ramp theme)))))

(defclass agentic-desk-app (ui-window-app)
  ((tabs :accessor desk-tabs)
   (queue :initform (make-instance 'ui-vstack :gap 2 :padding 6) :reader desk-queue)
   (agents :initform (make-instance 'ui-vstack :gap 2 :padding 2) :reader desk-agents)
   (history :initform (make-instance 'ui-vstack :gap 2 :padding 6) :reader desk-history)
   (staged :initform (make-instance 'ui-hstack :gap 6 :padding 0) :reader desk-staged)
   (prompt :accessor desk-prompt)
   (status :initform (make-instance 'ui-label :id :status :text "Ready") :reader desk-status))
  (:default-initargs :title "Agent Desk")
  (:documentation "Attention queue, registered agents and dispatch history in one window."))

(defun text-label (text &rest initargs)
  (apply #'make-instance 'ui-label :text text initargs))

(defun set-status (app text)
  (setf (ui-label-text (desk-status app)) (one-line text 110)))

(defun desk-resolve (app item key)
  (multiple-value-bind (done problem) (resolve-attention-item item key)
    (set-status app (cond ((null done) problem)
                          ((eq :resolved (attention-item-status item))
                           (format nil "~A: ~A" (action-label item key) (attention-item-title item)))
                          (t (format nil "~A: ~A" (action-label item key) (attention-item-agent-name item)))))))

(defun attention-row (app item)
  (make-instance 'ui-vstack :gap 2 :padding 2 :children
    (list (make-instance 'ui-hstack :gap 6 :padding 0 :children
            (list (make-instance 'state-led :object item)
                  (make-instance 'ui-presentation-chip
                                 :id (list :attention (attention-item-id item) :chip) :object item
                                 :label (format nil "~A  ~A" (attention-item-kind item)
                                                (clip (attention-item-agent-name item) 22)))
                  (text-label (clock-label (attention-item-created-ms item)))
                  (text-label (one-line (attention-item-title item) 56))))
          (make-instance 'ui-hstack :gap 6 :padding 0 :children
            (append
             (loop for key in (ordered-action-keys item)
                   collect (let ((key key))
                             (make-instance 'ui-button
                                            :id (list :attention (attention-item-id item) key)
                                            :label (action-label item key) :primary (eq key :approve)
                                            :action (lambda (node)
                                                      (declare (ignore node))
                                                      (desk-resolve app item key)))))
             (list (text-label (one-line (attention-item-summary item) 64)))))
          (make-instance 'ui-divider))))

(defun resolved-row (item)
  (make-instance 'ui-hstack :gap 6 :padding 0 :children
    (list (make-instance 'state-led :object item)
          (make-instance 'ui-presentation-chip
                         :object item
                         :label (format nil "~(~A~)  ~A" (attention-item-resolution item)
                                        (clip (attention-item-agent-name item) 22)))
          (text-label (clock-label (or (attention-item-resolved-ms item) (attention-item-created-ms item))))
          (text-label (one-line (attention-item-title item) 56)))))

(defun queue-rows (app pending)
  (append (if pending
              (loop for item in pending collect (attention-row app item))
              (list (text-label "No agent is waiting for you.")))
          (let ((done (resolved-attention-items)))
            (when done
              (cons (text-label "Recently resolved")
                    (mapcar #'resolved-row (subseq done 0 (min 5 (length done)))))))))

(defun inspected-object ()
  "Values: the object the Object Inspector shows, and whether it shows one."
  (let* ((s session:*active-session*)
         (window (and s (ignore-errors (session:session-inspector-win s)))))
    (when (and window (win:native-window-live-p window))
      (let ((app (win:native-window-app window)))
        (when (generix.apps::inspector-chosen-p app)
          (values (generix.apps:inspector-app-target app) t))))))

(defun dispatch-summary (record)
  (format nil "~A ~A: ~A~@[ (~A)~]"
          (ecase (dispatch-status record)
            (:delivered "Sent to") (:pending "Sending to") (:failed "Could not send to"))
          (dispatch-target-name record) (packet-title (dispatch-packet record))
          (and (plusp (length (dispatch-detail record))) (dispatch-detail record))))

(defun desk-send (app target)
  "Send the staged object with the prompt, or the prompt alone, to TARGET."
  (let ((prompt (string-trim " " (ui-value (desk-prompt app)))))
    (cond ((null target) (set-status app "Register an agent target first."))
          ((and (null *staged*) (zerop (length prompt)))
           (set-status app "Stage an object or type a prompt first."))
          (t (set-status app (dispatch-summary
                              (if *staged*
                                  (present-to-agent (car *staged*) :target target :prompt prompt)
                                  (present-to-agent prompt :target target))))))))

(defun staged-row (app)
  (list (text-label "Object" :min-w 56)
        (if *staged*
            (make-instance 'ui-presentation-chip :id :staged :object (car *staged*)
                                                 :label (clip (object-label (car *staged*)) 44))
            (text-label "Nothing staged"))
        (make-instance 'ui-button :id :stage-inspected :label "STAGE INSPECTED"
                       :action (lambda (node)
                                 (declare (ignore node))
                                 (multiple-value-bind (object found) (inspected-object)
                                   (cond (found (stage-for-agent object)
                                                (set-status app (format nil "Staged ~A" (object-label object))))
                                         (t (set-status app "The Inspector shows no object."))))))
        (make-instance 'ui-button :id :unstage :label "CLEAR" :enabled-p (and *staged* t)
                       :action (lambda (node)
                                 (declare (ignore node))
                                 (unstage-agent-object)
                                 (set-status app "Nothing staged")))))

(defun agent-row (app target)
  (let ((id (agent-target-id target)))
    (make-instance 'ui-hstack :gap 6 :padding 0 :children
      (list (make-instance 'state-led :object target)
            (make-instance 'ui-presentation-chip :id (list :agent id :chip) :object target :min-w 170
                                                 :label (clip (agent-target-name target) 22)
                                                 :primary (eq target (default-agent-target)))
            (text-label (string-downcase (agent-target-harness target)) :min-w 56)
            (text-label (substitute #\Space #\- (string-downcase (agent-target-state target))) :min-w 124)
            (make-instance 'ui-button :id (list :agent id :send) :label "SEND OBJECT"
                           :action (lambda (node) (declare (ignore node)) (desk-send app target)))
            (make-instance 'ui-button :id (list :agent id :jump) :label "JUMP"
                           :action (lambda (node)
                                     (declare (ignore node))
                                     (jump-to-agent target)
                                     (set-status app (format nil "Jumped to ~A" (agent-target-name target)))))
            (text-label (one-line (let ((detail (agent-target-detail target)))
                                    (if (plusp (length detail)) detail
                                        (or (agent-target-workspace-path target) "")))
                                  40))))))

(defun history-row (record)
  (make-instance 'ui-hstack :gap 6 :padding 0 :children
    (list (make-instance 'state-led :object record)
          (make-instance 'ui-presentation-chip :id (list :dispatch (dispatch-id record) :chip)
                                               :object record :min-w 170
                                               :label (format nil "#~D to ~A" (dispatch-id record)
                                                              (clip (dispatch-target-name record) 18)))
          (text-label (clock-label (dispatch-created-ms record)))
          (text-label (format nil "~(~A~), ~:D chars" (dispatch-status record)
                              (length (dispatch-message record)))
                      :min-w 150)
          (make-instance 'ui-presentation-chip :id (list :dispatch (dispatch-id record) :payload)
                                               :object (dispatch-object record)
                                               :label (clip (packet-title (dispatch-packet record)) 44)))))

(defun update-desk (app)
  (let ((pending (list-pending-attention)))
    (ui-rebuild-children (desk-queue app) (queue-rows app pending))
    (ui-rebuild-children (desk-agents app)
                         (or (loop for target in *agent-targets* collect (agent-row app target))
                             (list (text-label "No agent is registered. See REGISTER-AGENT-TARGET."))))
    (ui-rebuild-children (desk-history app)
                         (or (mapcar #'history-row *dispatch-history*)
                             (list (text-label "Nothing has been presented to an agent yet."))))
    (ui-rebuild-children (desk-staged app) (staged-row app))
    (setf (slot-value (desk-tabs app) 'generix.ui::titles)
          (list (format nil "Queue (~D)" (length pending))
                (format nil "Agents (~D)" (length *agent-targets*))
                (format nil "History (~D)" (length *dispatch-history*))))
    (ui-invalidate (desk-tabs app))))

(defmethod initialize-instance :after ((app agentic-desk-app) &key)
  (let* ((prompt (make-instance 'ui-text-input :id :prompt :weight 1 :value ""
                                               :action (lambda (node)
                                                         (declare (ignore node))
                                                         (desk-send app (default-agent-target)))))
         (tabs (make-instance 'ui-tab-view :id :tabs :weight 1 :titles (list "Queue" "Agents" "History")
                 :children
                 (list (make-instance 'ui-scroll-view :children (list (desk-queue app)))
                       (make-instance 'ui-vstack :gap 4 :padding 6 :children
                         (list (desk-staged app)
                               (make-instance 'ui-hstack :gap 6 :padding 0 :children
                                 (list (text-label "Prompt" :min-w 56) prompt))
                               (make-instance 'ui-divider)
                               (make-instance 'ui-scroll-view :weight 1 :children (list (desk-agents app)))))
                       (make-instance 'ui-scroll-view :children (list (desk-history app)))))))
    (setf (desk-tabs app) tabs (desk-prompt app) prompt)
    (ui-attach (ui-app-root app)
               (make-instance 'ui-vstack :gap 4 :padding 8 :children (list tabs (desk-status app))))
    (push app *desks*)
    (update-desk app)))

(defmethod win:app-window-closing :after ((app agentic-desk-app) window)
  (setf *desks* (delete app *desks*))
  (when (eq window *desk-window*) (setf *desk-window* nil)))

(define-application agentic-desk (:title "Agent Desk" :default-activity :dev)
  "Approve, answer and dispatch: every agent's pending requests, the registered agents, and what was sent to them."
  (make-instance 'agentic-desk-app))

(defun show-agentic-desk (&optional tab)
  "Open the Agent Desk, or focus the one that is open, on TAB: :QUEUE, :AGENTS or :HISTORY."
  (let* ((s session:*active-session*) (engine (desktop-engine)))
    (when engine
      (unless (and *desk-window* (win:native-window-live-p *desk-window*))
        (setf *desk-window* (win:launch-application 'agentic-desk engine))
        (push *desk-window* (session:session-native-windows s)))
      (let ((entry (win:window-entry *desk-window*)) (app (win:native-window-app *desk-window*)))
        (unless (eq (t1:surface-entry-activity entry) (t1:engine-active-activity engine))
          (t1:engine-set-activity engine (t1:surface-entry-activity entry)))
        (invoke-command 'session:focus-window entry)
        (when tab
          (setf (ui-selected-index (desk-tabs app)) (or (position tab '(:queue :agents :history)) 0)))
        *desk-window*))))

(define-command open-agentic-desk ((object presentation-object)) ()
  "Open or focus the Agent Desk: attention queue, agents and dispatch history."
  (declare (ignore object))
  (show-agentic-desk))

(defun reset-agentic-state ()
  "Forget every target, attention item and dispatch. For tests and a clean restart."
  (setf *agent-targets* nil *default-agent-target* nil *attention-items* nil *dispatch-history* nil
        *staged* nil *mailbox* nil *side2-seen-generation* -1)
  (agentic-changed))
