;;;; Folio. The only objects passed from a transport to the desktop are data.
(defpackage #:generix.smallweb
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:net #:sb-bsd-sockets) (#:async #:generix.async)
                    (#:win #:generix.windows) (#:session #:generix.session)
                    (#:agent #:generix.agentic))
  (:export #:smallweb-package-version #:smallweb-package-self-check
           #:open-smallweb #:smallweb-backend-protocol #:sw-fetch #:sw-decode
           #:sw-resolve #:sw-cancel #:sw-capabilities #:mock-smallweb-backend
           #:feed-source #:feed-entry #:gopher-item #:gemini-page #:nomadnet-node #:micron-page
           #:document-title #:document-url #:document-source #:*smallweb-boost-predicates*
           #:*smallweb-mute-predicates*))
(in-package #:generix.smallweb)

(defclass document ()
  ((id :initarg :id :reader doc-id)
   (url :initarg :url :reader document-url)
   (title :initarg :title :reader document-title)
   (source :initarg :source :reader document-source)
   (date :initarg :date :initform "" :reader doc-date)
   (blocks :initarg :blocks :initform nil :reader blocks)
   (time :initarg :time :initform (get-universal-time) :reader fetched)
   (lifetime :initarg :lifetime :initform nil :reader lifetime)
   (private :initarg :private :initform nil :reader private-p)))

(setf (documentation 'document-title 'function) "Return the human-readable title of a Folio presentation."
      (documentation 'document-url 'function) "Return the resource address of a Folio presentation."
      (documentation 'document-source 'function) "Return the publisher or protocol label of a Folio presentation.")

(defmacro define-resource (name doc)
  `(progn (defclass ,name (document) () (:documentation ,doc))
          (define-presentation-type ,name (presentation-object) ,doc)))

(define-resource feed-source "A subscribed RSS or Atom source.")
(define-resource feed-entry "A feed entry keyed within its subscription.")
(define-resource gopher-item "A Gopher menu, search result or text file.")
(define-resource gemini-page "A Gemini capsule document.")
(define-resource nomadnet-node "A NomadNet destination in Reticulum.")
(define-resource micron-page "A read-only Micron document.")

(defparameter +resources+ '(feed-source feed-entry gopher-item gemini-page nomadnet-node micron-page))
(defvar *smallweb-mute-predicates* nil
  "Trusted local functions or names taking a document. Any true result hides it from the inbox.")
(defvar *smallweb-boost-predicates* nil
  "Alist of (label . predicate) applied in order to each entry. Use symbol names for live redefinition.")

(defun short (text n)
  (if (> (length text) n) (concatenate 'string (subseq text 0 n) "…") text))

(defun safe-label (text)
  (substitute-if #\Space (lambda (c) (or (< (char-code c) 32) (<= 127 (char-code c) 159))) text))

(defun visible-url (doc)
  (let ((url (document-url doc)))
    (if (private-p doc) "[private]" (subseq url 0 (position #\? url)))))

(defmethod present-object ((d document))
  (values (type-of d) (document-title d)))

(defmethod inspect-object ((d document) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Type      ~A" (type-of d))
          (format nil "Source    ~A" (document-source d))
          (format nil "Title     ~A" (document-title d))
          (format nil "Address   ~A" (visible-url d))
          (format nil "Blocks    ~D" (length (blocks d))))))

(defmethod agent:serialize-for-agent ((d document) &key detail-level)
  (declare (ignore detail-level))
  (agent:make-context-packet :smallweb (if (private-p d) "Private page" (document-title d))
    :fields (agent:context-fields "Address" (visible-url d) "Source" (document-source d))))

;; A block is (style text [link]) or (style (text (label face target) ...)).
;; Gopher may attach a passive grid as a fourth element. RUNS always returns plain, rendered text.
;; All symbolic tags have a closed vocabulary. Addresses are resolved before use.
(defun runs (block)
  (destructuring-bind (style text &optional link art) block
    (declare (ignore style art))
    (cond (link (list (list text :bold link))) ((stringp text) (list text)) (t text))))

(defun plain-text (doc)
  (with-output-to-string (out)
    (dolist (block (blocks doc))
      (dolist (run (runs block)) (write-string (if (stringp run) run (first run)) out))
      (terpri out))))

(defstruct request url kind lane validators pin identity (cancelled (list nil)) private)
(defstruct result (status :ok) data meta validators lifetime no-store mime)
(defclass backend () ())
;; Deliver on the UI thread only after the request passes cancellation.
(defclass reader-task (backend)
  ((work :initarg :work :reader task-work)
   (deliver :initarg :deliver :reader task-deliver)))
(defmethod print-object ((r request) stream)
  (print-unreadable-object (r stream :type t) (princ (if (request-private r) "private" (request-lane r)) stream)))
(defmethod print-object ((r result) stream)
  (print-unreadable-object (r stream :type t) (princ (result-status r) stream)))
(defclass gopher (backend) ())
(defclass feed (backend) ())
(defclass gemini (backend) ())
(defclass nomadnet (backend) ())
(defclass mock-smallweb-backend (backend)
  ((responses :initarg :responses :initform nil :reader responses)
   (calls :initform nil :accessor calls))
  (:documentation "Offline backend. Supply :RESPONSES as an alist from address to document or result."))

(define-protocol smallweb-backend-protocol
  "One bounded retrieval at a time. Decoders consume bytes or strings without I/O."
  (:generic sw-capabilities (backend) "List locally supported retrieval kinds without connecting.")
  (:generic sw-resolve (backend base reference) "Return the absolute address of a typed reference.")
  (:generic sw-fetch (backend request) "Fetch one transaction on a worker. Return a result or signal an error.")
  (:generic sw-decode (backend request response) "Decode a successful response into a page or batch of entries.")
  (:generic sw-cancel (backend request) "Invalidate a request and signal cooperative cancellation."))

(defmethod sw-fetch ((b reader-task) req)
  (make-result :data (funcall (task-work b) req)))
(defmethod sw-decode ((b reader-task) req response)
  (declare (ignore req)) (result-data response))

(defmethod sw-cancel ((b backend) req) (setf (car (request-cancelled req)) t))
(defmethod sw-capabilities ((b gopher)) '(:gopher))
(defmethod sw-capabilities ((b feed)) '(:rss :atom))
(defmethod sw-capabilities ((b mock-smallweb-backend)) '(:fixture))
(defmethod sw-fetch ((b mock-smallweb-backend) req)
  (push (request-url req) (calls b))
  (let ((x (cdr (assoc (request-url req) (responses b) :test #'equal))))
    (cond ((functionp x) (funcall x req))
          ((result-p x) (copy-result x))
          (x (make-result :data x))
          (t (error "No matching fixture.")))))
(defmethod sw-decode ((b mock-smallweb-backend) req response)
  (declare (ignore req)) (result-data response))

(defun utf8 (s) (sb-ext:string-to-octets s :external-format :utf-8))
(defun decode (bytes &optional (start 0) end)
  (sb-ext:octets-to-string bytes :start start :end end :external-format :utf-8))
(defun prefix (s text) (uiop:string-prefix-p s text))
(defun trim (text) (string-trim '(#\Space #\Tab #\Return #\Newline) text))
(defun split (s char) (uiop:split-string s :separator (list char)))
(defun cat (&rest strings) (apply #'concatenate 'string strings))
(defun crlf (s) (cat s (string #\Return) (string #\Newline)))
(defun required (test message) (unless test (error "~A" message)) test)
(defun root-path (relative)
  (merge-pathnames relative (or (generix.world:generation-root)
                                 (asdf:system-source-directory "generix/base"))))
