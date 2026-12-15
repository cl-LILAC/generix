;;;; Generix Workbench IDE: a Language Server Protocol client over stdio.
;;;;
;;;; Pure SBCL (sb-ext, sb-thread, sb-unix); the only Generix dependency is
;;;; GENERIX.JSON:PARSE-JSON. Load after lisp/package.lisp and lisp/json.lisp.
;;;;
;;;; How a host uses it
;;;;
;;;;   (start-lsp-server "clangd" nil :root-uri "/home/me/project")  => client
;;;;   (lsp-did-open client uri :c 1 text)
;;;;   (lsp-request-hover client uri line col :callback (lambda (hover error) ...))
;;;;   once per frame:  (lsp-poll-events client)
;;;;   at the end:      (stop-lsp-server client)
;;;;
;;;; Threads. Each client owns two threads. The reader parses what the server
;;;; sends; the writer does every write, so no call below ever waits on the
;;;; server's pipe. Neither thread runs host code: request callbacks, the
;;;; ON-DIAGNOSTICS function and the LSP-POLL-EVENTS handler all run on the
;;;; thread that calls LSP-POLL-EVENTS.
;;;;
;;;; What blocks. START-LSP-SERVER and every notification and callback request
;;;; return at once; messages sent while the server is still :STARTING are
;;;; queued and go out in order after the handshake. A request without a
;;;; :CALLBACK waits for its answer (bounded by :TIMEOUT-MS), as do
;;;; LSP-WAIT-READY and STOP-LSP-SERVER. LSP-POLL-EVENTS never waits and
;;;; allocates nothing when there is nothing to deliver.
;;;;
;;;; A session that ends should call STOP-ALL-LSP-SERVERS, so that no server
;;;; process outlives it.
;;;;
;;;; JSON values from the server are what PARSE-JSON makes of them: objects are
;;;; EQUAL hash tables with string keys, arrays are simple vectors, true is T,
;;;; false is :FALSE and null is NIL.

(defpackage #:generix.lsp
  (:use #:cl)
  (:export
   ;; JSON
   #:encode-json #:json-encode-error
   ;; Framing
   #:lsp-encode-frame #:lsp-read-frame #:lsp-frame-error #:*lsp-max-frame-octets*
   ;; URIs and columns
   #:lsp-file-uri #:lsp-uri-to-pathname #:lsp-utf16-column #:lsp-char-column
   ;; Server registry
   #:*lsp-server-registry* #:default-lsp-command-for-language #:lsp-server-available-p #:lsp-language-id
   ;; Lifecycle
   #:lsp-client #:lsp-client-p #:start-lsp-server #:stop-lsp-server #:stop-all-lsp-servers
   #:lsp-active-clients #:lsp-wait-ready #:lsp-server-state #:lsp-server-error
   #:lsp-server-capabilities #:lsp-server-pid #:lsp-server-exit-code
   #:lsp-client-root-uri #:lsp-client-language-id #:lsp-position-encoding
   ;; Documents
   #:lsp-did-open #:lsp-did-change #:lsp-did-save #:lsp-did-close
   ;; Requests
   #:*lsp-default-timeout-ms* #:lsp-request #:lsp-notify #:lsp-cancel-request
   #:lsp-pending-request-count
   #:lsp-request-hover #:lsp-request-definition #:lsp-request-completion
   #:lsp-request-document-symbols
   ;; Main loop
   #:lsp-poll-events #:lsp-diagnostics-for-uri))
(in-package #:generix.lsp)

;;; ---------------------------------------------------------------------------
;;; JSON encoder
;;; ---------------------------------------------------------------------------

(define-condition json-encode-error (error)
  ((value :initarg :value :reader json-encode-error-value)
   (reason :initarg :reason :initform "has no JSON form" :reader json-encode-error-reason))
  (:report (lambda (condition stream)
             (let ((*print-circle* t) (*print-length* 8) (*print-level* 3))
               (format stream "~S ~A." (json-encode-error-value condition)
                       (json-encode-error-reason condition)))))
  (:documentation "Signalled by ENCODE-JSON for a value that has no JSON form: a symbol
other than the ones it documents, a NaN or infinite float, a dotted or circular
list, a structure nested more than 128 levels deep, or an object key that is
neither a string nor a symbol."))

(defconstant +json-max-depth+ 128)

(defun json-reserved-symbol-p (value)
  (member value '(:false :null :true :empty-object)))

(defun json-plist-p (list)
  "True for a list of keyword and value pairs."
  (loop for tail = list then (cddr tail)
        while tail
        always (and (consp tail) (keywordp (car tail)) (not (json-reserved-symbol-p (car tail)))
                    (consp (cdr tail)) (listp (cddr tail)))))

(defun json-alist-p (list)
  "True for a list whose every element is a cons with a string or symbol key."
  (loop for tail = list then (cdr tail)
        while tail
        always (and (consp tail) (consp (car tail))
                    (let ((key (caar tail)))
                      (or (stringp key)
                          (and key (symbolp key) (not (eq key t)) (not (json-reserved-symbol-p key))))))))

(defun write-json-escape (character out)
  (case character
    (#\" (write-string "\\\"" out))
    (#\\ (write-string "\\\\" out))
    (#\Backspace (write-string "\\b" out))
    (#\Page (write-string "\\f" out))
    (#\Newline (write-string "\\n" out))
    (#\Return (write-string "\\r" out))
    (#\Tab (write-string "\\t" out))
    (otherwise (format out "\\u~4,'0X" (char-code character)))))

(defun json-escape-p (character)
  (let ((code (char-code character)))
    (or (< code 32) (= code 34) (= code 92) (= code 127) (<= #xD800 code #xDFFF))))

(defun write-json-string (string out)
  (write-char #\" out)
  (let ((start 0) (end (length string)))
    (loop for index from 0 below end
          for character = (char string index)
          when (json-escape-p character)
            do (write-string string out :start start :end index)
               (write-json-escape character out)
               (setf start (1+ index)))
    (write-string string out :start start :end end))
  (write-char #\" out))

(defun write-json-key (key out)
  "Write an object key. A symbol whose name has no lower-case letter is written in
camelCase: :TEXT-DOCUMENT becomes \"textDocument\"."
  (cond ((stringp key) (write-json-string key out))
        ((and key (symbolp key))
         (let ((name (symbol-name key)))
           (if (some #'lower-case-p name)
               (write-json-string name out)
               (let ((upper nil))
                 (write-char #\" out)
                 (loop for character across name
                       do (cond ((char= character #\-) (setf upper t))
                                (t (let ((c (if upper (char-upcase character) (char-downcase character))))
                                     (if (json-escape-p c) (write-json-escape c out) (write-char c out)))
                                   (setf upper nil))))
                 (write-char #\" out)))))
        (t (error 'json-encode-error :value key :reason "cannot be a JSON object key"))))

(defun write-json-number (number out)
  (etypecase number
    (integer (format out "~D" number))
    (ratio (write-json-number
            (handler-case (coerce number 'double-float)
              (error () (error 'json-encode-error :value number :reason "is too large for JSON")))
            out))
    (float
     (when (or (sb-ext:float-infinity-p number) (sb-ext:float-nan-p number))
       (error 'json-encode-error :value number :reason "is not a finite number"))
     (let ((*read-default-float-format* (if (typep number 'single-float) 'single-float 'double-float))
           (*print-readably* nil))
       (prin1 number out)))))

(defun write-json-value (value out depth)
  (when (> depth +json-max-depth+)
    (error 'json-encode-error :value value :reason "is nested too deeply (or is circular)"))
  (flet ((object (emit)
           ;; EMIT calls its argument once for each key and value.
           (let ((first t))
             (write-char #\{ out)
             (funcall emit (lambda (key item)
                             (if first (setf first nil) (write-char #\, out))
                             (write-json-key key out)
                             (write-char #\: out)
                             (write-json-value item out (1+ depth))))
             (write-char #\} out)))
         (array (sequence)
           (let ((first t))
             (write-char #\[ out)
             (map nil (lambda (item)
                        (if first (setf first nil) (write-char #\, out))
                        (write-json-value item out (1+ depth)))
                  sequence)
             (write-char #\] out))))
    (cond ((or (eq value t) (eq value :true)) (write-string "true" out))
          ((eq value :false) (write-string "false" out))
          ((or (null value) (eq value :null)) (write-string "null" out))
          ((eq value :empty-object) (write-string "{}" out))
          ((stringp value) (write-json-string value out))
          ((realp value) (write-json-number value out))
          ((hash-table-p value)
           (object (lambda (pair) (maphash pair value))))
          ((vectorp value) (array value))
          ((consp value)
           (cond ((not (ignore-errors (list-length value)))
                  (error 'json-encode-error :value value :reason "is a dotted or circular list"))
                 ((json-plist-p value)
                  (object (lambda (pair) (loop for (key item) on value by #'cddr do (funcall pair key item)))))
                 ((json-alist-p value)
                  (object (lambda (pair) (loop for (key . item) in value do (funcall pair key item)))))
                 (t (array value))))
          (t (error 'json-encode-error :value value)))))

(defun encode-json (object)
  "Return OBJECT as JSON text: a Lisp string with no insignificant white space,
ready to be sent as UTF-8.

  T, :TRUE          true
  :FALSE            false
  NIL, :NULL        null
  :EMPTY-OBJECT     {}
  integer           as written; a ratio or float becomes a JSON number
  string            a string, with \\\" \\\\ \\b \\f \\n \\r \\t and \\uXXXX for the other
                    control characters, DEL and unpaired surrogates; every other
                    character, λ and → included, is written as itself
  hash table        an object
  plist             an object: (:uri \"file:///a\" :version 1). The list must
                    start with a keyword and hold keyword and value pairs
  alist             an object: ((\"uri\" . \"file:///a\") (:version . 1)). Every
                    element must be a cons whose car is a string or a symbol
  vector            an array; #() is []
  any other list    an array

An object key is a string, used as it is, or a symbol. A symbol whose name has
no lower-case letter is written in camelCase, so :TEXT-DOCUMENT is the key
\"textDocument\"; any other symbol name is used as it is.

Lists are read as objects first. A list of keywords, or a list of lists that
each start with a string or symbol, is therefore an object: write such an array
as a vector. The empty list is null, never [] or {}.

This is the inverse of GENERIX.JSON:PARSE-JSON for everything that function
returns. Signals JSON-ENCODE-ERROR for anything else."
  (with-output-to-string (out)
    (write-json-value object out 0)))

;;; Reading parsed JSON without trusting its shape.

(defun jget (object key)
  "The value of KEY in a parsed JSON object, or NIL when OBJECT is not one."
  (and (hash-table-p object) (values (gethash key object))))

(defun jarray-p (value)
  (and (vectorp value) (not (stringp value))))

(defun jstring (value &optional default)
  (if (stringp value) value default))

(defun jint (value)
  (cond ((integerp value) value)
        ((realp value) (values (truncate value)))
        (t 0)))

;;; ---------------------------------------------------------------------------
;;; Framing: Content-Length: N CR LF CR LF, then N octets of UTF-8
;;; ---------------------------------------------------------------------------

(defvar *lsp-max-frame-octets* (* 64 1024 1024)
  "The largest message body, in octets, that LSP-READ-FRAME accepts. A larger
Content-Length is treated as a broken stream.")

(define-condition lsp-frame-error (error)
  ((reason :initarg :reason :reader lsp-frame-error-reason))
  (:report (lambda (condition stream)
             (format stream "Broken LSP frame: ~A." (lsp-frame-error-reason condition))))
  (:documentation "Signalled by LSP-READ-FRAME when the stream does not hold a well-formed
frame: a header without a colon, no usable Content-Length, a body larger than
*LSP-MAX-FRAME-OCTETS*, or the end of the stream in the middle of a frame."))

(defun frame-error (control &rest arguments)
  (error 'lsp-frame-error :reason (apply #'format nil control arguments)))

(defun utf-8-octets (string)
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun utf-8-string (octets)
  (sb-ext:octets-to-string octets :external-format (list :utf-8 :replacement (code-char #xFFFD))))

(defun lsp-encode-frame (body)
  "Return the string BODY as one LSP frame: a vector of octets holding the header
`Content-Length: N`, a blank line and the body in UTF-8. N counts the octets of
the encoded body, not its characters: \"λ→\" is 5."
  (let* ((payload (utf-8-octets body))
         (header (utf-8-octets (format nil "Content-Length: ~D~C~C~C~C" (length payload)
                                       #\Return #\Newline #\Return #\Newline)))
         (frame (make-array (+ (length header) (length payload)) :element-type '(unsigned-byte 8))))
    (replace frame header)
    (replace frame payload :start1 (length header))
    frame))

(defun read-header-line (stream)
  "One header line without its line end, or :EOF when the stream ends before it."
  (let ((line (make-string-output-stream)) (count 0))
    (loop
      (let ((octet (read-byte stream nil nil)))
        (cond ((null octet)
               (if (zerop count) (return :eof) (frame-error "the stream ended inside a header")))
              ((= octet 10)
               (return (string-right-trim '(#\Return) (get-output-stream-string line))))
              ((> (incf count) 1024) (frame-error "a header line is longer than 1024 octets"))
              (t (write-char (code-char octet) line)))))))

(defun lsp-read-frame (stream)
  "Read one LSP frame from the octet stream STREAM and return its body as a
string, or NIL when the stream ends cleanly before a frame starts. Waits until
the whole frame has arrived.

Header names are matched without regard to case and headers other than
Content-Length are skipped. Exactly Content-Length octets are read and decoded
as UTF-8; an invalid sequence becomes U+FFFD. Signals LSP-FRAME-ERROR for a
malformed or truncated frame."
  (let ((length nil) (first t))
    (loop
      (let ((line (read-header-line stream)))
        (cond ((eq line :eof)
               (if first (return-from lsp-read-frame nil) (frame-error "the stream ended inside the headers")))
              ((string= line "") (return))
              (t (let ((colon (position #\: line)))
                   (unless colon (frame-error "header ~S has no colon" line))
                   (when (string-equal "content-length" (string-trim " " (subseq line 0 colon)))
                     (setf length (handler-case (parse-integer line :start (1+ colon))
                                    (error () (frame-error "Content-Length is not a number in ~S" line))))))))
        (setf first nil)))
    (cond ((null length) (frame-error "no Content-Length header"))
          ((minusp length) (frame-error "negative Content-Length"))
          ((> length *lsp-max-frame-octets*) (frame-error "a body of ~D octets is too large" length)))
    (let* ((octets (make-array length :element-type '(unsigned-byte 8)))
           (got (read-sequence octets stream)))
      (unless (= got length)
        (frame-error "the stream ended after ~D of ~D body octets" got length))
      (utf-8-string octets))))

;;; ---------------------------------------------------------------------------
;;; File URIs and columns
;;; ---------------------------------------------------------------------------

(defun native-path-uri (path)
  "The file: URI of the absolute native file name PATH."
  (with-output-to-string (out)
    (write-string "file://" out)
    (loop for octet across (utf-8-octets path)
          do (if (or (<= 97 octet 122) (<= 65 octet 90) (<= 48 octet 57)
                     (member octet '(45 46 95 126 47)))
                 (write-char (code-char octet) out)
                 (format out "%~2,'0X" octet)))))

(defun uri-native-path (uri)
  "The native file name a file: URI names, or NIL for anything else."
  (when (and (stringp uri) (> (length uri) 5) (string-equal "file:" uri :end2 5))
    (let ((start (cond ((and (>= (length uri) 7) (string= "//" uri :start2 5 :end2 7))
                        (let ((slash (position #\/ uri :start 7)))
                          (and slash
                               (or (= slash 7) (string-equal "localhost" uri :start2 7 :end2 slash))
                               slash)))
                       ((char= (char uri 5) #\/) 5))))
      (when start
        (let* ((end (or (position-if (lambda (c) (or (char= c #\?) (char= c #\#))) uri :start start)
                        (length uri)))
               (octets (make-array (- end start) :element-type '(unsigned-byte 8)
                                                 :adjustable t :fill-pointer 0))
               (index start))
          (loop while (< index end)
                do (let* ((character (char uri index))
                          (high (and (char= character #\%) (< (+ index 2) end)
                                     (digit-char-p (char uri (+ index 1)) 16)))
                          (low (and high (digit-char-p (char uri (+ index 2)) 16))))
                     (cond (low (vector-push-extend (+ (* 16 high) low) octets) (incf index 3))
                           ((< (char-code character) 128)
                            (vector-push-extend (char-code character) octets) (incf index))
                           (t (loop for octet across (utf-8-octets (string character))
                                    do (vector-push-extend octet octets))
                              (incf index)))))
          (utf-8-string (coerce octets '(simple-array (unsigned-byte 8) (*)))))))))

(defun canonical-uri (uri)
  "URI with its percent escapes spelled the way LSP-FILE-URI spells them."
  (let ((path (uri-native-path uri)))
    (if path (native-path-uri path) uri)))

(defun lsp-file-uri (pathname)
  "Return the file: URI of PATHNAME, a pathname or a string holding a native file
name. A relative name is taken from the current directory. Every octet of the
UTF-8 name other than A-Z a-z 0-9 - . _ ~ and / is percent-escaped in upper
case, so \"/tmp/a b/λ.c\" becomes \"file:///tmp/a%20b/%CE%BB.c\". The file need
not exist, and symbolic links are not resolved."
  (let ((name (etypecase pathname
                (string pathname)
                (pathname (sb-ext:native-namestring pathname)))))
    (native-path-uri
     (if (and (plusp (length name)) (char= (char name 0) #\/))
         name
         (concatenate 'string (string-right-trim "/" (sb-unix:posix-getcwd)) "/" name)))))

(defun lsp-uri-to-pathname (uri)
  "Return the pathname that the file: URI names, or NIL when URI is not a string
holding a local file: URI (another scheme, or a host other than localhost).
Percent escapes in either case are decoded as UTF-8 and a query or fragment is
dropped. Use SB-EXT:NATIVE-NAMESTRING on the result for the file name."
  (let ((path (uri-native-path uri)))
    (and path (plusp (length path)) (sb-ext:parse-native-namestring path))))

(defun uri-string (uri)
  (etypecase uri
    (string uri)
    (pathname (lsp-file-uri uri))))

(defun lsp-utf16-column (line-text char-col)
  "Return the LSP column, in UTF-16 code units, of the character index CHAR-COL in
the string LINE-TEXT. Needed only when LSP-POSITION-ENCODING is :UTF-16 and the
line holds characters above U+FFFF, which count as two units."
  (let ((end (min char-col (length line-text))))
    (+ (loop for index from 0 below end
             sum (if (> (char-code (char line-text index)) #xFFFF) 2 1))
       (- char-col end))))

(defun lsp-char-column (line-text utf16-col)
  "Return the character index in the string LINE-TEXT of the LSP column
UTF16-COL counted in UTF-16 code units: the inverse of LSP-UTF16-COLUMN. A
column in the middle of a character above U+FFFF gives the index after it."
  (let ((units 0) (length (length line-text)))
    (dotimes (index length (+ length (max 0 (- utf16-col units))))
      (when (>= units utf16-col) (return index))
      (incf units (if (> (char-code (char line-text index)) #xFFFF) 2 1)))))

;;; ---------------------------------------------------------------------------
;;; Which server for which language
;;; ---------------------------------------------------------------------------

(defvar *lsp-server-registry*
  (list '(:c "c" ("clangd"))
        '(:cpp "cpp" ("clangd"))
        '(:objc "objective-c" ("clangd"))
        '(:rust "rust" ("rust-analyzer"))
        '(:python "python" ("pyright-langserver" "--stdio") ("basedpyright-langserver" "--stdio") ("pylsp"))
        '(:go "go" ("gopls"))
        '(:typescript "typescript" ("typescript-language-server" "--stdio"))
        '(:javascript "javascript" ("typescript-language-server" "--stdio"))
        '(:lua "lua" ("lua-language-server"))
        '(:zig "zig" ("zls"))
        '(:bash "shellscript" ("bash-language-server" "start"))
        '(:json "json" ("vscode-json-language-server" "--stdio"))
        '(:yaml "yaml" ("yaml-language-server" "--stdio"))
        '(:html "html" ("vscode-html-language-server" "--stdio"))
        '(:css "css" ("vscode-css-language-server" "--stdio"))
        '(:java "java" ("jdtls"))
        '(:haskell "haskell" ("haskell-language-server-wrapper" "--lsp"))
        '(:ocaml "ocaml" ("ocamllsp"))
        '(:markdown "markdown" ("marksman" "server"))
        '(:toml "toml" ("taplo" "lsp" "stdio")))
  "The language servers Generix knows how to start. Each entry is

  (LANGUAGE LANGUAGE-ID CANDIDATE...)

LANGUAGE is a keyword, LANGUAGE-ID the string the protocol uses for it in
textDocument/didOpen, and each CANDIDATE a list of a program name and its
arguments, in order of preference. Push or replace entries to teach
DEFAULT-LSP-COMMAND-FOR-LANGUAGE another language or another server.")

(defun registry-entry (language)
  (let ((name (cond ((stringp language) language)
                    ((and language (symbolp language)) (symbol-name language)))))
    (and name
         (find-if (lambda (entry)
                    (or (string-equal name (symbol-name (first entry)))
                        (string-equal name (second entry))))
                  *lsp-server-registry*))))

(defun executable-file-p (path)
  (multiple-value-bind (ok device inode mode) (sb-unix:unix-stat path)
    (declare (ignore device inode))
    (and ok (= (logand mode #o170000) #o100000) (logtest mode #o111))))

(defun lsp-server-available-p (command)
  "Return the full file name of the program COMMAND when it can be run, else NIL.
A name with a slash is checked as it is; any other name is looked for in each
directory of PATH. Only the file system is examined: nothing is executed, and
nothing is signalled, whatever COMMAND is."
  (ignore-errors
   (when (and (stringp command) (plusp (length command)))
     (if (find #\/ command)
         (and (executable-file-p command) command)
         (let ((path (or (sb-ext:posix-getenv "PATH") "")))
           (loop with start = 0
                 for colon = (position #\: path :start start)
                 for directory = (subseq path start colon)
                 for candidate = (concatenate 'string (if (string= directory "") "." directory) "/" command)
                 when (executable-file-p candidate) return candidate
                 while colon
                 do (setf start (1+ colon))))))))

(defun default-lsp-command-for-language (language)
  "Return the language server to start for LANGUAGE as three values: the program
name, the list of its arguments, and true when that program is installed.

LANGUAGE is a keyword such as :C, :CPP, :RUST or :PYTHON, or a string naming
the keyword or the protocol's language id; see *LSP-SERVER-REGISTRY*. :C and
:CPP give clangd, :RUST gives rust-analyzer, :PYTHON gives pyright-langserver
with --stdio. When a language has several candidates the first one found on
PATH is returned, and when none is installed the first candidate is returned
with a third value of NIL. An unknown language gives NIL, NIL, NIL. Nothing is
executed and nothing is signalled."
  (let ((entry (registry-entry language)))
    (if (null entry)
        (values nil nil nil)
        (let* ((candidates (cddr entry))
               (found (find-if (lambda (candidate) (lsp-server-available-p (first candidate))) candidates))
               (choice (or found (first candidates))))
          (values (first choice) (rest choice) (and found t))))))

(defun lsp-language-id (language)
  "Return the protocol's language id string for LANGUAGE: \"cpp\" for :CPP,
\"shellscript\" for :BASH. A keyword that *LSP-SERVER-REGISTRY* does not list
gives its name in lower case, a string is returned as it is, and NIL gives NIL."
  (let ((entry (registry-entry language)))
    (cond (entry (second entry))
          ((stringp language) language)
          ((and language (symbolp language)) (string-downcase (symbol-name language))))))

;;; ---------------------------------------------------------------------------
;;; The client
;;; ---------------------------------------------------------------------------

(defvar *lsp-default-timeout-ms* 5000
  "How long, in milliseconds, a request waits for its answer when it is given no
:TIMEOUT-MS. After that a waiting caller gets the error (:code :timeout ...) and
a callback is called with it from LSP-POLL-EVENTS.")

(defconstant +event-cap+ 4096
  "Queued notifications beyond this number are dropped until the host polls.")

(defstruct (lsp-client (:constructor %make-client) (:conc-name client-) (:copier nil) (:predicate nil))
  "One running language server and everything known about it: the child process,
its reader and writer threads, the requests still waiting for an answer, the
diagnostics it has published and the events not yet delivered. Made by
START-LSP-SERVER and ended by STOP-LSP-SERVER; read it with the LSP-SERVER-...
and LSP-CLIENT-... functions."
  (lock (sb-thread:make-mutex :name "LSP client") :read-only t)
  (cv (sb-thread:make-waitqueue :name "LSP answers") :read-only t)
  (out-cv (sb-thread:make-waitqueue :name "LSP outbox") :read-only t)
  (state :starting :type keyword)
  (error-detail nil)
  (stopping-p nil)
  (command "" :read-only t)
  (process nil)
  (pid nil)
  (exit-code nil)
  (reader nil)
  (writer nil)
  (root-uri nil)
  (language-id nil)
  (on-diagnostics nil)
  (capabilities nil)
  (position-encoding :utf-16 :type keyword)
  (next-id 0 :type fixnum)
  (pending (make-hash-table) :read-only t)                 ; id -> request
  (next-deadline most-positive-fixnum :type fixnum)        ; earliest callback request
  (diagnostics (make-hash-table :test 'equal) :read-only t) ; uri -> (list . version)
  (out-head nil)
  (out-tail nil)
  (event-head nil)
  (event-tail nil)
  (event-count 0 :type sb-ext:word)
  (dropped-events 0 :type fixnum))

(defmethod print-object ((client lsp-client) stream)
  (print-unreadable-object (client stream :type t :identity t)
    (format stream "~A ~S" (client-command client) (client-state client))))

(defstruct (request (:constructor make-request (id method callback transform internal waiter-p deadline)))
  id method callback transform internal waiter-p
  (deadline most-positive-fixnum :type fixnum)
  (done-p nil) (result nil) (error nil))

(defstruct (outgoing (:constructor make-outgoing (frame tag uri)))
  frame tag uri)

(defvar *clients* nil "Every client that has been started and not yet stopped.")
(defvar *clients-lock* (sb-thread:make-mutex :name "LSP clients"))

(declaim (inline now))
(defun now ()
  (the fixnum (get-internal-real-time)))

(defun ms-from-now (ms)
  (+ (now) (* (max 0 ms) (floor internal-time-units-per-second 1000))))

(defun seconds-until (deadline)
  (/ (- deadline (now)) (float internal-time-units-per-second 1d0)))

(defun lsp-client-p (object)
  "True when OBJECT is an LSP-CLIENT."
  (typep object 'lsp-client))

(defun lsp-server-state (client)
  "Return where CLIENT's server is in its life:

  :STARTING  the process was started and the initialize handshake is under way;
             anything sent now is queued
  :READY     the handshake is done
  :STOPPED   STOP-LSP-SERVER has finished
  :ERROR     the server could not be started, exited by itself, sent a broken
             frame or stopped reading; LSP-SERVER-ERROR says which

Does not wait and does not allocate."
  (client-state client))

(defun lsp-server-error (client)
  "Return a sentence saying why CLIENT's server is in the :ERROR state, or NIL
when it never was."
  (client-error-detail client))

(defun lsp-server-capabilities (client)
  "Return the capabilities object from the server's initialize answer, a hash
table with string keys such as \"hoverProvider\", or NIL before the handshake is
done."
  (client-capabilities client))

(defun lsp-server-pid (client)
  "Return the process id of CLIENT's server, or NIL when it could not be started."
  (client-pid client))

(defun lsp-server-exit-code (client)
  "Return the exit status of CLIENT's server once it has ended, or NIL while it
runs. A server that was killed gives the number of the signal."
  (client-exit-code client))

(defun lsp-client-root-uri (client)
  "Return the workspace root URI that CLIENT gave its server, or NIL."
  (client-root-uri client))

(defun lsp-client-language-id (client)
  "Return the language id CLIENT uses for LSP-DID-OPEN calls that give none."
  (client-language-id client))

(defun lsp-position-encoding (client)
  "Return how the server counts the columns it sends and expects: :UTF-32, where
a column is a character index, as in a Lisp string, or :UTF-16, where a
character above U+FFFF counts as two (see LSP-UTF16-COLUMN). The client asks
for :UTF-32; it is :UTF-16 until the handshake is done and for a server that
offers nothing else."
  (client-position-encoding client))

(defun lsp-pending-request-count (client)
  "Return how many requests CLIENT has sent that have neither been answered nor
timed out."
  (sb-thread:with-mutex ((client-lock client))
    (hash-table-count (client-pending client))))

(defun lsp-active-clients ()
  "Return a fresh list of every client that has been started and not yet stopped."
  (sb-thread:with-mutex (*clients-lock*)
    (copy-list *clients*)))

;;; Everything named ...-locked is called with the client's lock held.

(defun push-event-locked (client event)
  (let ((cell (list event)))
    (if (client-event-tail client)
        (setf (cdr (client-event-tail client)) cell)
        (setf (client-event-head client) cell))
    (setf (client-event-tail client) cell)
    (incf (client-event-count client))))

(defun push-droppable-event-locked (client event)
  (if (< (client-event-count client) +event-cap+)
      (push-event-locked client event)
      (incf (client-dropped-events client))))

(defun accepting-locked-p (client force)
  (and (member (client-state client) '(:starting :ready))
       (or force (not (client-stopping-p client)))))

(defun enqueue-locked (client frame tag uri &optional front)
  (let ((entry (make-outgoing frame tag uri))
        (tail (client-out-tail client)))
    (cond (front
           (push entry (client-out-head client))
           (unless tail (setf (client-out-tail client) (client-out-head client))))
          ;; A full-text change that has not gone out yet is replaced by a
          ;; newer one for the same document.
          ((and (eq tag :did-change) tail (eq (outgoing-tag (car tail)) :did-change)
                (equal uri (outgoing-uri (car tail))))
           (setf (car tail) entry))
          (t (let ((cell (list entry)))
               (if tail (setf (cdr tail) cell) (setf (client-out-head client) cell))
               (setf (client-out-tail client) cell)))))
  (sb-thread:condition-broadcast (client-out-cv client)))

(defun fail-pending-locked (client code message)
  (maphash (lambda (id request)
             (declare (ignore id))
             (setf (request-error request) (list :code code :message message)
                   (request-done-p request) t)
             (unless (request-waiter-p request)
               (push-event-locked client (list :response request))))
           (client-pending client))
  (clrhash (client-pending client))
  (setf (client-next-deadline client) most-positive-fixnum)
  (sb-thread:condition-broadcast (client-cv client)))

(defun kill-process (process signal)
  (when (and process (sb-ext:process-alive-p process))
    (ignore-errors (sb-ext:process-kill process signal))))

(defun wait-for-exit (process timeout-ms)
  "Wait until PROCESS has ended. Returns NIL when it still runs after TIMEOUT-MS."
  (let ((deadline (ms-from-now timeout-ms)))
    (loop (unless (sb-ext:process-alive-p process) (return t))
          (when (>= (now) deadline) (return nil))
          (sleep 0.005))))

(defun fail-client (client detail)
  "Move a running client to :ERROR, fail what it was waiting for and kill the server."
  (let ((process nil))
    (sb-thread:with-mutex ((client-lock client))
      (when (accepting-locked-p client nil)
        (setf (client-state client) :error
              (client-error-detail client) detail
              (client-out-head client) nil
              (client-out-tail client) nil
              process (client-process client))
        (fail-pending-locked client :server-error detail)
        (push-event-locked client (list :state :error detail))
        (sb-thread:condition-broadcast (client-out-cv client))))
    (kill-process process sb-unix:sigkill)))

;;; Sending

(defun message-frame (id method params)
  (lsp-encode-frame
   (encode-json `(("jsonrpc" . "2.0")
                  ,@(when id `(("id" . ,id)))
                  ("method" . ,method)
                  ,@(when params `(("params" . ,params)))))))

(defun send-notification (client method params &key tag uri force)
  (let ((frame (message-frame nil method params)))
    (sb-thread:with-mutex ((client-lock client))
      (when (accepting-locked-p client force)
        (enqueue-locked client frame tag uri)
        t))))

(defun await-request (client request)
  "Wait for REQUEST's answer or its deadline. Returns the result and the error."
  (let ((lock (client-lock client)) (timed-out nil) (result nil) (problem nil))
    (loop
      (let ((done nil))
        (unwind-protect
             (progn
               (sb-thread:grab-mutex lock)
               (cond ((request-done-p request)
                      (setf result (request-result request)
                            problem (request-error request)
                            done t))
                     ((< (now) (request-deadline request))
                      ;; SBCL condition-wait with :timeout returns NIL without holding LOCK;
                      ;; guard release via holding-mutex-p so unwinding never signals.
                      (sb-thread:condition-wait (client-cv client) lock
                                                :timeout (seconds-until (request-deadline request))))
                     (t (remhash (request-id request) (client-pending client))
                        (setf problem (list :code :timeout
                                            :message (format nil "No answer to ~A in time."
                                                             (request-method request)))
                              (request-error request) problem
                              (request-done-p request) t
                              timed-out t
                              done t))))
          (when (sb-thread:holding-mutex-p lock)
            (sb-thread:release-mutex lock)))
        (when done (return))))
    (when timed-out
      (send-notification client "$/cancelRequest" `(("id" . ,(request-id request))) :force t))
    (values result problem)))

(defun send-request (client method params &key callback timeout-ms transform internal tag force)
  "Send a request. With CALLBACK or INTERNAL, returns its id at once (NIL when the
server is not running); otherwise waits and returns the result and the error."
  (let* ((waiter-p (and (null callback) (null internal)))
         (id (sb-thread:with-mutex ((client-lock client)) (incf (client-next-id client))))
         (frame (message-frame id method params))
         (deadline (ms-from-now (or timeout-ms *lsp-default-timeout-ms*)))
         (request (make-request id method callback transform internal waiter-p deadline))
         (queued nil))
    (sb-thread:with-mutex ((client-lock client))
      (cond ((accepting-locked-p client force)
             (setf (gethash id (client-pending client)) request
                   queued t)
             (when (and (not waiter-p) (< deadline (client-next-deadline client)))
               (setf (client-next-deadline client) deadline))
             (enqueue-locked client frame tag nil))
            (t (setf (request-error request)
                     (list :code :not-running
                           :message (format nil "The language server is ~(~A~)."
                                            (if (client-stopping-p client) :stopping (client-state client))))
                     (request-done-p request) t)
               (unless waiter-p (push-event-locked client (list :response request))))))
    (cond ((not waiter-p) (and queued id))
          (queued (await-request client request))
          (t (values nil (request-error request))))))

;;; The writer thread

(defun next-outgoing-locked (client)
  (let ((head (client-out-head client)))
    (when (and head (or (eq (client-state client) :ready)
                        (eq (outgoing-tag (car head)) :initialize)))
      (setf (client-out-head client) (cdr head))
      (unless (cdr head) (setf (client-out-tail client) nil))
      (car head))))

(defun writer-main (client)
  (let ((stream (sb-ext:process-input (client-process client)))
        (lock (client-lock client)))
    (loop
      (let ((entry (sb-thread:with-mutex (lock)
                     (loop
                       (unless (member (client-state client) '(:starting :ready)) (return nil))
                       (let ((entry (next-outgoing-locked client)))
                         (when entry (return entry)))
                       (sb-thread:condition-wait (client-out-cv client) lock)))))
        (unless entry (return))
        (handler-case (progn (write-sequence (outgoing-frame entry) stream)
                             (finish-output stream))
          (error (problem)
            (fail-client client (format nil "The language server ~A stopped reading: ~A"
                                        (client-command client) problem))
            (return)))))))

;;; What the server says

(defun severity-keyword (severity)
  (case severity (1 :error) (2 :warning) (3 :info) (4 :hint) (t :error)))

(defun range-values (range)
  (let ((start (jget range "start")) (end (jget range "end")))
    (values (jint (jget start "line")) (jint (jget start "character"))
            (jint (jget end "line")) (jint (jget end "character")))))

(defun normalize-diagnostics (diagnostics)
  (when (jarray-p diagnostics)
    (loop for diagnostic across diagnostics
          when (hash-table-p diagnostic)
            collect (multiple-value-bind (line col end-line end-col) (range-values (jget diagnostic "range"))
                      (list :severity (severity-keyword (jget diagnostic "severity"))
                            :line line :col col :end-line end-line :end-col end-col
                            :message (jstring (jget diagnostic "message") "")
                            :source (jstring (jget diagnostic "source"))
                            :code (jget diagnostic "code"))))))

(defun markup-text (contents)
  "The text of a hover or documentation value, and :MARKDOWN or :PLAINTEXT."
  (cond ((stringp contents) (values contents :markdown))
        ((hash-table-p contents)
         (let ((value (jstring (jget contents "value") "")))
           (values value (if (equal (jget contents "kind") "markdown") :markdown :plaintext))))
        ((jarray-p contents)
         (let ((kind :plaintext) (parts nil))
           (loop for part across contents
                 do (multiple-value-bind (text part-kind) (markup-text part)
                      (when (plusp (length text))
                        (push text parts)
                        (when (eq part-kind :markdown) (setf kind :markdown)))))
           (values (format nil "~{~A~^~%~%~}" (nreverse parts)) kind)))
        (t (values "" :plaintext))))

(defun normalize-hover (result)
  (multiple-value-bind (text kind) (markup-text (jget result "contents"))
    (when (plusp (length text))
      (let ((range (jget result "range")))
        (if range
            (multiple-value-bind (line col end-line end-col) (range-values range)
              (list :text text :kind kind :line line :col col :end-line end-line :end-col end-col))
            (list :text text :kind kind :line nil :col nil :end-line nil :end-col nil))))))

(defun normalize-locations (result)
  (flet ((one (node)
           (let ((uri (or (jget node "uri") (jget node "targetUri")))
                 (range (or (jget node "range") (jget node "targetSelectionRange") (jget node "targetRange"))))
             (when (stringp uri)
               (multiple-value-bind (line col end-line end-col) (range-values range)
                 (list (list :uri uri :line line :col col :end-line end-line :end-col end-col)))))))
    (cond ((hash-table-p result) (one result))
          ((jarray-p result) (loop for node across result append (one node))))))

(defparameter *completion-kinds*
  #(nil :text :method :function :constructor :field :variable :class :interface :module :property
    :unit :value :enum :keyword :snippet :color :file :reference :folder :enum-member :constant
    :struct :event :operator :type-parameter))

(defparameter *symbol-kinds*
  #(nil :file :module :namespace :package :class :method :property :field :constructor :enum
    :interface :function :variable :constant :string :number :boolean :array :object :key :null
    :enum-member :struct :event :operator :type-parameter))

(defun kind-keyword (table kind)
  (and (integerp kind) (< 0 kind (length table)) (aref table kind)))

(defun normalize-completion (result)
  (let ((items (if (jarray-p result) result (jget result "items"))))
    (when (jarray-p items)
      (stable-sort
       (loop for item across items
             when (hash-table-p item)
               collect (let* ((label (jstring (jget item "label") ""))
                              (documentation (markup-text (jget item "documentation"))))
                         (list :label label
                               :kind (kind-keyword *completion-kinds* (jget item "kind"))
                               :detail (jstring (jget item "detail"))
                               :insert-text (or (jstring (jget (jget item "textEdit") "newText"))
                                                (jstring (jget item "insertText"))
                                                label)
                               :filter-text (jstring (jget item "filterText") label)
                               :sort-text (jstring (jget item "sortText") label)
                               :documentation (and (plusp (length documentation)) documentation)
                               :snippet-p (eql (jget item "insertTextFormat") 2))))
       #'string< :key (lambda (item) (getf item :sort-text))))))

(defun normalize-symbols (result)
  (let ((symbols nil))
    (labels ((walk (node depth container)
               (when (hash-table-p node)
                 (let* ((name (jstring (jget node "name") ""))
                        (range (or (jget (jget node "location") "range") (jget node "range")))
                        (selection (or (jget node "selectionRange") range)))
                   (multiple-value-bind (line col end-line end-col) (range-values range)
                     (multiple-value-bind (name-line name-col) (range-values selection)
                       (push (list :name name
                                   :kind (kind-keyword *symbol-kinds* (jget node "kind"))
                                   :detail (jstring (jget node "detail"))
                                   :container (or (jstring (jget node "containerName")) container)
                                   :depth depth
                                   :line line :col col :end-line end-line :end-col end-col
                                   :name-line name-line :name-col name-col)
                             symbols)))
                   (let ((children (jget node "children")))
                     (when (jarray-p children)
                       (loop for child across children do (walk child (1+ depth) name))))))))
      (when (jarray-p result)
        (loop for node across result do (walk node 0 nil))))
    (nreverse symbols)))

(defun complete-request (client request result problem)
  "Record the outcome of a request taken out of the pending table."
  (when (request-internal request)
    (funcall (request-internal request) client result problem))
  (sb-thread:with-mutex ((client-lock client))
    (unless (request-done-p request)
      (setf (request-result request) result
            (request-error request) problem
            (request-done-p request) t)
      (if (request-waiter-p request)
          (sb-thread:condition-broadcast (client-cv client))
          (push-event-locked client (list :response request))))))

(defun handle-response (client id message)
  (let ((request (sb-thread:with-mutex ((client-lock client))
                   (let ((request (gethash id (client-pending client))))
                     (when request
                       (remhash id (client-pending client))
                       (when (zerop (hash-table-count (client-pending client)))
                         (setf (client-next-deadline client) most-positive-fixnum)))
                     request))))
    (when request
      (let ((problem (jget message "error")))
        (if problem
            (complete-request client request nil
                              (list :code (jget problem "code")
                                    :message (jstring (jget problem "message") "")
                                    :data (jget problem "data")))
            (multiple-value-bind (result failure)
                (handler-case (let ((raw (jget message "result")))
                                (if (request-transform request)
                                    (funcall (request-transform request) raw)
                                    raw))
                  (error (condition)
                    (values nil (list :code :bad-result :message (princ-to-string condition)))))
              (complete-request client request result failure)))))))

(defun workspace-folders (client)
  (let ((root (client-root-uri client)))
    (when root
      (let* ((trimmed (string-right-trim "/" root))
             (slash (position #\/ trimmed :from-end t)))
        (vector `(("uri" . ,root) ("name" . ,(if slash (subseq trimmed (1+ slash)) trimmed))))))))

(defun handle-server-request (client id method params)
  "Answer a request from the server so that it does not wait for us."
  (multiple-value-bind (result code)
      (cond ((string= method "workspace/configuration")
             ;; No settings: one null for each item asked about.
             (let ((items (jget params "items")))
               (make-array (if (jarray-p items) (length items) 0) :initial-element nil)))
            ((member method '("client/registerCapability" "client/unregisterCapability"
                              "window/workDoneProgress/create" "window/showMessageRequest")
                     :test #'string=)
             nil)
            ((string= method "workspace/workspaceFolders") (workspace-folders client))
            ((string= method "workspace/applyEdit") '(("applied" . :false)))
            (t (values nil -32601)))
    (let ((frame (lsp-encode-frame
                  (encode-json
                   (if code
                       `(("jsonrpc" . "2.0") ("id" . ,id)
                         ("error" . (("code" . ,code)
                                     ("message" . ,(format nil "Generix does not handle ~A." method)))))
                       `(("jsonrpc" . "2.0") ("id" . ,id) ("result" . ,result)))))))
      (sb-thread:with-mutex ((client-lock client))
        (when (accepting-locked-p client t)
          (enqueue-locked client frame nil nil))
        (push-droppable-event-locked client (list :server-request method params))))))

(defun handle-notification (client method params)
  (if (string= method "textDocument/publishDiagnostics")
      (let ((uri (jget params "uri")))
        (when (stringp uri)
          (let ((uri (canonical-uri uri))
                (diagnostics (normalize-diagnostics (jget params "diagnostics")))
                (version (jget params "version")))
            (sb-thread:with-mutex ((client-lock client))
              (setf (gethash uri (client-diagnostics client)) (cons diagnostics version))
              (push-droppable-event-locked client (list :diagnostics uri diagnostics))))))
      (sb-thread:with-mutex ((client-lock client))
        (push-droppable-event-locked client (list :notification method params)))))

(defun handle-body (client body)
  (let ((message (generix.json:parse-json body)))
    (when (hash-table-p message)
      (let ((id (jget message "id"))
            (method (jget message "method")))
        (cond ((and (stringp method) id) (handle-server-request client id method (jget message "params")))
              ((stringp method) (handle-notification client method (jget message "params")))
              ((integerp id) (handle-response client id message)))))))

(defun reader-main (client)
  (let* ((process (client-process client))
         (stream (sb-ext:process-output process))
         (problem nil))
    (handler-case
        (loop for body = (lsp-read-frame stream)
              while body
              do (handler-case (handle-body client body)
                   (error (condition)
                     ;; One message we could not use. The stream itself is intact.
                     (sb-thread:with-mutex ((client-lock client))
                       (push-droppable-event-locked
                        client (list :protocol-error (princ-to-string condition) nil))))))
      (error (condition)
        (setf problem (or (ignore-errors (princ-to-string condition)) "The stream could not be read."))))
    (when (client-stopping-p client)
      ;; STOP-LSP-SERVER may be waiting for an answer that cannot come now.
      (sb-thread:with-mutex ((client-lock client))
        (fail-pending-locked client :stopped "The language server was stopped.")))
    (unless (client-stopping-p client)
      ;; The server went away, or what it sent cannot be followed any more.
      (if problem
          (kill-process process sb-unix:sigkill)
          (wait-for-exit process 1000))
      (fail-client client
                   (cond (problem (format nil "The language server ~A sent a broken message: ~A"
                                          (client-command client) problem))
                         ((sb-ext:process-alive-p process)
                          (format nil "The language server ~A closed its output." (client-command client)))
                         (t (format nil "The language server ~A exited with status ~A."
                                    (client-command client) (sb-ext:process-exit-code process)))))
      ;; Collect the dead process so that it does not stay behind as a zombie.
      (when (wait-for-exit process 2000)
        (setf (client-exit-code client) (sb-ext:process-exit-code process))))))

;;; Starting

(defun client-capabilities-json ()
  '(("general" . (("positionEncodings" . #("utf-32" "utf-16"))))
    ("textDocument"
     . (("synchronization" . (("dynamicRegistration" . :false) ("didSave" . t)))
        ("publishDiagnostics" . (("relatedInformation" . :false) ("versionSupport" . t)))
        ("hover" . (("contentFormat" . #("plaintext" "markdown"))))
        ("definition" . (("linkSupport" . t)))
        ("completion" . (("completionItem" . (("snippetSupport" . :false)
                                              ("documentationFormat" . #("plaintext" "markdown"))))
                         ("contextSupport" . t)))
        ("documentSymbol" . (("hierarchicalDocumentSymbolSupport" . t)))))
    ("workspace" . (("workspaceFolders" . t) ("configuration" . t)))
    ("window" . (("workDoneProgress" . :false)))))

(defun initialize-params (client options)
  (let* ((root (client-root-uri client))
         (path (uri-native-path root)))
    `(("processId" . ,(sb-unix:unix-getpid))
      ("clientInfo" . (("name" . "Generix Workbench") ("version" . "0.1")))
      ("rootUri" . ,root)
      ,@(when path `(("rootPath" . ,path)))
      ("workspaceFolders" . ,(workspace-folders client))
      ("capabilities" . ,(client-capabilities-json))
      ,@(when options `(("initializationOptions" . ,options)))
      ("trace" . "off"))))

(defun finish-initialize (client result problem)
  "Runs when the initialize request is answered or gives up."
  (cond (problem
         (fail-client client (format nil "The language server ~A did not initialize: ~A"
                                     (client-command client) (getf problem :message))))
        (t (let ((capabilities (jget result "capabilities"))
                 (frame (message-frame nil "initialized" :empty-object)))
             (sb-thread:with-mutex ((client-lock client))
               (when (eq (client-state client) :starting)
                 (setf (client-capabilities client) capabilities
                       (client-position-encoding client)
                       (let ((encoding (jget capabilities "positionEncoding")))
                         (cond ((equal encoding "utf-32") :utf-32)
                               ((equal encoding "utf-8") :utf-8)
                               (t :utf-16))))
                 ;; `initialized` goes out before anything queued meanwhile.
                 (enqueue-locked client frame nil nil t)
                 (setf (client-state client) :ready)
                 (push-event-locked client (list :state :ready nil))
                 (sb-thread:condition-broadcast (client-cv client))
                 (sb-thread:condition-broadcast (client-out-cv client))))))))

(defun root-uri-string (root)
  (flet ((scheme-p (string)
           (let ((colon (position #\: string)))
             (and colon (> colon 1)
                  (every (lambda (c) (or (alpha-char-p c) (find c "+-."))) (subseq string 0 colon)))))
         (trim (uri)
           (if (> (length uri) (length "file:///")) (string-right-trim "/" uri) uri)))
    (cond ((null root) nil)
          ((and (stringp root) (scheme-p root)) root)
          (t (trim (lsp-file-uri root))))))

(defun directory-path-p (path)
  (multiple-value-bind (ok device inode mode) (sb-unix:unix-stat path)
    (declare (ignore device inode))
    (and ok (= (logand mode #o170000) #o040000))))

(defun start-lsp-server (command args &key root-uri language-id on-diagnostics initialization-options
                                        error-output (startup-timeout-ms 30000))
  "Start the language server program COMMAND (looked up on PATH) with the list of
string arguments ARGS, begin the initialize handshake and return an LSP-CLIENT
at once, in the :STARTING state. Nothing waits for the server: documents and
requests may be sent straight away and go out, in order, once the server has
answered. LSP-WAIT-READY waits for that when a caller wants to.

  ROOT-URI   the workspace: a URI string, or a directory as a pathname or
             native file name. The server is started in that directory when
             it exists.
  LANGUAGE-ID  the language of this server's documents, as a keyword (:C,
             :RUST, see LSP-LANGUAGE-ID) or the protocol's string; the default
             for LSP-DID-OPEN.
  ON-DIAGNOSTICS  a function of a URI and a list of diagnostic plists (see
             LSP-DIAGNOSTICS-FOR-URI), called from LSP-POLL-EVENTS each time
             the server publishes diagnostics for a file.
  INITIALIZATION-OPTIONS  a value for ENCODE-JSON, passed to the server as it is.
  ERROR-OUTPUT  a file to which the server's standard error is appended. By
             default it is discarded.
  STARTUP-TIMEOUT-MS  how long the server may take to answer initialize before
             the client goes to :ERROR. The deadline is checked by
             LSP-POLL-EVENTS.

A program that cannot be started does not signal: the client comes back in the
:ERROR state and LSP-SERVER-ERROR says why. End every client with
STOP-LSP-SERVER."
  (check-type command string)
  (let* ((root (root-uri-string root-uri))
         (root-path (uri-native-path root))
         (client (%make-client :command command :root-uri root :language-id language-id
                               :on-diagnostics on-diagnostics))
         (process (handler-case
                      (sb-ext:run-program
                       command args :search t :wait nil :input :stream :output :stream
                                    :error (and error-output (sb-ext:native-namestring (pathname error-output)))
                                    :if-error-exists :append
                                    :directory (and root-path (directory-path-p root-path)
                                                    (sb-ext:parse-native-namestring
                                                     root-path nil *default-pathname-defaults*
                                                     :as-directory t)))
                    (error (condition)
                      (fail-client client (format nil "Could not start ~A: ~A" command condition))
                      nil))))
    (when process
      (setf (client-process client) process
            (client-pid client) (sb-ext:process-pid process)
            (client-reader client) (sb-thread:make-thread #'reader-main :arguments (list client)
                                                          :name (format nil "LSP reader ~A" command))
            (client-writer client) (sb-thread:make-thread #'writer-main :arguments (list client)
                                                          :name (format nil "LSP writer ~A" command)))
      (send-request client "initialize" (initialize-params client initialization-options)
                    :internal #'finish-initialize :tag :initialize :timeout-ms startup-timeout-ms))
    (sb-thread:with-mutex (*clients-lock*)
      (push client *clients*))
    client))

(defun lsp-wait-ready (client &optional (timeout-ms *lsp-default-timeout-ms*))
  "Wait until CLIENT's server has left the :STARTING state, for at most
TIMEOUT-MS milliseconds, and return its state: :READY when the handshake
succeeded, :STARTING when time ran out. Never needed, since messages sent
early are queued, and not for the UI thread."
  (let ((deadline (ms-from-now timeout-ms))
        (lock (client-lock client)))
    (loop
      (let ((result nil) (done nil))
        (unwind-protect
             (progn
               (sb-thread:grab-mutex lock)
               (if (or (not (eq (client-state client) :starting)) (<= deadline (now)))
                   (setf result (client-state client) done t)
                   ;; SBCL condition-wait with :timeout returns NIL without holding LOCK;
                   ;; release only when still owned so unwinding never signals.
                   (sb-thread:condition-wait (client-cv client) lock :timeout (seconds-until deadline))))
          (when (sb-thread:holding-mutex-p lock)
            (sb-thread:release-mutex lock)))
        (when done (return result))))))

;;; Stopping

(defun end-thread (thread timeout)
  (when (and thread (not (eq thread sb-thread:*current-thread*)))
    (sb-thread:join-thread thread :default nil :timeout timeout)
    (when (sb-thread:thread-alive-p thread)
      (ignore-errors (sb-thread:terminate-thread thread))
      (sb-thread:join-thread thread :default nil :timeout 1))))

(defun stop-lsp-server (client &key (timeout-ms 2000))
  "Stop CLIENT's server and release everything the client holds. Sends the
shutdown request, waits up to TIMEOUT-MS milliseconds for its answer, sends the
exit notification and waits up to TIMEOUT-MS for the process to end. A server
that is still running then, or that never finished starting, is sent SIGTERM
and, half a second later, SIGKILL. The dead process is collected, both threads
are joined and the streams are closed, so no process or thread is left behind.

Requests still waiting get the error (:code :stopped ...). Afterwards the state
is :STOPPED and everything sent to the client is refused. Returns the server's
exit status: 0 after an orderly shutdown. Safe to call again, and on a client
in the :ERROR state. It waits, so it is not for the UI thread while a server
is busy."
  (let ((process (client-process client)) (mine nil) (ready nil))
    (sb-thread:with-mutex ((client-lock client))
      (unless (or (client-stopping-p client) (eq (client-state client) :stopped))
        (setf (client-stopping-p client) t
              mine t
              ready (eq (client-state client) :ready))))
    (when mine
      (when process
        (when (and ready (sb-ext:process-alive-p process))
          (send-request client "shutdown" nil :timeout-ms timeout-ms :force t)
          (send-notification client "exit" nil :force t)
          (wait-for-exit process timeout-ms))
        (when (sb-ext:process-alive-p process)
          (kill-process process sb-unix:sigterm)
          (wait-for-exit process 500))
        (when (sb-ext:process-alive-p process)
          (kill-process process sb-unix:sigkill)
          (wait-for-exit process 2000)))
      (sb-thread:with-mutex ((client-lock client))
        (setf (client-state client) :stopped
              (client-out-head client) nil
              (client-out-tail client) nil)
        (fail-pending-locked client :stopped "The language server was stopped.")
        (push-event-locked client (list :state :stopped nil))
        (sb-thread:condition-broadcast (client-out-cv client)))
      (end-thread (client-writer client) 2)
      (end-thread (client-reader client) 3)
      (when process
        (ignore-errors (close (sb-ext:process-input process) :abort t))
        (ignore-errors (close (sb-ext:process-output process) :abort t))
        (ignore-errors (sb-ext:process-close process))
        (unless (sb-ext:process-alive-p process)
          (setf (client-exit-code client) (sb-ext:process-exit-code process))))
      (sb-thread:with-mutex (*clients-lock*)
        (setf *clients* (delete client *clients*))))
    (client-exit-code client)))

(defun stop-all-lsp-servers (&key (timeout-ms 2000))
  "Stop every client that is still active, as STOP-LSP-SERVER does, and return
how many there were. For the end of a session, so that no server outlives it."
  (let ((clients (lsp-active-clients)))
    (dolist (client clients (length clients))
      (stop-lsp-server client :timeout-ms timeout-ms))))

;;; ---------------------------------------------------------------------------
;;; Documents
;;; ---------------------------------------------------------------------------

(defun document-json (uri &optional version)
  `(("uri" . ,(uri-string uri)) ,@(when version `(("version" . ,version)))))

(defun lsp-did-open (client uri language-id version text)
  "Tell the server that the document URI is open with the string TEXT as its
content. LANGUAGE-ID is a keyword or the protocol's string (see
LSP-LANGUAGE-ID); NIL means the client's own language. VERSION is an integer
that grows with every change. URI is a string, or a pathname, which is
converted with LSP-FILE-URI.

Like every notification this returns at once: true when the message was queued,
NIL when the server is stopped or in error. The server answers with
diagnostics, which arrive through LSP-POLL-EVENTS."
  (check-type text string)
  (send-notification
   client "textDocument/didOpen"
   `(("textDocument" . (("uri" . ,(uri-string uri))
                        ("languageId" . ,(or (lsp-language-id (or language-id (client-language-id client)))
                                             "plaintext"))
                        ("version" . ,version)
                        ("text" . ,text))))))

(defun lsp-did-change (client uri version full-text)
  "Tell the server that the document URI now holds the string FULL-TEXT, as
VERSION. The whole text is sent, which every server accepts. When an earlier
change to the same document is still waiting to be written, this one takes its
place, so a slow server never makes changes pile up. Returns true when queued."
  (check-type full-text string)
  (let ((uri (uri-string uri)))
    (send-notification client "textDocument/didChange"
                       `(("textDocument" . ,(document-json uri version))
                         ("contentChanges" . ,(vector `(("text" . ,full-text)))))
                       :tag :did-change :uri uri)))

(defun lsp-did-save (client uri &optional text)
  "Tell the server that the document URI was saved. Pass the saved content as the
string TEXT for a server that asks for it. Returns true when queued."
  (send-notification client "textDocument/didSave"
                     `(("textDocument" . ,(document-json uri))
                       ,@(when text `(("text" . ,text))))))

(defun lsp-did-close (client uri)
  "Tell the server that the document URI is closed. Returns true when queued.
The diagnostics kept for it stay until the server withdraws them."
  (send-notification client "textDocument/didClose" `(("textDocument" . ,(document-json uri)))))

;;; ---------------------------------------------------------------------------
;;; Requests
;;; ---------------------------------------------------------------------------

(defun lsp-request (client method params &key callback timeout-ms)
  "Send the request METHOD, a string such as \"textDocument/references\", with
PARAMS, a value for ENCODE-JSON or NIL for none.

With CALLBACK, a function of two arguments, this returns the request's id at
once. The callback is called exactly once, from LSP-POLL-EVENTS, with the
result as parsed JSON and NIL, or with NIL and an error plist. With no server
running the id is NIL and the callback still gets its error.

Without CALLBACK this waits for the answer and returns the same two values. Do
not do that on the UI thread.

The error plist is (:code CODE :message STRING), with :data when the server
sent some. CODE is the server's own number, or :TIMEOUT when no answer came
within TIMEOUT-MS (default *LSP-DEFAULT-TIMEOUT-MS*; the server is then told to
cancel), :NOT-RUNNING, :STOPPED, :SERVER-ERROR when the server died, or
:BAD-RESULT."
  (send-request client method params :callback callback :timeout-ms timeout-ms))

(defun lsp-notify (client method params)
  "Send the notification METHOD with PARAMS, a value for ENCODE-JSON or NIL for
none. Returns true when it was queued, NIL when the server is not running."
  (send-notification client method params))

(defun lsp-cancel-request (client id)
  "Give up on the callback request ID, as returned by a request function. Its
callback will not be called and the server is told to cancel the work. Returns
true when the request was still waiting."
  (let ((request (sb-thread:with-mutex ((client-lock client))
                   (let ((request (gethash id (client-pending client))))
                     (when (and request (not (request-internal request)))
                       (remhash id (client-pending client))
                       (setf (request-done-p request) t)
                       (sb-thread:condition-broadcast (client-cv client))
                       request)))))
    (when request
      (setf (request-error request) (list :code :cancelled :message "The request was cancelled."))
      (send-notification client "$/cancelRequest" `(("id" . ,id)))
      t)))

(defun position-params (uri line col)
  `(("textDocument" . ,(document-json uri))
    ("position" . (("line" . ,line) ("character" . ,col)))))

(defun lsp-request-hover (client uri line col &key callback timeout-ms raw)
  "Ask what the server knows about the place LINE, COL (both from 0; see
LSP-POSITION-ENCODING for columns) of the document URI.

The result is NIL when there is nothing to show, or the plist

  (:text STRING :kind :plaintext-or-:markdown :line :col :end-line :end-col)

where the four positions give the extent of the thing described, or are NIL
when the server did not say. A hover made of several parts is joined with blank
lines. With RAW the server's JSON is passed through instead.

CALLBACK, TIMEOUT-MS, the return values and the error plist are those of
LSP-REQUEST: with a callback the id comes back at once and the callback runs in
LSP-POLL-EVENTS; without one the call waits and returns the result and error."
  (send-request client "textDocument/hover" (position-params uri line col)
                :callback callback :timeout-ms timeout-ms :transform (unless raw #'normalize-hover)))

(defun lsp-request-definition (client uri line col &key callback timeout-ms raw)
  "Ask where the thing at LINE, COL of the document URI is defined.

The result is a list, empty when the server knows no definition, of

  (:uri STRING :line :col :end-line :end-col)

whatever form the server answered in. With RAW the server's JSON is passed
through instead. CALLBACK, TIMEOUT-MS, the return values and the error plist
are those of LSP-REQUEST."
  (send-request client "textDocument/definition" (position-params uri line col)
                :callback callback :timeout-ms timeout-ms :transform (unless raw #'normalize-locations)))

(defun lsp-request-completion (client uri line col &key callback timeout-ms raw trigger-character)
  "Ask what could be typed at LINE, COL of the document URI. Pass the character
just typed as the one-character string TRIGGER-CHARACTER when it is one of the
server's trigger characters.

The result is a list of plists in the order the server wants them shown:

  (:label STRING :kind KEYWORD-OR-NIL :detail STRING-OR-NIL
   :insert-text STRING :filter-text STRING :sort-text STRING
   :documentation STRING-OR-NIL :snippet-p BOOLEAN)

:KIND is :FUNCTION, :VARIABLE, :KEYWORD and so on. :INSERT-TEXT is what to put
in the document and :FILTER-TEXT what to match against what the user typed.
With RAW the server's JSON is passed through instead, which also tells whether
the list is incomplete. CALLBACK, TIMEOUT-MS, the return values and the error
plist are those of LSP-REQUEST."
  (send-request client "textDocument/completion"
                `(,@(position-params uri line col)
                  ("context" . ,(if trigger-character
                                    `(("triggerKind" . 2) ("triggerCharacter" . ,trigger-character))
                                    '(("triggerKind" . 1)))))
                :callback callback :timeout-ms timeout-ms :transform (unless raw #'normalize-completion)))

(defun lsp-request-document-symbols (client uri &key callback timeout-ms raw)
  "Ask for the outline of the document URI.

The result is a flat list in document order, parents before their children:

  (:name STRING :kind KEYWORD-OR-NIL :detail STRING-OR-NIL :container STRING-OR-NIL
   :depth INTEGER :line :col :end-line :end-col :name-line :name-col)

:KIND is :FUNCTION, :CLASS, :METHOD and so on. :DEPTH is 0 at the top level and
:CONTAINER names the enclosing symbol. The first four positions span the whole
symbol; :NAME-LINE and :NAME-COL are where its name is, the place to jump to.
With RAW the server's JSON is passed through instead. CALLBACK, TIMEOUT-MS,
the return values and the error plist are those of LSP-REQUEST."
  (send-request client "textDocument/documentSymbol" `(("textDocument" . ,(document-json uri)))
                :callback callback :timeout-ms timeout-ms :transform (unless raw #'normalize-symbols)))

;;; ---------------------------------------------------------------------------
;;; The main loop's side
;;; ---------------------------------------------------------------------------

(defun lsp-diagnostics-for-uri (client uri)
  "Return the diagnostics the server last published for the document URI, as a
list of plists, and as a second value the document version they belong to when
the server gave one:

  (:severity :error-:warning-:info-or-:hint :line :col :end-line :end-col
   :message STRING :source STRING-OR-NIL :code NUMBER-STRING-OR-NIL)

Positions count from 0. NIL when the file is clean or nothing was published.
The list is shared: do not modify it. This reads a cache and never waits for
the server; given a URI made by LSP-FILE-URI it does not allocate."
  (let ((uri (uri-string uri))
        (table (client-diagnostics client))
        (lock (client-lock client)))
    (multiple-value-bind (entry found) (sb-thread:with-mutex (lock) (gethash uri table))
      (unless found
        (let ((canonical (canonical-uri uri)))
          (unless (string= canonical uri)
            (setf entry (sb-thread:with-mutex (lock) (values (gethash canonical table)))))))
      (values (car entry) (cdr entry)))))

(defun take-expired-locked (client time)
  "Remove and return the callback requests whose deadline has passed."
  (let ((expired nil) (next most-positive-fixnum))
    (maphash (lambda (id request)
               (unless (request-waiter-p request)
                 (cond ((<= (request-deadline request) time)
                        (remhash id (client-pending client))
                        (push request expired))
                       ((< (request-deadline request) next)
                        (setf next (request-deadline request))))))
             (client-pending client))
    (setf (client-next-deadline client) next)
    expired))

(defun deliver-event (client event handler)
  (flet ((call (function &rest arguments)
           (when function
             (handler-case (apply function arguments)
               (error (condition)
                 (warn "An LSP callback for ~A failed: ~A" (client-command client) condition))))))
    (destructuring-bind (kind &optional subject payload) event
      (case kind
        (:response
         (let ((request subject))
           (call (request-callback request) (request-result request) (request-error request))
           (if (request-error request)
               (call handler :request-error (request-method request) (request-error request))
               (call handler :response (request-method request) (request-result request)))))
        (:diagnostics
         (call (client-on-diagnostics client) subject payload)
         (call handler :diagnostics subject payload))
        (otherwise (call handler kind subject payload))))))

(defun drain-events (client handler)
  (let ((events nil) (expired nil) (count 0))
    ;; Without waiting: when the reader holds the lock, this frame delivers
    ;; nothing and the next one will.
    (sb-thread:with-mutex ((client-lock client) :wait-p nil)
      (setf events (client-event-head client)
            (client-event-head client) nil
            (client-event-tail client) nil
            (client-event-count client) 0)
      (let ((time (now)))
        (when (>= time (client-next-deadline client))
          (setf expired (take-expired-locked client time)))))
    (dolist (event events)
      (deliver-event client event handler)
      (incf count))
    (dolist (request expired)
      (let ((problem (list :code :timeout
                           :message (format nil "No answer to ~A in time." (request-method request)))))
        (setf (request-error request) problem
              (request-done-p request) t)
        (send-notification client "$/cancelRequest" `(("id" . ,(request-id request))) :force t)
        (when (request-internal request)
          (funcall (request-internal request) client nil problem))
        (deliver-event client (list :response request) handler)
        (incf count)))
    count))

(defun lsp-poll-events (client &optional handler)
  "Deliver everything CLIENT's server has produced since the last call and return
how many events that was. Call it once a frame from the main loop: it never
waits, not even for a lock, and when there is nothing to deliver it returns 0
without allocating.

Everything runs on the calling thread, in the order it arrived:

  an answered or timed-out request   its :CALLBACK, with the result and the error
  published diagnostics              the client's ON-DIAGNOSTICS, with the URI
                                     and the list

and then HANDLER, when given, is called with three arguments for every event:

  :RESPONSE        method   result
  :REQUEST-ERROR   method   error plist
  :DIAGNOSTICS     uri      list of diagnostic plists
  :NOTIFICATION    method   params       any other notification, such as
                                         window/logMessage or $/progress
  :SERVER-REQUEST  method   params       a request from the server, which has
                                         already been answered
  :STATE           state    detail       the server became :READY, :STOPPED
                                         or :ERROR
  :PROTOCOL-ERROR  message  NIL          one message could not be used

An error signalled by a callback is reported with WARN and the remaining events
are still delivered. Request timeouts and the startup timeout are noticed here.
A host that never polls loses notifications beyond a few thousand, never
answers or diagnostics."
  (declare (type lsp-client client))
  (if (and (zerop (client-event-count client))
           (let ((deadline (client-next-deadline client)))
             (or (= deadline most-positive-fixnum) (< (now) deadline))))
      0
      (drain-events client handler)))
