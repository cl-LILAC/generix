;;;; The Language Server Protocol client, alone:
;;;;
;;;;   sbcl --noinform --non-interactive --load tests/test-lsp-client.lisp
;;;;
;;;; Loads lisp/package.lisp, lisp/json.lisp and lisp/lsp-client.lisp from source
;;;; (each only when it is not loaded yet) and talks to tests/mock-lsp-server.py
;;;; over real pipes, so python3 must be on PATH.
;;;;
;;;; Set GENERIX_LSP_REAL_SERVERS=1 to also run a short session against clangd
;;;; when it is installed.
(in-package #:cl-user)

(defparameter *lsp-test-directory* (make-pathname :name nil :type nil :version nil :defaults *load-truename*))

(flet ((source (name) (merge-pathnames (concatenate 'string "../lisp/" name) *lsp-test-directory*)))
  (unless (find-package '#:generix.json)
    (load (source "package.lisp") :external-format :utf-8))
  (unless (fboundp (find-symbol "PARSE-JSON" '#:generix.json))
    (load (source "json.lisp") :external-format :utf-8))
  (unless (find-package '#:generix.lsp)
    (load (source "lsp-client.lisp") :external-format :utf-8)))
(load (merge-pathnames "test-helpers.lisp" *lsp-test-directory*))

(defpackage #:generix.lsp-test
  (:use #:cl #:generix.lsp #:generix.test-helpers))
(in-package #:generix.lsp-test)

(defparameter *mock* (sb-ext:native-namestring (merge-pathnames "mock-lsp-server.py" cl-user::*lsp-test-directory*)))
(defparameter *main-thread* sb-thread:*current-thread*)
(defvar *pids* nil "The process id of every server this run started.")

;;; The document every session opens. Each line is there for a reason; see the
;;; mock server for what the words make it answer.
(defparameter *lines*
  '("λ → lambda arrow"                  ; 0
    "marked plain nothing"              ; 1
    "one many link"                     ; 2
    "list array"                        ; 3
    "😀 emoji after TODO"                ; 4
    "int ERROR here BARE"))             ; 5
(defparameter *doc* (format nil "~{~A~^~%~}" *lines*))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun jref (object &rest keys)
  "Follow string keys and vector indices into parsed JSON."
  (dolist (key keys object)
    (setf object (cond ((and (stringp key) (hash-table-p object)) (gethash key object))
                       ((and (integerp key) (vectorp object) (< key (length object))) (aref object key))
                       (t nil)))))

(defun json-equal (a b)
  (cond ((and (hash-table-p a) (hash-table-p b))
         (and (= (hash-table-count a) (hash-table-count b))
              (loop for key being the hash-keys of a using (hash-value value)
                    always (multiple-value-bind (other found) (gethash key b)
                             (and found (json-equal value other))))))
        ((and (stringp a) (stringp b)) (string= a b))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b)) (every #'json-equal a b)))
        ((and (realp a) (realp b)) (= a b))
        (t (eql a b))))

(defun round-trip (value)
  (generix.json:parse-json (encode-json value)))

(defun elapsed-ms (since)
  (/ (- (get-internal-real-time) since) (/ internal-time-units-per-second 1000)))

(defun poll-until (client predicate &key (timeout 5) handler)
  "Poll CLIENT until PREDICATE is true. Returns NIL after TIMEOUT seconds."
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (loop (lsp-poll-events client handler)
          (when (funcall predicate) (return t))
          (when (> (get-internal-real-time) deadline) (return nil))
          (sleep 0.002))))

(defun wait-until (predicate &key (timeout 5))
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (loop (when (funcall predicate) (return t))
          (when (> (get-internal-real-time) deadline) (return nil))
          (sleep 0.005))))

(defun start-mock (mock-arguments &rest keys)
  (let ((client (apply #'start-lsp-server "python3" (cons *mock* mock-arguments) keys)))
    (when (lsp-server-pid client) (push (lsp-server-pid client) *pids*))
    client))

(defun mock-stats (client)
  (lsp-request client "mock/stats" nil))

(defun process-exists-p (pid)
  "True while PID is running or is a zombie nobody has collected."
  (and pid (sb-unix:unix-stat (format nil "/proc/~D" pid)) t))

(defun child-processes ()
  "The process ids whose parent is this process, zombies included."
  (let ((self (sb-posix:getpid)) (children nil) (dir (sb-posix:opendir "/proc")))
    (unwind-protect
         (loop for entry = (sb-posix:readdir dir)
               until (sb-alien:null-alien entry)
               do (let ((name (sb-posix:dirent-name entry)))
                    (when (every #'digit-char-p name)
                      (ignore-errors
                       (with-open-file (in (format nil "/proc/~A/stat" name))
                         (let* ((line (read-line in))
                                (fields (subseq line (+ 2 (position #\) line :from-end t))))
                                (parent (parse-integer fields :start (1+ (position #\Space fields))
                                                              :junk-allowed t)))
                           (when (eql parent self) (push (parse-integer name) children))))))))
      (sb-posix:closedir dir))
    children))

(defun bytes-consed-by (thunk)
  (let ((before (sb-ext:get-bytes-consed)))
    (funcall thunk)
    (- (sb-ext:get-bytes-consed) before)))

(defun write-octets (path octets)
  (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (write-sequence octets out))
  path)

(defun read-frames (path)
  "Every frame in the file PATH, in order."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (loop for body = (lsp-read-frame in) while body collect body)))

(defun frame-error-p (path)
  (handler-case (progn (read-frames path) nil)
    (lsp-frame-error () t)))

(defun octets (&rest parts)
  "PARTS, strings as UTF-8 and vectors as they are, in one octet vector."
  (apply #'concatenate '(vector (unsigned-byte 8))
         (mapcar (lambda (part)
                   (if (stringp part) (sb-ext:string-to-octets part :external-format :utf-8) part))
                 parts)))

(defparameter *crlf* (coerce '(#\Return #\Newline) 'string))

(defun encode-error-p (value)
  (handler-case (progn (encode-json value) nil)
    (json-encode-error () t)))

(defun write-file (path text &optional (mode #o644))
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  (sb-posix:chmod (sb-ext:native-namestring path) mode)
  path)

;;; ---------------------------------------------------------------------------
;;; Suites
;;; ---------------------------------------------------------------------------

(defun check-json-encoder ()
  (run-check "Literals: T, :FALSE, NIL and :NULL"
    (equal '("true" "true" "false" "null" "null" "{}" "[]")
           (mapcar #'encode-json (list t :true :false nil :null :empty-object #()))))
  (run-check "Integers, bignums, ratios and floats are JSON numbers"
    (equal '("42" "-7" "1000000000000000000000000000000" "1.5" "-0.5" "0.1" "1.0e10" "0.25" "0.0")
           (mapcar #'encode-json (list 42 -7 (expt 10 30) 1.5d0 -0.5d0 0.1f0 1d10 1/4 0f0))))
  (run-check "Quotes, backslashes and the named control characters are escaped"
    (string= "\"a\\\"b\\\\c\\n\\r\\t\\b\\f\""
             (encode-json (coerce (list #\a #\" #\b #\\ #\c #\Newline #\Return #\Tab #\Backspace #\Page)
                                  'string))))
  (run-check "Other control characters, DEL and lone surrogates become \\uXXXX"
    (string= "\"\\u0001\\u001F\\u007F\\uD800\""
             (encode-json (coerce (list (code-char 1) (code-char 31) (code-char 127) (code-char #xD800))
                                  'string))))
  (run-check "λ, → and a character above U+FFFF are written as themselves"
    (string= "\"λ → 😀\"" (encode-json "λ → 😀")))
  (run-check "The UTF-8 form of \"λ→\" in quotes is 7 octets, not 4"
    (= 7 (length (sb-ext:string-to-octets (encode-json "λ→") :external-format :utf-8))))
  (run-check "A plist is an object with camelCase keys"
    (string= "{\"textDocument\":{\"uri\":\"u\",\"version\":3},\"isIncomplete\":false}"
             (encode-json '(:text-document (:uri "u" :version 3) :is-incomplete :false))))
  (run-check "An alist is an object; string and symbol keys mix"
    (string= "{\"a\":1,\"lineCount\":2,\"c\":null,\"d\":false,\"e\":[1,2]}"
             (encode-json '(("a" . 1) (:line-count . 2) ("c" . nil) ("d" . :false) ("e" 1 2)))))
  (run-check "A symbol with lower-case letters is used as it is"
    (string= "{\"textDocument\":1}" (encode-json '((|textDocument| . 1)))))
  (run-check "A hash table is an object"
    (let ((table (make-hash-table :test 'equal)))
      (setf (gethash "k" table) #(1 "two" nil))
      (string= "{\"k\":[1,\"two\",null]}" (encode-json table))))
  (run-check "Vectors and plain lists are arrays"
    (equal '("[1,\"a\",null]" "[1,2,3]" "[\"a\",\"b\"]" "[false,null]" "[{\"a\":1},{\"b\":2}]" "[[1],[2]]")
           (mapcar #'encode-json
                   (list #(1 "a" nil) '(1 2 3) '("a" "b") '(:false :null) #((:a 1) (:b 2)) '((1) (2))))))
  (run-check "A key is escaped like any string"
    (string= "{\"a\\\"b\":1}" (encode-json '(("a\"b" . 1)))))
  (run-check "What has no JSON form signals JSON-ENCODE-ERROR"
    (and (encode-error-p 'foo) (encode-error-p #\a) (encode-error-p '(1 . 2)) (encode-error-p #c(1 2))
         (encode-error-p sb-ext:double-float-positive-infinity)
         (encode-error-p (list 1 'foo))))
  (run-check "A circular list or vector is refused, not followed for ever"
    (let ((list (list :a 1)) (vector (make-array 1)))
      (setf (cddr list) list
            (aref vector 0) vector)
      (and (encode-error-p list) (encode-error-p vector)
           (stringp (handler-case (encode-json list) (json-encode-error (c) (princ-to-string c)))))))
  (run-check "PARSE-JSON reads back what ENCODE-JSON wrote"
    (let* ((value `(("text" . ,(format nil "λ → \"q\" back\\slash~%line	tab 😀 ~C" (code-char 1)))
                    ("n" . 42) ("neg" . -7) ("float" . 1.5d0) ("big" . ,(expt 2 70))
                    ("yes" . t) ("no" . :false) ("nothing" . nil)
                    ("list" . #(1 "two" #(3) (:deep (:deeper "→"))))
                    ("empty" . :empty-object)))
           (parsed (round-trip value)))
      (and (string= (cdr (first value)) (jref parsed "text"))
           (eql 42 (jref parsed "n")) (eql -7 (jref parsed "neg")) (= 1.5d0 (jref parsed "float"))
           (= (expt 2 70) (jref parsed "big"))
           (eq t (jref parsed "yes")) (eq :false (jref parsed "no")) (null (jref parsed "nothing"))
           (string= "→" (jref parsed "list" 3 "deep" "deeper"))
           (zerop (hash-table-count (jref parsed "empty")))
           ;; and once more through both
           (json-equal parsed (round-trip parsed))))))

(defun check-framing (dir)
  (let ((path (merge-pathnames "frames.bin" dir))
        (body "{\"a\":\"λ→\"}"))
    (run-check "Content-Length counts UTF-8 octets: 13 for a body of 10 characters"
      (let* ((frame (lsp-encode-frame body))
             (text (sb-ext:octets-to-string frame :external-format :latin-1))
             (header (concatenate 'string "Content-Length: 13" *crlf* *crlf*)))
        (and (= 10 (length body))
             (typep frame '(simple-array (unsigned-byte 8) (*)))
             (= (length frame) (+ (length header) 13))
             (string= header text :end2 (length header))
             (equalp (subseq frame (length header)) (sb-ext:string-to-octets body :external-format :utf-8)))))
    (run-check "Frames written back to back are read one at a time, then NIL at the end"
      (progn (write-octets path (octets (lsp-encode-frame body) (lsp-encode-frame "{}")
                                        (lsp-encode-frame "[\"→ λ 😀\"]")))
             (equal (list body "{}" "[\"→ λ 😀\"]") (read-frames path))))
    (run-check "Header names ignore case and other headers are skipped"
      (progn (write-octets path (octets "Content-Type: application/vscode-jsonrpc; charset=utf-8" *crlf*
                                        "content-length:   7  " *crlf* *crlf* "\"λ→\""
                                        ;; 7 octets were read, not 4 characters: the next frame lines up
                                        (lsp-encode-frame "1")))
             (equal '("\"λ→\"" "1") (read-frames path))))
    (run-check "An empty stream is a clean end"
      (progn (write-octets path (octets)) (null (read-frames path))))
    (run-check "A body cut short is an LSP-FRAME-ERROR"
      (progn (write-octets path (octets "Content-Length: 10" *crlf* *crlf* "{\"a\"")) (frame-error-p path)))
    (run-check "A stream that ends inside the headers is an LSP-FRAME-ERROR"
      (and (progn (write-octets path (octets "Content-Length: 2" *crlf*)) (frame-error-p path))
           (progn (write-octets path (octets "Content-Len")) (frame-error-p path))))
    (run-check "No Content-Length, or one that is not a number, is an LSP-FRAME-ERROR"
      (and (progn (write-octets path (octets "Content-Type: x" *crlf* *crlf* "{}")) (frame-error-p path))
           (progn (write-octets path (octets "Content-Length: nope" *crlf* *crlf* "{}")) (frame-error-p path))
           (progn (write-octets path (octets "Content-Length: -1" *crlf* *crlf* "{}")) (frame-error-p path))
           (progn (write-octets path (octets "no colon here" *crlf* *crlf*)) (frame-error-p path))))
    (run-check "A body over *LSP-MAX-FRAME-OCTETS* is refused before it is read"
      (progn (write-octets path (lsp-encode-frame "\"0123456789\""))
             (and (let ((*lsp-max-frame-octets* 4)) (frame-error-p path))
                  (not (frame-error-p path)))))
    (run-check "Invalid UTF-8 in a body becomes U+FFFD"
      (progn (write-octets path (octets "Content-Length: 3" *crlf* *crlf* (vector 34 255 34)))
             (equal (list (coerce (list #\" (code-char #xFFFD) #\") 'string)) (read-frames path))))))

(defun check-uris ()
  (run-check "A file URI escapes spaces, #, % and every octet of λ and →"
    (string= "file:///tmp/a%20b/%CE%BB%E2%86%92%231%25.c" (lsp-file-uri "/tmp/a b/λ→#1%.c")))
  (run-check "Unreserved characters stay as they are"
    (string= "file:///home/me/My-File_1.2~x.rs" (lsp-file-uri "/home/me/My-File_1.2~x.rs")))
  (run-check "A pathname gives the same URI as its native name"
    (string= (lsp-file-uri "/tmp/dir/main.c") (lsp-file-uri #p"/tmp/dir/main.c")))
  (run-check "A relative name is taken from the current directory"
    (string= (lsp-file-uri (concatenate 'string (string-right-trim "/" (sb-posix:getcwd)) "/rel λ.c"))
             (lsp-file-uri "rel λ.c")))
  (run-check "A URI comes back as the pathname it was made from"
    (every (lambda (name)
             (let ((pathname (lsp-uri-to-pathname (lsp-file-uri name))))
               (and (pathnamep pathname) (string= name (sb-ext:native-namestring pathname)))))
           '("/tmp/a b/λ→#1%.c" "/x/[brackets]*?.c" "/plain/main.c" "/tmp/😀/q.py")))
  (run-check "Lower-case escapes, a localhost host and file:/ are all read"
    (and (string= "/tmp/λ.c" (sb-ext:native-namestring (lsp-uri-to-pathname "file:///tmp/%ce%bb.c")))
         (string= "/tmp/a.c" (sb-ext:native-namestring (lsp-uri-to-pathname "file://localhost/tmp/a.c")))
         (string= "/tmp/a.c" (sb-ext:native-namestring (lsp-uri-to-pathname "FILE:/tmp/a.c")))
         (string= "/tmp/a.c" (sb-ext:native-namestring (lsp-uri-to-pathname "file:///tmp/a.c#L10")))
         (string= "/tmp/λ.c" (sb-ext:native-namestring (lsp-uri-to-pathname "file:///tmp/λ.c")))))
  (run-check "Anything that is not a local file URI gives NIL"
    (every (lambda (uri) (null (lsp-uri-to-pathname uri)))
           (list "https://example.org/a.c" "untitled:Untitled-1" "file://otherhost/tmp/a.c" "" "file:" nil 42)))
  (run-check "UTF-16 columns count a character above U+FFFF twice"
    (and (equal '(0 1 3 4 6) (loop for col in '(0 1 2 3 5) collect (lsp-utf16-column "a😀b" col)))
         (equal '(0 1 2 2 3 5) (loop for col in '(0 1 2 3 4 6) collect (lsp-char-column "a😀b" col)))
         (= 3 (lsp-utf16-column "λ→x" 3))
         (loop for col from 0 to 12
               always (= col (lsp-char-column "😀 emoji 😀" (lsp-utf16-column "😀 emoji 😀" col)))))))

(defun check-registry (dir)
  (run-check "The built-in choices: clangd, rust-analyzer, pyright-langserver --stdio"
    (and (string= "clangd" (default-lsp-command-for-language :c))
         (string= "clangd" (default-lsp-command-for-language :cpp))
         (string= "rust-analyzer" (default-lsp-command-for-language :rust))
         (null (nth-value 1 (default-lsp-command-for-language :rust)))
         (string= "gopls" (default-lsp-command-for-language :go))
         (string= "clangd" (default-lsp-command-for-language "CPP"))
         (string= "clangd" (default-lsp-command-for-language "objective-c"))))
  (run-check "An unknown language, or no language at all, gives three NILs and no error"
    (every (lambda (language)
             (equal '(nil nil nil) (multiple-value-list (default-lsp-command-for-language language))))
           (list :klingon "klingon" nil 42 "" #p"/tmp")))
  (run-check "Language ids"
    (equal '("c" "cpp" "rust" "python" "shellscript" "objective-c" "fortran" "Custom" nil)
           (mapcar #'lsp-language-id (list :c :cpp :rust :python :bash :objc :fortran "Custom" nil))))
  (run-check "Probing never signals, whatever it is given"
    (every (lambda (command) (null (lsp-server-available-p command)))
           (list "generix-no-such-language-server" "" nil 42 :clangd "/no/such/dir/clangd" "/tmp" #p"/bin/sh")))
  (run-check "A program given with its directory is checked where it is"
    (equal "/bin/sh" (lsp-server-available-p "/bin/sh")))
  ;; A private PATH: pylsp can be run, clangd is a plain file, zls is a directory.
  (let* ((bin (ensure-directories-exist (merge-pathnames "bin/" dir)))
         (bin-name (string-right-trim "/" (sb-ext:native-namestring bin)))
         (path (sb-posix:getenv "PATH")))
    (write-file (merge-pathnames "pylsp" bin) "#!/bin/sh" #o755)
    (write-file (merge-pathnames "clangd" bin) "not a program" #o644)
    (ensure-directories-exist (merge-pathnames "zls/" bin))
    (unwind-protect
         (progn
           (sb-posix:setenv "PATH" (concatenate 'string "/no/such/dir::" bin-name) 1)
           (run-check "Only a file that can be executed counts as installed"
             (and (equal (concatenate 'string bin-name "/pylsp") (lsp-server-available-p "pylsp"))
                  (null (lsp-server-available-p "clangd"))
                  (null (lsp-server-available-p "zls"))
                  (null (lsp-server-available-p "python3"))))
           (run-check "The first installed candidate is chosen: pylsp when pyright is missing"
             (equal '("pylsp" nil t) (multiple-value-list (default-lsp-command-for-language :python))))
           (run-check "With nothing installed the first candidate comes back marked as missing"
             (and (equal '("clangd" nil nil) (multiple-value-list (default-lsp-command-for-language :c)))
                  (equal '("rust-analyzer" nil nil)
                         (multiple-value-list (default-lsp-command-for-language :rust)))))
           (write-file (merge-pathnames "pyright-langserver" bin) "#!/bin/sh" #o755)
           (run-check "pyright-langserver wins over pylsp once it is installed"
             (equal '("pyright-langserver" ("--stdio") t)
                    (multiple-value-list (default-lsp-command-for-language :python))))
           (run-check "The registry can be taught another language"
             (let ((*lsp-server-registry* (cons '(:klingon "tlh" ("pylsp" "--tlh")) *lsp-server-registry*)))
               (and (equal '("pylsp" ("--tlh") t)
                           (multiple-value-list (default-lsp-command-for-language :klingon)))
                    (string= "tlh" (lsp-language-id :klingon)))))
           (sb-posix:setenv "PATH" "" 1)
           (run-check "An empty PATH finds nothing and signals nothing"
             (null (lsp-server-available-p "pylsp"))))
      (sb-posix:setenv "PATH" path 1))))

(defun check-queued-start (dir)
  "A server that takes its time to answer initialize."
  (let* ((uri (lsp-file-uri (merge-pathnames "slow.c" dir)))
         (hovers nil)
         (client (start-mock '("--init-delay-ms" "600") :root-uri dir :language-id :c)))
    (unwind-protect
         (progn
           (run-check "START-LSP-SERVER returns while the handshake is still under way"
             (and (lsp-client-p client) (eq :starting (lsp-server-state client))
                  (integerp (lsp-server-pid client)) (null (lsp-server-capabilities client))))
           (run-check "Documents and requests sent while :STARTING are accepted"
             (and (lsp-did-open client uri nil 1 "first")
                  (lsp-did-change client uri 2 "TODO two")
                  (lsp-did-change client uri 3 "TODO three")
                  (lsp-did-change client uri 4 "TODO four")
                  (integerp (lsp-request-hover client uri 0 0
                                               :callback (lambda (hover problem) (push (list hover problem) hovers))))
                  (lsp-did-change client uri 5 *doc*)))
           (run-check "Polling meanwhile delivers nothing and the server is still :STARTING"
             (and (zerop (lsp-poll-events client)) (eq :starting (lsp-server-state client))))
           (run-check "LSP-WAIT-READY gives up after its time and reports :STARTING"
             (eq :starting (lsp-wait-ready client 20)))
           (run-check "LSP-WAIT-READY returns :READY once the server has answered"
             (eq :ready (lsp-wait-ready client 10000)))
           (let ((stats (mock-stats client)))
             (run-check "Nothing reached the server before initialize was answered"
               (and (hash-table-p stats) (zerop (length (jref stats "violations")))
                    (eq t (jref stats "initialized"))))
             (run-check "The queued document arrived, with the client's language id"
               (and (eql 1 (jref stats "didOpen")) (equal "c" (jref stats "lastLanguageId"))))
             (run-check "Three unsent changes in a row became one; the change after the request was kept"
               (and (eql 2 (jref stats "didChange")) (eql 5 (jref stats "lastChangeVersion")))))
           (run-check "The request queued before the handshake is answered through polling"
             (and (poll-until client (lambda () hovers))
                  (equal "hover: TODO @0:0" (getf (first (first hovers)) :text))
                  (null (second (first hovers)))))
           (run-check "The diagnostics kept are those of the last version"
             (and (poll-until client (lambda () (eql 5 (nth-value 1 (lsp-diagnostics-for-uri client uri)))))
                  (= 3 (length (lsp-diagnostics-for-uri client uri))))))
      (run-check "An orderly stop of that server exits with status 0"
        (eql 0 (stop-lsp-server client))))))

(defun check-session (dir)
  "One long session with a well-behaved server."
  (let* ((uri (lsp-file-uri (merge-pathnames "λ dir/main →.c" dir)))
         (flat-uri (lsp-file-uri (merge-pathnames "flat.c" dir)))
         (published nil)
         (events nil)
         (handler (lambda (kind subject payload) (push (list kind subject payload) events)))
         (client (start-mock nil :root-uri dir :language-id :c
                                 :on-diagnostics (lambda (uri diagnostics)
                                                   (push (list uri diagnostics sb-thread:*current-thread*)
                                                         published)))))
    (flet ((events-of (kind) (remove kind (reverse events) :key #'first :test-not #'eq)))
      (unwind-protect
           (progn
             ;; --- handshake ---------------------------------------------------
             (run-check "The initialize handshake completes"
               (eq :ready (lsp-wait-ready client 10000)))
             (run-check "The server's capabilities are kept"
               (and (hash-table-p (lsp-server-capabilities client))
                    (eq t (jref (lsp-server-capabilities client) "hoverProvider"))
                    (equal "." (jref (lsp-server-capabilities client) "completionProvider" "triggerCharacters" 0))))
             (run-check "UTF-32 positions were asked for and granted"
               (eq :utf-32 (lsp-position-encoding client)))
             (run-check "The client is listed as active and knows its root and language"
               (and (member client (lsp-active-clients))
                    (string= (string-right-trim "/" (lsp-file-uri dir)) (lsp-client-root-uri client))
                    (eq :c (lsp-client-language-id client))
                    (null (lsp-server-error client)) (null (lsp-server-exit-code client))))
             (let ((stats (mock-stats client)))
               (run-check "initialize carried our process id, the root and the client's name"
                 (and (eql (sb-posix:getpid) (jref stats "initialize" "processId"))
                      (equal (lsp-client-root-uri client) (jref stats "initialize" "rootUri"))
                      (equal (lsp-client-root-uri client) (jref stats "initialize" "workspaceFolders" 0 "uri"))
                      (equal "Generix Workbench" (jref stats "initialize" "clientInfo" "name"))
                      (equalp #("utf-32" "utf-16")
                              (jref stats "initialize" "capabilities" "general" "positionEncodings"))
                      (eq :false (jref stats "initialize" "capabilities" "textDocument" "completion"
                                       "completionItem" "snippetSupport"))))
               (run-check "The server was started in the root directory"
                 (equal (string-right-trim "/" (sb-ext:native-namestring (truename dir))) (jref stats "cwd")))
               (run-check "The server saw `initialized` and nothing out of order"
                 (and (eq t (jref stats "initialized")) (zerop (length (jref stats "violations"))))))
             (run-check "Requests from the server are answered: nulls for configuration, an error for the unknown"
               (and (wait-until (lambda () (= 3 (hash-table-count (jref (mock-stats client) "clientReplies")))))
                    (let ((replies (jref (mock-stats client) "clientReplies")))
                      (and (equalp #(nil nil) (jref replies "cfg-1" "result"))
                           (multiple-value-bind (value found) (gethash "result" (jref replies "9001"))
                             (and found (null value)))
                           (eql -32601 (jref replies "9002" "error"))))))
             (run-check "The handler sees the state change, the log message and the server's requests"
               (and (poll-until client (lambda () (and (events-of :state) (events-of :notification)
                                                       (= 3 (length (events-of :server-request)))))
                                :handler handler)
                    (equal '(:state :ready nil) (first (events-of :state)))
                    (equal "window/logMessage" (second (first (events-of :notification))))
                    (equal "mock ready λ→" (jref (third (first (events-of :notification))) "message"))
                    (equal '("workspace/configuration" "window/workDoneProgress/create" "mock/unknownRequest")
                           (mapcar #'second (events-of :server-request)))
                    (equal "initialize" (second (first (events-of :response))))))

             ;; --- documents and diagnostics -----------------------------------
             (run-check "Nothing is known about a document before it is opened"
               (null (lsp-diagnostics-for-uri client uri)))
             (run-check "didOpen is queued at once"
               (eq t (lsp-did-open client uri nil 1 *doc*)))
             (run-check "The server's diagnostics arrive through polling, on the polling thread"
               (and (poll-until client (lambda () published))
                    (= 1 (length published))
                    (string= uri (first (first published)))
                    (eq *main-thread* (third (first published)))))
             (run-check "The cached diagnostics are normalized plists with λ and → intact"
               (multiple-value-bind (diagnostics version) (lsp-diagnostics-for-uri client uri)
                 (and (eql 1 version)
                      (eq diagnostics (second (first published)))
                      (equal '((:severity :warning :line 4 :col 14 :end-line 4 :end-col 18
                                :message "todo λ→ line 4" :source "mock" :code "M002")
                               (:severity :error :line 5 :col 4 :end-line 5 :end-col 9
                                :message "error λ→ line 5" :source "mock" :code 17)
                               (:severity :error :line 5 :col 15 :end-line 5 :end-col 19
                                :message "bare" :source nil :code nil))
                             diagnostics))))
             (run-check "The cache is found whatever way the URI is spelled, or by pathname"
               (let ((diagnostics (lsp-diagnostics-for-uri client uri)))
                 (and (search "%CE%BB" uri)
                      (let ((respelled (concatenate 'string (subseq uri 0 (search "%CE%BB" uri)) "%ce%bb"
                                                    (subseq uri (+ 6 (search "%CE%BB" uri))))))
                        (and (string/= uri respelled)
                             (eq diagnostics (lsp-diagnostics-for-uri client respelled))))
                      (eq diagnostics (lsp-diagnostics-for-uri client (lsp-uri-to-pathname uri))))))
             (run-check "didChange replaces the diagnostics; every severity is named"
               (progn
                 (setf published nil)
                 (lsp-did-change client uri 2 (format nil "INFO~%HINT here~%~%clean"))
                 (and (poll-until client (lambda () published))
                      (equal '((:severity :info :line 0 :col 0 :end-line 0 :end-col 4
                                :message "info λ→ line 0" :source "mock" :code "M003")
                               (:severity :hint :line 1 :col 0 :end-line 1 :end-col 4
                                :message "hint λ→ line 1" :source "mock" :code "M004"))
                             (lsp-diagnostics-for-uri client uri))
                      (eql 2 (nth-value 1 (lsp-diagnostics-for-uri client uri))))))
             (run-check "didSave reaches the server, with and without the text"
               (progn
                 (setf events nil)
                 (and (lsp-did-save client uri)
                      (eq :false (jref (mock-stats client) "savedWithText"))
                      (lsp-did-save client uri "saved text")
                      (eq t (jref (mock-stats client) "savedWithText"))
                      (poll-until client (lambda () (= 2 (length (events-of :notification)))) :handler handler)
                      (equal (concatenate 'string "saved " uri)
                             (jref (third (first (events-of :notification))) "message")))))
             (run-check "didClose makes the server withdraw its diagnostics"
               (progn
                 (setf published nil)
                 (and (lsp-did-close client uri)
                      (poll-until client (lambda () published))
                      (null (second (first published)))
                      (null (lsp-diagnostics-for-uri client uri))
                      (eql 1 (jref (mock-stats client) "didClose")))))
             (run-check "The document is opened again for the requests below"
               (progn
                 (setf published nil)
                 (and (lsp-did-open client uri "c" 3 *doc*)
                      (lsp-did-open client flat-uri :cpp 1 "int limit;")
                      (poll-until client (lambda () (= 2 (length published))))
                      (equal "cpp" (jref (mock-stats client) "lastLanguageId")))))

             ;; --- hover -------------------------------------------------------
             (run-check "Hover: the word under the cursor, with its extent"
               (equal '((:text "hover: lambda @0:4" :kind :plaintext :line 0 :col 4 :end-line 0 :end-col 10) nil)
                      (multiple-value-list (lsp-request-hover client uri 0 6))))
             (run-check "Hover on λ and on →: positions are character columns"
               (and (equal '(:text "hover: λ @0:0" :kind :plaintext :line 0 :col 0 :end-line 0 :end-col 1)
                           (lsp-request-hover client uri 0 0))
                    (equal '(:text "hover: → @0:2" :kind :plaintext :line 0 :col 2 :end-line 0 :end-col 3)
                           (lsp-request-hover client uri 0 2))))
             (run-check "Hover after a character above U+FFFF"
               (equal "hover: emoji @4:2" (getf (lsp-request-hover client uri 4 3) :text)))
             (run-check "Hover made of several parts is joined; it has no extent"
               (equal (list :text (format nil "int marked;~%~%plain *marked* λ") :kind :markdown
                            :line nil :col nil :end-line nil :end-col nil)
                      (lsp-request-hover client uri 1 0)))
             (run-check "Hover that is a bare string"
               (equal "just a string →" (getf (lsp-request-hover client uri 1 7) :text)))
             (run-check "No hover is NIL with no error"
               (equal '(nil nil) (multiple-value-list (lsp-request-hover client uri 1 13))))
             (run-check "RAW passes the server's JSON through"
               (equal "hover: lambda @0:4" (jref (lsp-request-hover client uri 0 4 :raw t) "contents" "value")))
             (run-check "A pathname is accepted where a URI is"
               (equal "hover: arrow @0:11" (getf (lsp-request-hover client (lsp-uri-to-pathname uri) 0 12) :text)))

             ;; --- definition --------------------------------------------------
             (run-check "Definition: one location"
               (equal (list (list :uri uri :line 0 :col 2 :end-line 0 :end-col 3))
                      (lsp-request-definition client uri 2 0)))
             (run-check "Definition: several locations, one in another file"
               (equal (list (list :uri uri :line 0 :col 0 :end-line 0 :end-col 1)
                            (list :uri "file:///other/λ.c" :line 7 :col 4 :end-line 7 :end-col 9))
                      (lsp-request-definition client uri 2 4)))
             (run-check "Definition: a location link gives the place of the name"
               (equal (list (list :uri uri :line 3 :col 0 :end-line 3 :end-col 4))
                      (lsp-request-definition client uri 2 9)))
             (run-check "Definition: nothing known is the empty list"
               (equal '(nil nil) (multiple-value-list (lsp-request-definition client uri 1 13))))

             ;; --- completion --------------------------------------------------
             (let ((items (lsp-request-completion client uri 3 0)))
               (run-check "Completion list: items come in the server's sort order"
                 (equal '("arrow →" "zeta" "alpha()" "snip") (mapcar (lambda (item) (getf item :label)) items)))
               (run-check "Completion list: kinds, details and what to insert"
                 (and (equal '(:keyword :variable :function :snippet)
                             (mapcar (lambda (item) (getf item :kind)) items))
                      (equal '("->" "zeta" "alpha" "for (${1:i})")
                             (mapcar (lambda (item) (getf item :insert-text)) items))
                      (equal '(nil "int zeta" "void alpha(void)" nil)
                             (mapcar (lambda (item) (getf item :detail)) items))
                      (equal '("arrow" "zeta" "alpha()" "snip")
                             (mapcar (lambda (item) (getf item :filter-text)) items))
                      (equal '(nil nil nil t) (mapcar (lambda (item) (getf item :snippet-p)) items))))
               (run-check "Completion list: documentation in either form is a string"
                 (equal '("plain doc" nil "Calls **alpha** λ" nil)
                        (mapcar (lambda (item) (getf item :documentation)) items))))
             (run-check "Completion as a bare array"
               (equal '("zeta" "alpha()")
                      (mapcar (lambda (item) (getf item :label)) (lsp-request-completion client uri 3 5))))
             (run-check "No completion is the empty list"
               (equal '(nil nil) (multiple-value-list (lsp-request-completion client uri 1 13))))
             (run-check "RAW completion keeps isIncomplete"
               (let ((raw (lsp-request-completion client uri 3 0 :raw t)))
                 (and (eq t (jref raw "isIncomplete")) (= 4 (length (jref raw "items"))))))
             (run-check "A trigger character is passed on"
               (progn
                 (lsp-request-completion client uri 3 0 :trigger-character ".")
                 (let ((context (jref (mock-stats client) "lastCompletionContext")))
                   (and (eql 2 (jref context "triggerKind")) (equal "." (jref context "triggerCharacter"))))))

             ;; --- document symbols --------------------------------------------
             (run-check "Document symbols: a tree is flattened in order, with depth and container"
               (equal '((:name "Widget λ" :kind :class :detail "class" :container nil :depth 0
                         :line 0 :col 0 :end-line 4 :end-col 1 :name-line 0 :name-col 6)
                        (:name "draw" :kind :method :detail "void draw()" :container "Widget λ" :depth 1
                         :line 1 :col 0 :end-line 2 :end-col 1 :name-line 1 :name-col 6)
                        (:name "local" :kind :variable :detail nil :container "draw" :depth 2
                         :line 2 :col 0 :end-line 2 :end-col 1 :name-line 2 :name-col 6)
                        (:name "size" :kind :field :detail nil :container "Widget λ" :depth 1
                         :line 3 :col 0 :end-line 3 :end-col 1 :name-line 3 :name-col 6)
                        (:name "main" :kind :function :detail nil :container nil :depth 0
                         :line 5 :col 0 :end-line 6 :end-col 1 :name-line 5 :name-col 6))
                      (lsp-request-document-symbols client uri)))
             (run-check "Document symbols: the flat form gives the same plists"
               (equal '((:name "main" :kind :function :detail nil :container "mod" :depth 0
                         :line 2 :col 0 :end-line 2 :end-col 12 :name-line 2 :name-col 0)
                        (:name "limit λ" :kind :constant :detail nil :container nil :depth 0
                         :line 0 :col 4 :end-line 0 :end-col 9 :name-line 0 :name-col 4))
                      (lsp-request-document-symbols client flat-uri)))
             (run-check "RAW document symbols are the server's vector"
               (equal "Widget λ" (jref (lsp-request-document-symbols client uri :raw t) 0 "name")))

             ;; --- callbacks and polling ---------------------------------------
             (let ((calls nil) (threads nil))
               (flet ((callback (result problem)
                        (push (list result problem) calls)
                        (push sb-thread:*current-thread* threads)))
                 (lsp-poll-events client)
                 (let ((id (lsp-request-hover client uri 0 4 :callback #'callback)))
                   (run-check "A request with a callback returns its id at once"
                     (and (integerp id) (null calls)))
                   ;; The server answers in order, so once this comes back the
                   ;; hover's answer has been read as well.
                   (lsp-request client "mock/echo" '(:value 1))
                   (run-check "The answer has been read, yet no callback has run before the poll"
                     (and (null calls) (zerop (lsp-pending-request-count client))))
                   (run-check "LSP-POLL-EVENTS delivers it and counts it"
                     (and (= 1 (lsp-poll-events client)) (= 1 (length calls))))
                   (run-check "The callback ran once, on the polling thread, with the result and no error"
                     (and (equal (list '(:text "hover: lambda @0:4" :kind :plaintext
                                         :line 0 :col 4 :end-line 0 :end-col 10)
                                       nil)
                                 (first calls))
                          (eq *main-thread* (first threads))
                          (zerop (lsp-poll-events client))
                          (= 1 (length calls)))))
                 (setf calls nil events nil)
                 (lsp-request-definition client uri 2 0 :callback #'callback)
                 (lsp-request-completion client uri 3 5 :callback #'callback)
                 (lsp-request-document-symbols client flat-uri :callback #'callback)
                 (lsp-request client "mock/error" nil :callback #'callback)
                 (run-check "Several callbacks run in the order the answers came"
                   (and (poll-until client (lambda () (= 4 (length calls))) :handler handler)
                        (destructuring-bind (failure symbols completion definition) calls
                          (and (= 1 (length (first definition))) (null (second definition))
                               (equal "zeta" (getf (first (first completion)) :label))
                               (equal "main" (getf (first (first symbols)) :name))
                               (null (first failure)) (eql -32000 (getf (second failure) :code))))))
                 (run-check "The handler is told of each answer and of the failed request"
                   (and (equal '("textDocument/definition" "textDocument/completion" "textDocument/documentSymbol")
                               (mapcar #'second (events-of :response)))
                        (equal "mock/error" (second (first (events-of :request-error))))
                        (equal "boom λ" (getf (third (first (events-of :request-error))) :message))))
                 (setf calls nil)
                 (let ((warnings 0))
                   (lsp-request client "mock/echo" '(:value 1)
                                :callback (lambda (result problem)
                                            (declare (ignore result problem))
                                            (error "a callback that fails")))
                   (lsp-request client "mock/echo" '(:value 2) :callback #'callback)
                   (run-check "A callback that signals is reported and does not stop the delivery"
                     (handler-bind ((warning (lambda (condition) (incf warnings) (muffle-warning condition))))
                       (and (poll-until client (lambda () calls))
                            (= 1 warnings)
                            (equal '(2 nil) (first calls))))))))

             ;; --- transport ---------------------------------------------------
             (let ((payload `(("text" . ,(format nil "λ → \"q\" back\\slash~%line	tab 😀 ~C" (code-char 1)))
                              ("n" . 42) ("float" . 1.5d0) ("yes" . t) ("no" . :false) ("nothing" . nil)
                              ("list" . #(1 "two" #(3))) ("empty" . :empty-object))))
               (run-check "A value sent to the server comes back the same"
                 (json-equal (round-trip payload) (lsp-request client "mock/echo" (list :value payload))))
               (run-check "The same value comes back when the server escapes everything as \\uXXXX"
                 (json-equal (round-trip payload)
                             (lsp-request client "mock/echo" (list :value payload :ascii t)))))
             (run-check "A 400 kB answer made of two-octet characters arrives whole"
               (let ((big (lsp-request client "mock/big" '(:count 200000))))
                 (and (stringp big) (= 200000 (length big)) (every (lambda (c) (char= c #\λ)) big))))
             (run-check "A 900 kB request made of three-octet characters arrives whole and comes back"
               (let ((big (make-string 300000 :initial-element #\→)))
                 (equal big (lsp-request client "mock/echo" (list :value big)))))
             (run-check "An answer that trickles in three octets at a time is put together"
               (equal "split λ→ λ→ done" (lsp-request client "mock/split" nil)))
             (run-check "Two frames in one write are both read"
               (progn
                 (setf events nil)
                 (and (equal "two" (lsp-request client "mock/two" nil))
                      (poll-until client (lambda () (events-of :notification)) :handler handler)
                      (equal "mock/tick" (second (first (events-of :notification)))))))
             (run-check "Another header before a lower-case content-length is accepted"
               (equal "headers" (lsp-request client "mock/headers" nil)))
             (run-check "500 notifications are delivered in order by one poll"
               (progn
                 (setf events nil)
                 (and (eql 500 (lsp-request client "mock/notify" '(:count 500)))
                      (= 500 (lsp-poll-events client handler))
                      (equal (loop for n below 500 collect n)
                             (mapcar (lambda (event) (jref (third event) "n")) (events-of :notification))))))
             (let ((answer nil))
               (lsp-poll-events client)
               (lsp-request client "mock/notify" '(:count 6000)
                            :callback (lambda (result problem) (setf answer (list result problem))))
               (run-check "A host that does not poll loses notifications past 4,096, never an answer"
                 (progn
                   (setf events nil)
                   (and (wait-until (lambda () (zerop (lsp-pending-request-count client))))
                        (null answer)
                        (= 4097 (lsp-poll-events client handler))
                        (equal '(6000 nil) answer)
                        (equal (loop for n below 4096 collect n)
                               (mapcar (lambda (event) (jref (third event) "n")) (events-of :notification)))
                        (= 1904 (generix.lsp::client-dropped-events client))))))
             (run-check "Text reached the server exactly: it counted every frame and octet"
               (let ((stats (mock-stats client)))
                 (and (> (jref stats "frames") 40) (> (jref stats "octets") 900000)
                      (zerop (length (jref stats "violations"))))))

             ;; --- a server that is not reading --------------------------------
             (let ((answer nil)
                   (big (make-string 500000 :initial-element #\a))
                   (before (jref (mock-stats client) "didChange")))
               (lsp-request client "mock/sleep" '(:ms 800)
                            :callback (lambda (result problem) (setf answer (list result problem))))
               (run-check "Sending 2.5 MB to a server that is not reading does not wait for it"
                 (let ((start (get-internal-real-time)))
                   (dotimes (i 5) (lsp-did-change client uri (+ 10 i) big))
                   (lsp-did-change client uri 20 *doc*)
                   (let ((took (elapsed-ms start)))
                     (or (< took 500) (values nil (format nil "~D ms" took))))))
               (run-check "Changes the server never got to were replaced by the newest one"
                 (and (poll-until client (lambda () answer))
                      (equal '("slept" nil) answer)
                      (<= 1 (- (jref (mock-stats client) "didChange") before) 2)
                      (eql 20 (jref (mock-stats client) "lastChangeVersion"))
                      (poll-until client (lambda () (eql 20 (nth-value 1 (lsp-diagnostics-for-uri client uri)))))
                      (= 3 (length (lsp-diagnostics-for-uri client uri))))))

             ;; --- errors, timeouts, cancelling --------------------------------
             (run-check "A server error comes back as an error plist with its data"
               (multiple-value-bind (result problem) (lsp-request client "mock/error" nil)
                 (and (null result) (eql -32000 (getf problem :code)) (equal "boom λ" (getf problem :message))
                      (equal "asked" (jref (getf problem :data) "why")))))
             (run-check "An unknown method is the server's error -32601"
               (eql -32601 (getf (nth-value 1 (lsp-request client "generix/noSuchMethod" nil)) :code)))
             (run-check "A waiting request gives up after its timeout and tells the server to cancel"
               (let ((start (get-internal-real-time)))
                 (multiple-value-bind (result problem) (lsp-request client "mock/never" nil :timeout-ms 150)
                   (let ((took (elapsed-ms start)))
                     (and (null result) (eq :timeout (getf problem :code)) (<= 140 took 3000)
                          (= 1 (length (jref (mock-stats client) "cancelled")))
                          (zerop (lsp-pending-request-count client)))))))
             (let* ((calls nil)
                    (id (lsp-request client "mock/never" nil :timeout-ms 100
                                     :callback (lambda (result problem) (push (list result problem) calls)))))
               (run-check "A callback request that gets no answer is timed out by polling"
                 (and (integerp id)
                      (poll-until client (lambda () calls))
                      (eq :timeout (getf (second (first calls)) :code))
                      (zerop (lsp-pending-request-count client))
                      (find id (jref (mock-stats client) "cancelled"))
                      (progn (sleep 0.05) (lsp-poll-events client) (= 1 (length calls))))))
             (let* ((calls nil)
                    (id (lsp-request client "mock/never" nil
                                     :callback (lambda (result problem) (push (list result problem) calls)))))
               (run-check "A cancelled request is forgotten: no callback, and the server is told"
                 (and (= 1 (lsp-pending-request-count client))
                      (eq t (lsp-cancel-request client id))
                      (null (lsp-cancel-request client id))
                      (zerop (lsp-pending-request-count client))
                      (find id (jref (mock-stats client) "cancelled"))
                      (progn (lsp-poll-events client) (null calls)))))
             (run-check "Parameters that have no JSON form signal before anything is sent"
               (and (handler-case (progn (lsp-request client "mock/echo" '(:value some-symbol)) nil)
                      (json-encode-error () t))
                    (zerop (lsp-pending-request-count client))))

             ;; --- an idle main loop -------------------------------------------
             (loop repeat 5 do (lsp-poll-events client) (sleep 0.01))
             (run-check "An idle poll returns 0"
               (zerop (lsp-poll-events client)))
             (run-check "100,000 idle polls allocate 0 bytes"
               (let ((total 0))
                 (declare (fixnum total))
                 (let ((consed (bytes-consed-by (lambda () (dotimes (i 100000) (incf total (lsp-poll-events client)))))))
                   (or (and (zerop total) (zerop consed))
                       (values nil (format nil "~D events, ~D bytes" total consed))))))
             (run-check "100,000 idle polls with a handler allocate 0 bytes and take under a second"
               (let ((total 0) (start (get-internal-real-time)))
                 (declare (fixnum total))
                 (let ((consed (bytes-consed-by
                                (lambda () (dotimes (i 100000) (incf total (lsp-poll-events client handler)))))))
                   (or (and (zerop total) (zerop consed) (< (elapsed-ms start) 1000))
                       (values nil (format nil "~D events, ~D bytes, ~D ms" total consed (elapsed-ms start)))))))
             (run-check "Polling while a callback request waits for its answer allocates 0 bytes too"
               (let* ((total 0)
                      (id (lsp-request client "mock/never" nil :timeout-ms 60000 :callback (constantly nil))))
                 (declare (fixnum total))
                 (lsp-request client "mock/echo" '(:value 1))
                 (let ((consed (bytes-consed-by (lambda () (dotimes (i 100000) (incf total (lsp-poll-events client)))))))
                   (or (and (zerop total) (zerop consed) (= 1 (lsp-pending-request-count client))
                            (lsp-cancel-request client id))
                       (values nil (format nil "~D events, ~D bytes" total consed))))))
             (run-check "Reading the state and the cached diagnostics 10,000 times allocates 0 bytes"
               (let ((count 0))
                 (declare (fixnum count))
                 (let ((consed (bytes-consed-by
                                (lambda ()
                                  (dotimes (i 10000)
                                    (when (eq :ready (lsp-server-state client)) (incf count))
                                    (when (lsp-diagnostics-for-uri client uri) (incf count)))))))
                   (or (and (= 20000 count) (zerop consed))
                       (values nil (format nil "~D hits, ~D bytes" count consed))))))
             (run-check "A poll does not wait for the lock: it returns 0 and delivers on a later call"
               (let* ((lock (generix.lsp::client-lock client))
                      (held nil)
                      (holder (sb-thread:make-thread
                               (lambda ()
                                 (sb-thread:with-mutex (lock)
                                   (generix.lsp::push-event-locked client (list :notification "test/held" nil))
                                   (setf held t)
                                   (sleep 0.4))))))
                 (wait-until (lambda () held))
                 (let* ((start (get-internal-real-time))
                        (during (lsp-poll-events client))
                        (took (elapsed-ms start)))
                   (sb-thread:join-thread holder)
                   (or (and (zerop during) (< took 200) (= 1 (lsp-poll-events client)))
                       (values nil (format nil "~D delivered after ~D ms" during took))))))

             ;; --- stopping ----------------------------------------------------
             (let* ((calls nil)
                    (pid (lsp-server-pid client))
                    (reader (generix.lsp::client-reader client))
                    (writer (generix.lsp::client-writer client)))
               (lsp-request client "mock/never" nil :timeout-ms 60000
                                                    :callback (lambda (result problem) (push (list result problem) calls)))
               (run-check "STOP-LSP-SERVER: shutdown, exit, and an exit status of 0"
                 (let ((start (get-internal-real-time)))
                   (and (eql 0 (stop-lsp-server client)) (< (elapsed-ms start) 2000))))
               (run-check "Afterwards the state is :STOPPED and the process is gone, not a zombie"
                 (and (eq :stopped (lsp-server-state client)) (eql 0 (lsp-server-exit-code client))
                      (not (process-exists-p pid))))
               (run-check "Both threads have ended and the streams are closed"
                 (and (not (sb-thread:thread-alive-p reader)) (not (sb-thread:thread-alive-p writer))
                      (not (open-stream-p (sb-ext:process-output (generix.lsp::client-process client))))
                      (not (open-stream-p (sb-ext:process-input (generix.lsp::client-process client))))))
               (run-check "A request that was still waiting is told the server stopped"
                 (progn
                   (setf events nil)
                   (and (plusp (lsp-poll-events client handler))
                        (eq :stopped (getf (second (first calls)) :code))
                        (equal '(:state :stopped nil) (first (events-of :state))))))
               (run-check "A stopped client refuses notifications and fails requests without waiting"
                 (and (null (lsp-did-open client uri nil 9 "x")) (null (lsp-did-change client uri 10 "y"))
                      (null (lsp-did-save client uri)) (null (lsp-did-close client uri))
                      (null (lsp-notify client "mock/tick" nil))
                      (eq :not-running (getf (nth-value 1 (lsp-request-hover client uri 0 0)) :code))))
               (run-check "A callback request to a stopped client returns NIL and still calls back once"
                 (progn
                   (setf calls nil)
                   (and (null (lsp-request-hover client uri 0 0
                                                 :callback (lambda (result problem) (push (list result problem) calls))))
                        (= 1 (lsp-poll-events client))
                        (eq :not-running (getf (second (first calls)) :code))
                        (zerop (lsp-poll-events client)))))
               (run-check "Stopping twice is harmless and the client is no longer listed"
                 (and (eql 0 (stop-lsp-server client)) (not (member client (lsp-active-clients)))))))
        (stop-lsp-server client :timeout-ms 200)))))

(defun check-utf16-server (dir)
  (let* ((uri (lsp-file-uri (merge-pathnames "utf16.c" dir)))
         (line (nth 4 *lines*))
         (client (start-mock '("--utf16"))))
    (unwind-protect
         (progn
           (run-check "A server that offers nothing else is used with UTF-16 columns"
             (and (eq :ready (lsp-wait-ready client 10000)) (eq :utf-16 (lsp-position-encoding client))
                  (null (lsp-client-root-uri client))))
           (lsp-did-open client uri :c 1 *doc*)
           (run-check "Its columns after a character above U+FFFF are one more than the character index"
             (and (poll-until client (lambda () (lsp-diagnostics-for-uri client uri)))
                  (let ((todo (first (lsp-diagnostics-for-uri client uri))))
                    (and (= 15 (getf todo :col)) (= 19 (getf todo :end-col))
                         (= 14 (lsp-char-column line (getf todo :col)))))))
           (run-check "LSP-UTF16-COLUMN gives the column to send for a character index"
             (let ((hover (lsp-request-hover client uri 4 (lsp-utf16-column line 2))))
               (and (equal "hover: emoji @4:2" (getf hover :text))
                    (= 3 (getf hover :col))
                    (= 2 (lsp-char-column line (getf hover :col)))
                    (= 7 (lsp-char-column line (getf hover :end-col))))))
           (run-check "With no root the server is told null and no folders"
             (let ((stats (mock-stats client)))
               (multiple-value-bind (root found) (gethash "rootUri" (jref stats "initialize"))
                 (and found (null root) (null (jref stats "initialize" "workspaceFolders")))))))
      (run-check "That server stops cleanly too"
        (eql 0 (stop-lsp-server client))))))

(defun check-failures ()
  ;; A server that dies in the middle of a session.
  (let* ((calls nil) (events nil)
         (client (start-mock nil))
         (pid (lsp-server-pid client)))
    (lsp-wait-ready client 10000)
    (lsp-request client "mock/never" nil :timeout-ms 60000
                                         :callback (lambda (result problem) (push (list result problem) calls)))
    (run-check "A waiting request returns as soon as the server dies"
      (let ((start (get-internal-real-time)))
        (multiple-value-bind (result problem) (lsp-request client "mock/crash" nil :timeout-ms 10000)
          (and (null result) (eq :server-error (getf problem :code)) (< (elapsed-ms start) 5000)))))
    (run-check "The client is in :ERROR and says the server exited with status 3"
      (and (eq :error (lsp-server-state client))
           (search "exited with status 3" (lsp-server-error client))))
    (run-check "The dead server was collected without STOP-LSP-SERVER"
      (and (wait-until (lambda () (not (process-exists-p pid))))
           (wait-until (lambda () (eql 3 (lsp-server-exit-code client))))))
    (run-check "Polling reports the state and fails the callback request"
      (and (plusp (lsp-poll-events client (lambda (kind subject payload) (push (list kind subject payload) events))))
           (eq :server-error (getf (second (first calls)) :code))
           (find-if (lambda (event) (and (eq :state (first event)) (eq :error (second event))
                                         (search "status 3" (third event))))
                    events)))
    (run-check "A client in :ERROR refuses new work"
      (and (null (lsp-did-open client "file:///x.c" :c 1 ""))
           (eq :not-running (getf (nth-value 1 (lsp-request client "mock/echo" nil)) :code))))
    (run-check "Stopping it afterwards cleans up and reports the exit status"
      (and (eql 3 (stop-lsp-server client)) (eq :stopped (lsp-server-state client))
           (not (sb-thread:thread-alive-p (generix.lsp::client-reader client)))
           (not (sb-thread:thread-alive-p (generix.lsp::client-writer client))))))

  ;; A server that sends something that is not a frame.
  (let* ((client (start-mock nil))
         (pid (lsp-server-pid client)))
    (lsp-wait-ready client 10000)
    (run-check "A broken frame ends the session: the request fails and the state is :ERROR"
      (and (eq :server-error (getf (nth-value 1 (lsp-request client "mock/garbage" nil :timeout-ms 10000)) :code))
           (eq :error (lsp-server-state client))
           (search "broken message" (lsp-server-error client))
           (search "Content-Length" (lsp-server-error client))))
    (run-check "The server that sent it was killed and collected"
      (wait-until (lambda () (not (process-exists-p pid)))))
    (stop-lsp-server client))

  ;; A server that ignores exit and SIGTERM.
  (let* ((client (start-mock '("--ignore-exit")))
         (pid (lsp-server-pid client)))
    (lsp-wait-ready client 10000)
    (run-check "A server that ignores exit and SIGTERM is killed; the stop still ends in time"
      (let ((start (get-internal-real-time)))
        (and (eql 9 (stop-lsp-server client :timeout-ms 200))
             (< (elapsed-ms start) 4000)
             (eq :stopped (lsp-server-state client))
             (not (process-exists-p pid))))))

  ;; Stopping before the handshake is over.
  (let* ((client (start-mock '("--init-delay-ms" "20000")))
         (pid (lsp-server-pid client))
         (calls nil))
    (lsp-request client "mock/echo" '(:value 1)
                 :callback (lambda (result problem) (push (list result problem) calls)))
    (run-check "A server that is still :STARTING can be stopped at once"
      (let ((start (get-internal-real-time)))
        (and (eq :starting (lsp-server-state client))
             (eql 15 (stop-lsp-server client))
             (< (elapsed-ms start) 3000)
             (not (process-exists-p pid)))))
    (run-check "What was queued for it fails with :STOPPED"
      (and (plusp (lsp-poll-events client)) (eq :stopped (getf (second (first calls)) :code)))))

  ;; A server that never answers initialize.
  (let* ((client (start-mock '("--init-delay-ms" "20000") :startup-timeout-ms 150))
         (pid (lsp-server-pid client)))
    (run-check "A handshake that takes too long ends in :ERROR, noticed by polling"
      (and (poll-until client (lambda () (eq :error (lsp-server-state client))))
           (search "did not initialize" (lsp-server-error client))
           (wait-until (lambda () (not (process-exists-p pid))))))
    (stop-lsp-server client))

  ;; A program that is not there, and one that is not a language server.
  (let ((events nil)
        (client (handler-case (start-lsp-server "generix-no-such-language-server" '("--stdio"))
                  (error (condition) condition))))
    (run-check "A missing program does not signal: the client comes back in :ERROR"
      (and (lsp-client-p client) (eq :error (lsp-server-state client))
           (search "Could not start generix-no-such-language-server" (lsp-server-error client))
           (null (lsp-server-pid client))))
    (when (lsp-client-p client)
      (run-check "Such a client refuses work, reports its state and can be stopped"
        (and (null (lsp-did-open client "file:///x.c" :c 1 ""))
             (eq :not-running (getf (nth-value 1 (lsp-request-hover client "file:///x.c" 0 0)) :code))
             (plusp (lsp-poll-events client (lambda (kind subject payload) (push (list kind subject payload) events))))
             (equal '(:state :error) (subseq (find :state events :key #'first) 0 2))
             (eq :error (lsp-wait-ready client 100))
             (null (stop-lsp-server client))
             (eq :stopped (lsp-server-state client))))))
  (let ((client (start-lsp-server "true" nil)))
    (when (lsp-server-pid client) (push (lsp-server-pid client) *pids*))
    (run-check "A program that exits without speaking the protocol ends in :ERROR"
      (and (eq :error (lsp-wait-ready client 10000))
           (search "exited with status 0" (lsp-server-error client))))
    (stop-lsp-server client)))

(defun check-stop-all ()
  (let ((first (start-mock nil)) (second (start-mock nil)))
    (run-check "STOP-ALL-LSP-SERVERS stops every active client and counts them"
      (and (eq :ready (lsp-wait-ready first 10000)) (eq :ready (lsp-wait-ready second 10000))
           (= 2 (length (lsp-active-clients)))
           (= 2 (stop-all-lsp-servers))
           (eq :stopped (lsp-server-state first)) (eq :stopped (lsp-server-state second))
           (null (lsp-active-clients))
           (zerop (stop-all-lsp-servers))))))

(defun check-nothing-left (children threads)
  (run-check "None of the servers started in this run is left, running or as a zombie"
    (and (>= (length *pids*) 10)
         (wait-until (lambda () (notany #'process-exists-p *pids*)))))
  (run-check "This process has no child process it did not have at the start"
    (wait-until (lambda () (null (set-difference (child-processes) children)))))
  (run-check "No thread is left over"
    (wait-until (lambda () (null (set-difference (sb-thread:list-all-threads) threads)))))
  (run-check "No client is still listed as active"
    (null (lsp-active-clients))))

(defun check-documentation ()
  (let ((required '(encode-json start-lsp-server stop-lsp-server lsp-server-state lsp-did-open lsp-did-change
                    lsp-did-save lsp-did-close lsp-request-hover lsp-request-definition
                    lsp-request-completion lsp-request-document-symbols lsp-diagnostics-for-uri
                    lsp-file-uri lsp-uri-to-pathname default-lsp-command-for-language lsp-poll-events))
        (undefined nil) (undocumented nil) (count 0))
    (do-external-symbols (symbol '#:generix.lsp)
      (incf count)
      (let ((documented nil) (defined nil))
        (flet ((look (present documentation)
                 (when present
                   (setf defined t)
                   (if (and (stringp documentation) (> (length documentation) 20))
                       (setf documented t)
                       (push symbol undocumented)))))
          (look (fboundp symbol) (documentation symbol 'function))
          (look (boundp symbol) (documentation symbol 'variable))
          (look (find-class symbol nil) (or (documentation symbol 'type) (documentation symbol 'structure))))
        (unless defined (push symbol undefined))
        (unless documented (pushnew symbol undocumented))))
    (run-check "Every function the assignment names is exported and defined"
      (every (lambda (symbol)
               (and (eq :external (nth-value 1 (find-symbol (symbol-name symbol) '#:generix.lsp)))
                    (fboundp symbol)))
             required))
    (run-check "Every exported symbol of GENERIX.LSP names something"
      (or (and (> count 30) (null undefined)) (values nil (format nil "~S" undefined))))
    (run-check (format nil "All ~D exported symbols of GENERIX.LSP have a docstring" count)
      (or (null undocumented) (values nil (format nil "~S" undocumented))))
    (run-check "The structure itself is documented"
      (and (stringp (documentation 'lsp-client 'structure)) (lsp-client-p (generix.lsp::%make-client))))))

(defun check-clangd (dir)
  "A short session with a real server. Runs only when asked for."
  (let* ((project (ensure-directories-exist (merge-pathnames "clangd-project/" dir)))
         (file (merge-pathnames "main.c" project))
         (text (format nil "int add(int a, int b) { return a + b; }~%int main(void) { int total = add(1, 2); return totl; }~%"))
         (uri (lsp-file-uri file))
         (client nil))
    (write-file file text)
    (multiple-value-bind (command arguments installed) (default-lsp-command-for-language :c)
      (run-check "clangd is installed" installed)
      (when installed
        (setf client (start-lsp-server command arguments :root-uri project :language-id :c))
        (push (lsp-server-pid client) *pids*)
        (unwind-protect
             (progn
               (run-check "clangd: the handshake completes"
                 (eq :ready (lsp-wait-ready client 20000)))
               (format t "~&  clangd position encoding: ~S~%" (lsp-position-encoding client))
               (lsp-did-open client uri nil 1 text)
               (run-check "clangd: the undeclared identifier is reported as an error on line 1"
                 (and (poll-until client (lambda () (lsp-diagnostics-for-uri client uri)) :timeout 30)
                      (find-if (lambda (diagnostic)
                                 (and (eq :error (getf diagnostic :severity)) (= 1 (getf diagnostic :line))
                                      (search "totl" (getf diagnostic :message))))
                               (lsp-diagnostics-for-uri client uri))))
               (run-check "clangd: hover on the call names the function"
                 (let ((hover (lsp-request-hover client uri 1 30 :timeout-ms 20000)))
                   (and hover (search "add" (getf hover :text)))))
               (run-check "clangd: the definition of the call is on line 0"
                 (let ((places (lsp-request-definition client uri 1 30 :timeout-ms 20000)))
                   (and places (= 0 (getf (first places) :line)) (string= uri (getf (first places) :uri)))))
               (run-check "clangd: completion after `tot` offers `total`"
                 (find "total" (lsp-request-completion client uri 1 50 :timeout-ms 20000)
                       :key (lambda (item) (getf item :insert-text)) :test #'equal))
               (run-check "clangd: the outline lists add and main as functions"
                 (equal '(("add" :function) ("main" :function))
                        (mapcar (lambda (symbol) (list (getf symbol :name) (getf symbol :kind)))
                                (lsp-request-document-symbols client uri :timeout-ms 20000)))))
          (run-check "clangd: an orderly stop exits with status 0"
            (eql 0 (stop-lsp-server client :timeout-ms 5000))))))))

;;; ---------------------------------------------------------------------------
;;; The run
;;; ---------------------------------------------------------------------------

(with-checks ("LSP client")
  (let ((children (child-processes))
        (threads (sb-thread:list-all-threads)))
    (with-temp-dir (dir "generix-lsp-")
      (check-json-encoder)
      (check-framing dir)
      (check-uris)
      (check-registry dir)
      (when (run-check "python3 is on PATH for the mock server"
              (lsp-server-available-p "python3"))
        (unwind-protect
             (progn
               (check-queued-start dir)
               (check-session dir)
               (check-utf16-server dir)
               (check-failures)
               (check-stop-all)
               (when (equal "1" (sb-posix:getenv "GENERIX_LSP_REAL_SERVERS"))
                 (check-clangd dir)))
          (stop-all-lsp-servers :timeout-ms 200))
        (check-nothing-left children threads))
      (check-documentation))))
