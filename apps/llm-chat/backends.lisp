;;;; Generix LLM Studio — Pure-CL JSON/Base64 codecs, SSE & NDJSON stream
;;;; parsers, OpenAI-compatible (Avalon / llama.cpp / Open WebUI), Ollama,
;;;; deterministic Mock backend, and optional Kokoro TTS read-aloud helper.

(in-package #:generix.llm-chat)

;;; ---------------------------------------------------------------------------
;;; 1. Pure-CL RFC 8259 JSON Serializer
;;; ---------------------------------------------------------------------------

(defun %json-write-string (str out)
  (write-char #\" out)
  (loop for ch across (or str "")
        for code = (char-code ch)
        do (cond
             ((char= ch #\") (write-string "\\\"" out))
             ((char= ch #\\) (write-string "\\\\" out))
             ((char= ch #\Backspace) (write-string "\\b" out))
             ((char= ch #\Page) (write-string "\\f" out))
             ((char= ch #\Newline) (write-string "\\n" out))
             ((char= ch #\Return) (write-string "\\r" out))
             ((char= ch #\Tab) (write-string "\\t" out))
             ((< code 32) (format out "\\u~4,'0X" code))
             (t (write-char ch out))))
  (write-char #\" out))

(defun %json-write-float (num out)
  (let ((d (float num 1.0d0)))
    (cond
      ((or (sb-ext:float-nan-p d) (sb-ext:float-infinity-p d))
       (write-string "null" out))
      ((zerop d) (write-string "0.0" out))
      (t
       (let* ((*read-default-float-format* 'double-float)
              (*print-base* 10)
              (*print-radix* nil)
              (raw (prin1-to-string d))
              (clean (map 'string (lambda (c) (if (find c "dDfFsSlLE") #\e c)) raw)))
         (write-string clean out))))))

(defun %json-key-str (k)
  (cond
    ((stringp k) k)
    ((symbolp k) (string-downcase (symbol-name k)))
    (t (princ-to-string k))))

(defun %json-alist-p (list)
  (let ((len (ignore-errors (list-length list))))
    (and len (plusp len)
         (every (lambda (x) (and (consp x) (stringp (car x)))) list))))

(defun %json-write-value (obj out)
  (cond
    ((or (null obj) (eq obj :null)) (write-string "null" out))
    ((eq obj t) (write-string "true" out))
    ((eq obj :false) (write-string "false" out))
    ((eq obj :empty-array) (write-string "[]" out))
    ((stringp obj) (%json-write-string obj out))
    ((integerp obj)
     (let ((*print-base* 10) (*print-radix* nil))
       (format out "~D" obj)))
    ((or (floatp obj) (rationalp obj)) (%json-write-float obj out))
    ((hash-table-p obj)
     (let ((pairs nil))
       (maphash (lambda (k v) (push (cons (%json-key-str k) v) pairs)) obj)
       (setf pairs (sort pairs #'string< :key #'car))
       (write-char #\{ out)
       (loop for (k . v) in pairs for i from 0 do
         (when (plusp i) (write-char #\, out))
         (%json-write-string k out)
         (write-char #\: out)
         (%json-write-value v out))
       (write-char #\} out)))
    ((vectorp obj)
     (write-char #\[ out)
     (dotimes (i (length obj))
       (when (plusp i) (write-char #\, out))
       (%json-write-value (aref obj i) out))
     (write-char #\] out))
    ((%json-alist-p obj)
     (write-char #\{ out)
     (loop for (k . v) in obj for i from 0 do
       (when (plusp i) (write-char #\, out))
       (%json-write-string k out)
       (write-char #\: out)
       (%json-write-value v out))
     (write-char #\} out))
    ((consp obj)
     (write-char #\[ out)
     (loop for elem in obj for i from 0 do
       (when (plusp i) (write-char #\, out))
       (%json-write-value elem out))
     (write-char #\] out))
    ((symbolp obj) (%json-write-string (string-downcase (symbol-name obj)) out))
    (t (%json-write-string (princ-to-string obj) out))))

(defun llm-json-encode (obj)
  "Encode OBJ (string-keyed alist, hash-table, vector, list, scalar) to an RFC 8259 JSON string."
  (with-output-to-string (out)
    (%json-write-value obj out)))

;;; ---------------------------------------------------------------------------
;;; 2. Pure-CL Base64 Encoder & Vision Image Data-URI Helpers
;;; ---------------------------------------------------------------------------

(defparameter *base64-alphabet*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun base64-encode-octets (octets)
  "Encode an (unsigned-byte 8) sequence OCTETS into a standard Base64 string."
  (let* ((n (length octets))
         (out-len (* 4 (ceiling n 3)))
         (out (make-string out-len))
         (alpha *base64-alphabet*)
         (pos 0))
    (loop for i from 0 below n by 3 do
      (let* ((b0 (aref octets i))
             (has1 (< (1+ i) n))
             (has2 (< (+ i 2) n))
             (b1 (if has1 (aref octets (1+ i)) 0))
             (b2 (if has2 (aref octets (+ i 2)) 0))
             (triple (logior (ash b0 16) (ash b1 8) b2)))
        (setf (char out pos)       (char alpha (ldb (byte 6 18) triple))
              (char out (+ pos 1)) (char alpha (ldb (byte 6 12) triple))
              (char out (+ pos 2)) (if has1 (char alpha (ldb (byte 6 6) triple)) #\=)
              (char out (+ pos 3)) (if has2 (char alpha (ldb (byte 6 0) triple)) #\=))
        (incf pos 4)))
    out))

(defun detect-image-mime (path &optional octets)
  "Infer an image MIME type from magic bytes in OCTETS or PATH extension."
  (cond
    ((and octets (>= (length octets) 8)
          (= (aref octets 0) #x89) (= (aref octets 1) #x50)
          (= (aref octets 2) #x4E) (= (aref octets 3) #x47))
     "image/png")
    ((and octets (>= (length octets) 3)
          (= (aref octets 0) #xFF) (= (aref octets 1) #xD8) (= (aref octets 2) #xFF))
     "image/jpeg")
    ((and octets (>= (length octets) 12)
          (= (aref octets 0) #x52) (= (aref octets 1) #x49)
          (= (aref octets 8) #x57) (= (aref octets 9) #x45))
     "image/webp")
    ((and octets (>= (length octets) 6)
          (= (aref octets 0) #x47) (= (aref octets 1) #x49) (= (aref octets 2) #x46))
     "image/gif")
    (t
     (let ((ext (string-downcase (or (and path (pathname-type (pathname path))) ""))))
       (cond
         ((or (string= ext "jpg") (string= ext "jpeg")) "image/jpeg")
         ((string= ext "webp") "image/webp")
         ((string= ext "gif") "image/gif")
         (t "image/png"))))))

(defun %read-file-octets (path &key (max-bytes (* 16 1024 1024)))
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((len (file-length in)))
      (when (> len max-bytes)
        (error "Image file ~A exceeds ~D MiB limit" path (floor max-bytes (* 1024 1024))))
      (let ((buf (make-array len :element-type '(unsigned-byte 8))))
        (read-sequence buf in)
        buf))))

(defun encode-image-base64 (path)
  "Read image file PATH and return (VALUES BASE64-STRING MIME-TYPE)."
  (let* ((bytes (%read-file-octets path))
         (mime (detect-image-mime path bytes)))
    (values (base64-encode-octets bytes) mime)))

(defun encode-image-data-uri (path)
  "Read image file PATH and return a data:<mime>;base64,<b64> URI string."
  (multiple-value-bind (b64 mime) (encode-image-base64 path)
    (format nil "data:~A;base64,~A" mime b64)))

;;; ---------------------------------------------------------------------------
;;; 3. Incremental <think>...</think> Stream Filter & Wire Parsers
;;; ---------------------------------------------------------------------------

(defstruct (%think-filter (:conc-name tf-))
  (in-think-p nil)
  (pending "" :type string))

(defun %suffix-prefix-overlap (text tag)
  "Return length of longest non-empty suffix of TEXT that is a strict prefix of TAG."
  (let ((tlen (length text))
        (glen (length tag)))
    (loop for k from (min tlen (1- glen)) downto 1
          when (string= text tag :start1 (- tlen k) :end1 tlen :start2 0 :end2 k)
            return k
          finally (return 0))))

(defun %think-filter-feed (filter chunk on-token on-thinking)
  "Route CHUNK incrementally to ON-THINKING (inside <think>...</think>) or ON-TOKEN."
  (when (and (stringp chunk) (plusp (length chunk)))
    (let ((buf (concatenate 'string (tf-pending filter) chunk)))
      (setf (tf-pending filter) "")
      (loop while (plusp (length buf)) do
        (if (tf-in-think-p filter)
            (let ((close (search "</think>" buf)))
              (if close
                  (progn
                    (when (and (plusp close) on-thinking)
                      (funcall on-thinking (subseq buf 0 close)))
                    (setf (tf-in-think-p filter) nil
                          buf (subseq buf (+ close 8))))
                  (let ((ov (%suffix-prefix-overlap buf "</think>")))
                    (let ((emit-end (- (length buf) ov)))
                      (when (and (plusp emit-end) on-thinking)
                        (funcall on-thinking (subseq buf 0 emit-end)))
                      (setf (tf-pending filter) (subseq buf emit-end)
                            buf "")))))
            (let ((open (search "<think>" buf)))
              (if open
                  (progn
                    (when (and (plusp open) on-token)
                      (funcall on-token (subseq buf 0 open)))
                    (setf (tf-in-think-p filter) t
                          buf (subseq buf (+ open 7))))
                  (let ((ov (%suffix-prefix-overlap buf "<think>")))
                    (let ((emit-end (- (length buf) ov)))
                      (when (and (plusp emit-end) on-token)
                        (funcall on-token (subseq buf 0 emit-end)))
                      (setf (tf-pending filter) (subseq buf emit-end)
                            buf ""))))))))))

(defun %think-filter-flush (filter on-token on-thinking)
  (let ((rem (tf-pending filter)))
    (setf (tf-pending filter) "")
    (when (plusp (length rem))
      (if (tf-in-think-p filter)
          (when on-thinking (funcall on-thinking rem))
          (when on-token (funcall on-token rem))))))

(defun parse-openai-sse-line (line)
  "Parse one SSE line from an OpenAI-compatible /chat/completions stream.
Returns a plist:
  NIL                                        — ignore (blank/comment/event line)
  (:done t)                                  — data: [DONE]
  (:content STR :thinking STR :finish-reason STR
   :tok-per-sec NUM :prompt-tokens N :completion-tokens N)
  (:error STR)                               — server error payload"
  (when (stringp line)
    (let ((trimmed (string-trim '(#\Return #\Newline #\Space #\Tab) line)))
      (when (and (>= (length trimmed) 5)
                 (string= "data:" trimmed :end2 5))
        (let ((payload (string-trim '(#\Space #\Tab) (subseq trimmed 5))))
          (cond
            ((zerop (length payload)) nil)
            ((string= payload "[DONE]") (list :done t))
            (t
             (let ((obj (ignore-errors (json:parse-json payload))))
               (when (hash-table-p obj)
                 (let ((err (json:json-field obj "error")))
                   (when err
                     (let ((emsg (if (hash-table-p err)
                                     (or (json:json-field err "message") "API error")
                                     (princ-to-string err))))
                       (return-from parse-openai-sse-line (list :error emsg)))))
                 (let* ((choices (json:json-field obj "choices"))
                        (choice (and (vectorp choices) (plusp (length choices)) (aref choices 0)))
                        (delta (and (hash-table-p choice)
                                    (or (json:json-field choice "delta")
                                        (json:json-field choice "message"))))
                        (content (and (hash-table-p delta) (json:json-field delta "content")))
                        (thinking (and (hash-table-p delta)
                                       (or (json:json-field delta "reasoning_content")
                                           (json:json-field delta "reasoning"))))
                        (finish (and (hash-table-p choice) (json:json-field choice "finish_reason")))
                        (timings (json:json-field obj "timings"))
                        (tps (and (hash-table-p timings)
                                  (json:json-field timings "predicted_per_second")))
                        (usage (json:json-field obj "usage"))
                        (ptok (or (and (hash-table-p usage) (json:json-field usage "prompt_tokens"))
                                  (and (hash-table-p timings) (json:json-field timings "prompt_n"))))
                        (ctok (or (and (hash-table-p usage) (json:json-field usage "completion_tokens"))
                                  (and (hash-table-p timings) (json:json-field timings "predicted_n")))))
                   (list :content (and (stringp content) (plusp (length content)) content)
                         :thinking (and (stringp thinking) (plusp (length thinking)) thinking)
                         :finish-reason finish
                         :tok-per-sec (and (numberp tps) (float tps 1.0f0))
                         :prompt-tokens (and (integerp ptok) ptok)
                         :completion-tokens (and (integerp ctok) ctok))))))))))))

(defun parse-ollama-ndjson-line (line)
  "Parse one NDJSON line from Ollama POST /api/chat.
Returns NIL or a plist (:content :thinking :done :tok-per-sec :prompt-tokens :completion-tokens :error)."
  (when (stringp line)
    (let ((trimmed (string-trim '(#\Return #\Newline #\Space #\Tab) line)))
      (when (plusp (length trimmed))
        (let ((obj (ignore-errors (json:parse-json trimmed))))
          (when (hash-table-p obj)
            (let ((err (json:json-field obj "error")))
              (when (and (stringp err) (plusp (length err)))
                (return-from parse-ollama-ndjson-line (list :error err))))
            (let* ((msg (json:json-field obj "message"))
                   (content (and (hash-table-p msg) (json:json-field msg "content")))
                   (thinking (and (hash-table-p msg) (json:json-field msg "thinking")))
                   (done (eq t (json:json-field obj "done")))
                   (eval-cnt (json:json-field obj "eval_count"))
                   (eval-dur (json:json-field obj "eval_duration"))
                   (ptok (json:json-field obj "prompt_eval_count"))
                   (tps (when (and (integerp eval-cnt) (plusp eval-cnt)
                                   (integerp eval-dur) (plusp eval-dur))
                          (float (/ (* eval-cnt 1.0d9) eval-dur) 1.0f0))))
              (list :content (and (stringp content) (plusp (length content)) content)
                    :thinking (and (stringp thinking) (plusp (length thinking)) thinking)
                    :done done
                    :tok-per-sec tps
                    :prompt-tokens (and (integerp ptok) ptok)
                    :completion-tokens (and (integerp eval-cnt) eval-cnt)))))))))

;;; ---------------------------------------------------------------------------
;;; 4. Secure API Key Loading & Message Formatting Helpers
;;; ---------------------------------------------------------------------------

(defun %expand-user-path (path-str)
  (when (and path-str (or (stringp path-str) (pathnamep path-str)))
    (let ((s (namestring path-str)))
      (if (and (>= (length s) 2) (string= "~/" s :end2 2))
          (merge-pathnames (subseq s 2) (user-homedir-pathname))
          (pathname s)))))

(defun %read-endpoint-api-key (endpoint)
  "Read the bearer token from ENDPOINT's API-KEY-PATH if present. Never logs or prints key."
  (let* ((raw (and endpoint (endpoint-api-key-path endpoint)))
         (path (and raw (%expand-user-path raw))))
    (when (and path (probe-file path))
      (ignore-errors
        (with-open-file (in path :external-format :utf-8)
          (let* ((line (read-line in nil ""))
                 (clean (string-trim '(#\Space #\Tab #\Return #\Newline) line)))
            (when (plusp (length clean)) clean)))))))

(defun %curl-escape-config-value (str)
  "Escape STR for a quoted curl -K config value."
  (with-output-to-string (out)
    (loop for ch across str do
      (cond
        ((char= ch #\\) (write-string "\\\\" out))
        ((char= ch #\") (write-string "\\\"" out))
        ((member ch '(#\Newline #\Return)) nil)
        (t (write-char ch out))))))

(defun %endpoint-base-clean (endpoint)
  (string-right-trim "/" (or (and endpoint (endpoint-base-url endpoint)) "")))

(defun %endpoint-root-url (endpoint)
  "Strip trailing /v1 or /api from ENDPOINT's base URL to reach server root (/slots, /props)."
  (let ((base (%endpoint-base-clean endpoint)))
    (cond
      ((and (>= (length base) 3) (string= "/v1" base :start2 (- (length base) 3)))
       (subseq base 0 (- (length base) 3)))
      ((and (>= (length base) 4) (string= "/api" base :start2 (- (length base) 4)))
       (subseq base 0 (- (length base) 4)))
      (t base))))

(defun %message-text-with-text-attachments (msg)
  "Combine MSG content with any attached :buffer or :text snippets."
  (let ((text-atts (remove-if-not (lambda (a) (member (first a) '(:buffer :text)))
                                  (message-attachments msg))))
    (if (null text-atts)
        (message-content msg)
        (with-output-to-string (out)
          (dolist (a text-atts)
            (destructuring-bind (kind label body) a
              (format out "[Attached ~A: ~A]~%```~%~A~%```~%~%"
                      (string-downcase (symbol-name kind)) label (or body ""))))
          (write-string (message-content msg) out)))))

(defun %format-openai-messages (messages system-prompt)
  "Build OpenAI /chat/completions JSON message array (supporting multimodal image_url attachments)."
  (let ((out nil))
    (when (and (stringp system-prompt) (plusp (length (string-trim '(#\Space #\Tab #\Newline) system-prompt))))
      (push (list (cons "role" "system") (cons "content" system-prompt)) out))
    (dolist (m messages)
      (let* ((role (string-downcase (symbol-name (message-role m))))
             (text (%message-text-with-text-attachments m))
             (images (remove-if-not (lambda (a) (eq (first a) :image)) (message-attachments m))))
        (if (and images (eq (message-role m) :user))
            (let ((parts nil))
              (push (list (cons "type" "text") (cons "text" text)) parts)
              (dolist (img images)
                (let* ((path (third img))
                       (uri (when (and path (probe-file path))
                              (ignore-errors (encode-image-data-uri path)))))
                  (when uri
                    (push (list (cons "type" "image_url")
                                (cons "image_url" (list (cons "url" uri))))
                          parts))))
              (push (list (cons "role" role) (cons "content" (coerce (nreverse parts) 'vector))) out))
            (push (list (cons "role" role) (cons "content" text)) out))))
    (coerce (nreverse out) 'vector)))

(defun %format-ollama-messages (messages system-prompt)
  "Build Ollama /api/chat JSON message array (supporting base64 images array)."
  (let ((out nil))
    (when (and (stringp system-prompt) (plusp (length (string-trim '(#\Space #\Tab #\Newline) system-prompt))))
      (push (list (cons "role" "system") (cons "content" system-prompt)) out))
    (dolist (m messages)
      (let* ((role (string-downcase (symbol-name (message-role m))))
             (text (%message-text-with-text-attachments m))
             (images (remove-if-not (lambda (a) (eq (first a) :image)) (message-attachments m)))
             (b64s (when (and images (eq (message-role m) :user))
                     (loop for img in images
                           for p = (third img)
                           for b64 = (when (and p (probe-file p))
                                       (ignore-errors (nth-value 0 (encode-image-base64 p))))
                           when b64 collect b64)))
             (entry (list (cons "role" role) (cons "content" text))))
        (when b64s
          (setf entry (append entry (list (cons "images" (coerce b64s 'vector))))))
        (push entry out)))
    (coerce (nreverse out) 'vector)))

(defun %http-json (url &key api-key (timeout 6) post)
  "Bounded GET or JSON POST. Pass credentials only over curl config stdin."
  (let ((cfg (if api-key
                 (format nil "header = \"Authorization: Bearer ~A\"~%" (%curl-escape-config-value api-key))
                 "")))
    (multiple-value-bind (stdout stderr exit-code)
        (async:run-bounded-command
         (append (list "curl" "-q" "-fsS" "--max-time" (princ-to-string timeout) "-K" "-")
                 (if post (list "--header" "Content-Type: application/json"
                                "--data-raw" (llm-json-encode post))
                     (list "-L"))
                 (list "--" url))
         :input cfg
         :timeout (+ timeout 2)
         :output-limit (* 8 1024 1024)
         :error-limit 16384)
      (unless (zerop exit-code)
        (error "HTTP ~A failed (exit ~D): ~A"
               (if post "POST" "GET") exit-code (subseq stderr 0 (min 160 (length stderr)))))
      (json:parse-json stdout))))

(defun %make-llm-temp-file (prefix &optional contents)
  "Create a private file for curl. The caller owns the returned pathname."
  ;; A dumped image may cache a build-only directory in UIOP. Use the live
  ;; TMPDIR and never try to create it. MKSTEMP also ensures owner-only
  ;; access before the first byte of a conversation is written.
  (flet ((create (dir)
           (sb-posix:mkstemp (concatenate 'string (sb-ext:native-namestring dir) prefix "XXXXXX"))))
    (let ((dir (ignore-errors (uiop:default-temporary-directory))))
      (multiple-value-bind (fd name)
          (if (and dir (uiop:absolute-pathname-p dir) (not (equal dir #P"/tmp/")))
              (handler-case (create dir)
                (sb-posix:syscall-error () (create #P"/tmp/")))
              (create #P"/tmp/"))
        (unwind-protect
             (progn
               (with-open-stream (out (sb-sys:make-fd-stream fd :output t :external-format :utf-8))
                 (setf fd nil) ; the stream now owns the descriptor
                 (when contents (write-string contents out)))
               (prog1 (sb-ext:parse-native-namestring name) (setf name nil)))
          (when fd (ignore-errors (sb-posix:close fd)))
          (when name (ignore-errors (sb-posix:unlink name))))))))

(defun %write-temp-json-body (json-str)
  (%make-llm-temp-file "generix-llm-" json-str))

(defun %read-curl-stream (proc line-fn cancel-fn)
  "Drain both pipes through process exit. Return completion and bounded stderr."
  (let ((out (sb-sys:fd-stream-fd (uiop:process-info-output proc)))
        (err (sb-sys:fd-stream-fd (uiop:process-info-error-output proc)))
        (chunk (make-array 16384 :element-type '(unsigned-byte 8)))
        (line (make-array 512 :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t))
        (detail (make-array 4096 :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (labels ((check-stop ()
               (when (and cancel-fn (funcall cancel-fn))
                 (return-from %read-curl-stream nil)))
             (decode (bytes)
               (sb-ext:octets-to-string bytes :external-format '(:utf-8 :replacement #\Replacement_Character)))
             (emit ()
               (funcall line-fn (decode line))
               (setf (fill-pointer line) 0)
               (check-stop))
             (read-chunk (fd)
               ;; A closed pipe polls as readable. READ returns zero at EOF
               ;; whereas LISTEN hides it. Reading bytes also keeps Stop
               ;; responsive while a multibyte character is incomplete.
               (when (and fd (sb-unix:unix-simple-poll fd :input 0))
                 (multiple-value-bind (n errno)
                     (sb-sys:with-pinned-objects (chunk)
                       (sb-unix:unix-read fd (sb-sys:vector-sap chunk) (length chunk)))
                   (cond (n n)
                         ((/= errno sb-unix:eintr) (error "Reading curl output failed (errno ~D)" errno)))))))
      (loop
        (check-stop)
        (let ((n (read-chunk out)))
          (when n
            (when (zerop n)
              (setf out nil)
              (when (plusp (length line)) (emit)))
            (dotimes (i n)
              (let ((byte (aref chunk i)))
                (cond ((= byte 10) (emit))
                      ((>= (length line) (* 8 1024 1024)) (error "Chat stream line exceeds 8 MiB"))
                      (t (vector-push-extend byte line))))))
          (let ((m (read-chunk err)))
            (when m
              (when (zerop m) (setf err nil))
              (dotimes (i (min m (- (array-total-size detail) (length detail))))
                (vector-push (aref chunk i) detail)))
            (unless (or n m)
              (when (and (not out) (not err) (not (uiop:process-alive-p proc)))
                (return (values t (decode detail))))
              (sleep 0.02))))))))

(defun %curl-stream-post (url body-json line-fn &key api-key cancel-fn on-error)
  "Stream POST BODY-JSON to URL via curl -sS -N --no-buffer using a private body file and -K - config.
Calls LINE-FN for each stdout line, terminating the subprocess immediately if CANCEL-FN returns true."
  (let ((body-path (%write-temp-json-body body-json))
        (proc nil))
    (unwind-protect
         (let* ((cfg (with-output-to-string (s)
                       (format s "header = \"Content-Type: application/json\"~%")
                       (when api-key
                         (format s "header = \"Authorization: Bearer ~A\"~%"
                                 (%curl-escape-config-value api-key)))))
                (argv (list "curl" "-q" "-sS" "-N" "--no-buffer" "--connect-timeout" "8"
                            "-X" "POST" "-K" "-"
                            "--data-binary" (format nil "@~A" (sb-ext:native-namestring body-path))
                            url)))
           (setf proc (uiop:launch-program argv
                                           :input :stream
                                           :output :stream
                                           :error-output :stream
                                           :external-format :utf-8))
           ;; Deliver config headers (including optional Bearer key) over stdin, then close stdin.
           (let ((in (uiop:process-info-input proc)))
             (write-string cfg in)
             (finish-output in)
             (close in))
           (multiple-value-bind (completed stderr) (%read-curl-stream proc line-fn cancel-fn)
             (when completed
               (let ((code (uiop:wait-process proc)))
                 (when (and (not (zerop code)) on-error)
                   (let ((detail (string-trim '(#\Space #\Newline #\Return) stderr)))
                     (funcall on-error (if (plusp (length detail))
                                           detail
                                           (format nil "Stream HTTP error (curl exit ~D)" code)))))))
             completed))
      (when proc
        (when (ignore-errors (uiop:process-alive-p proc))
          (ignore-errors (uiop:terminate-process proc :urgent t)))
        (ignore-errors (uiop:close-streams proc))
        (ignore-errors (uiop:wait-process proc)))
      (ignore-errors (delete-file body-path)))))

;;; ---------------------------------------------------------------------------
;;; 5. OpenAI-Compatible Backend (Avalon / llama.cpp / Open WebUI / Localhost)
;;; ---------------------------------------------------------------------------

(defclass openai-compat-llm-backend ()
  ((endpoint :initarg :endpoint :accessor backend-endpoint)
   (timeout :initarg :timeout :initform 6 :reader backend-timeout))
  (:documentation "OpenAI-compatible /v1 backend supporting Avalon llama-server, Open WebUI, and localhost."))

(defun %openai-chat-url (endpoint)
  (format nil "~A/chat/completions" (%endpoint-base-clean endpoint)))

(defun %openai-catalog (data)
  "Return selectable IDs, loaded IDs and IDs still starting on a router."
  (let ((items (or (json:json-field data "data") (json:json-field data "models") data))
        (names nil) (loaded nil) (starting nil))
    (when (typep items 'simple-vector)
      (loop for item across items
            for id = (if (stringp item) item
                         (or (json:json-field item "id") (json:json-field item "name")))
            for state = (json:json-field (json:json-field item "status") "value")
            when (and (stringp id) (plusp (length id)) (not (equal state "incomplete")))
              do (push id names)
                 (cond ((equal state "loaded") (push id loaded))
                       ((member state '("loading" "downloading") :test #'equal)
                        (push id starting)))))
    (values (nreverse names) (nreverse loaded) (nreverse starting))))

(defmethod llm-list-models ((backend openai-compat-llm-backend))
  (let ((ep (backend-endpoint backend)))
    (%openai-catalog
     (%http-json (format nil "~A/models" (%endpoint-base-clean ep))
                 :api-key (%read-endpoint-api-key ep) :timeout (backend-timeout backend)))))

(defun %llama-props (backend)
  (let ((ep (backend-endpoint backend)))
    (unless (eq (endpoint-kind ep) :open-webui)
      (%http-json (format nil "~A/props" (%endpoint-root-url ep))
                  :api-key (%read-endpoint-api-key ep) :timeout (min 4 (backend-timeout backend))))))

(defmethod llm-load-model ((backend t) model)
  (declare (ignore model))
  (error "This endpoint does not support preloading."))

(defmethod llm-load-model ((backend openai-compat-llm-backend) model)
  ;; A /v1/models listing alone does not imply management access. In particular,
  ;; Avalon's -m launchers serve one alias and have no /models/load route.
  (unless (equal "router" (json:json-field (%llama-props backend) "role"))
    (error "Only llama.cpp router mode supports /models/load."))
  (let* ((ep (backend-endpoint backend))
         (reply (%http-json (format nil "~A/models/load" (%endpoint-root-url ep))
                            :api-key (%read-endpoint-api-key ep) :timeout 120
                            :post (list (cons "model" model)))))
    (unless (eq t (json:json-field reply "success"))
      (error "Router rejected the load request."))
    t))

(defun %format-ctx-k (ctx)
  (cond
    ((not (and (integerp ctx) (plusp ctx))) nil)
    ((>= ctx 1024) (format nil "~DK ctx" (round ctx 1024)))
    (t (format nil "~D ctx" ctx))))

(defun %format-vram-gb (vram-mb)
  (when (and (numberp vram-mb) (plusp vram-mb))
    (format nil "~,1F GiB" (/ vram-mb 1024.0f0))))

(defmethod llm-probe-telemetry ((backend openai-compat-llm-backend))
  (multiple-value-bind (models loaded starting)
      (handler-case (llm-list-models backend) (error () nil))
    (let* ((ep (backend-endpoint backend))
           (props (ignore-errors (%llama-props backend)))
           (router (equal "router" (json:json-field props "role")))
           (alias (json:json-field props "model_alias"))
           (single (and (not router) (stringp alias) (plusp (length alias))))
           (slots (when single
                    (ignore-errors
                      (%http-json (format nil "~A/slots" (%endpoint-root-url ep))
                                  :api-key (%read-endpoint-api-key ep)
                                  :timeout (min 4 (backend-timeout backend))))))
           (online (or (not (null models)) (hash-table-p props)))
           (ctx (json:json-field (json:json-field props "default_generation_settings") "n_ctx"))
           (busy nil))
      (when (vectorp slots)
        (loop for slot across slots do
          (unless ctx (setf ctx (json:json-field slot "n_ctx")))
          (when (eq t (json:json-field slot "is_processing")) (setf busy t))))
      (list :online-p online
            :available-models (or models (when single (list alias)))
            :loaded-models (cond (router loaded) (single (list alias)))
            :loading-models (when router starting)
            :load-mode (cond (router :router) (single :single) (t :on-send))
            :ctx-size ctx :busy-p busy
            :status-text
            (if online
                (format nil "~{~A~^ · ~}"
                        (remove nil (list (if busy "BUSY" "ONLINE") (%format-ctx-k ctx)
                                          (when models (format nil "~D model~:P" (length models))))))
                "OFFLINE")))))

(defmethod llm-stream-chat ((backend openai-compat-llm-backend) messages
                            &key model system-prompt (temperature 0.7) (max-tokens 2048)
                                 on-token on-thinking on-done on-error cancel-fn)
  (let* ((ep (backend-endpoint backend))
         (key (%read-endpoint-api-key ep))
         (use-model (or model (endpoint-default-model ep) "default"))
         (payload (list (cons "model" use-model)
                        (cons "messages" (%format-openai-messages messages system-prompt))
                        (cons "stream" t)
                        (cons "temperature" (float temperature 1.0d0))
                        (cons "max_tokens" max-tokens)))
         (filter (make-%think-filter))
         (start-rt (get-internal-real-time))
         (chunk-count 0)
         (tok-per-sec nil)
         (ptok nil)
         (ctok nil)
         (errored nil))
    (let ((completed
            (%curl-stream-post
             (%openai-chat-url ep)
             (llm-json-encode payload)
             (lambda (line)
               (let ((ev (parse-openai-sse-line line)))
                 (when ev
                   (cond
                     ((getf ev :error)
                      (setf errored t)
                      (when on-error (funcall on-error (getf ev :error))))
                     ((getf ev :done) nil)
                     (t
                      (when (getf ev :tok-per-sec) (setf tok-per-sec (getf ev :tok-per-sec)))
                      (when (getf ev :prompt-tokens) (setf ptok (getf ev :prompt-tokens)))
                      (when (getf ev :completion-tokens) (setf ctok (getf ev :completion-tokens)))
                      (when (getf ev :thinking)
                        (incf chunk-count)
                        (when on-thinking (funcall on-thinking (getf ev :thinking))))
                      (when (getf ev :content)
                        (incf chunk-count)
                        (%think-filter-feed filter (getf ev :content) on-token on-thinking)))))))
             :api-key key
             :cancel-fn cancel-fn
             :on-error (lambda (err)
                         (setf errored t)
                         (when on-error (funcall on-error err))))))
      (%think-filter-flush filter on-token on-thinking)
      (unless errored
        (let* ((elapsed (/ (max 1 (- (get-internal-real-time) start-rt))
                           (float internal-time-units-per-second 1.0d0)))
               (est-ctok (or ctok chunk-count))
               (tps (or tok-per-sec (when (plusp est-ctok) (float (/ est-ctok elapsed) 1.0f0)))))
          (when on-done
            (funcall on-done (list :model use-model
                                   :tok-per-sec tps
                                   :prompt-tokens ptok
                                   :completion-tokens est-ctok
                                   :cancelled-p (not completed)))))))))

;;; ---------------------------------------------------------------------------
;;; 6. Ollama Native Backend (/api/tags, /api/ps, /api/chat NDJSON)
;;; ---------------------------------------------------------------------------

(defclass ollama-llm-backend ()
  ((endpoint :initarg :endpoint :accessor backend-endpoint)
   (timeout :initarg :timeout :initform 6 :reader backend-timeout))
  (:documentation "Native Ollama HTTP/NDJSON backend with live /api/ps VRAM telemetry and vision images."))

(defmethod llm-list-models ((backend ollama-llm-backend))
  (let* ((ep (backend-endpoint backend))
         (url (format nil "~A/api/tags" (%endpoint-base-clean ep)))
         (data (%http-json url :api-key (%read-endpoint-api-key ep) :timeout (backend-timeout backend)))
         (models (and (hash-table-p data) (json:json-field data "models"))))
    (when (vectorp models)
      (loop for m across models
            for name = (and (hash-table-p m) (json:json-field m "name"))
            when (and (stringp name) (plusp (length name))) collect name))))

(defmethod llm-load-model ((backend ollama-llm-backend) model)
  ;; An empty, non-streaming generation loads an installed tag without a turn.
  (let* ((ep (backend-endpoint backend))
         (reply (%http-json (format nil "~A/api/generate" (%endpoint-base-clean ep))
                            :api-key (%read-endpoint-api-key ep) :timeout 120
                            :post (list (cons "model" model) (cons "stream" :false)))))
    (unless (eq t (json:json-field reply "done"))
      (error "Ollama did not confirm preloading."))
    t))

(defmethod llm-probe-telemetry ((backend ollama-llm-backend))
  (let* ((ep (backend-endpoint backend))
         (base (%endpoint-base-clean ep))
         (timeout (min 4 (backend-timeout backend)))
         (ps (ignore-errors (%http-json (format nil "~A/api/ps" base)
                                         :api-key (%read-endpoint-api-key ep) :timeout timeout)))
         (models (ignore-errors (llm-list-models backend)))
         (online (or (hash-table-p ps) (not (null models))))
         (loaded nil)
         (vram-bytes 0)
         (ctx nil))
    (when (hash-table-p ps)
      (let ((arr (json:json-field ps "models")))
        (when (vectorp arr)
          (loop for m across arr
                when (hash-table-p m) do
                  (let ((name (json:json-field m "name"))
                        (sv (json:json-field m "size_vram"))
                        (cl (json:json-field m "context_length")))
                    (when (stringp name) (push name loaded))
                    (when (integerp sv) (incf vram-bytes sv))
                    (when (and (null ctx) (integerp cl)) (setf ctx cl)))))))
    (setf loaded (nreverse loaded))
    (let* ((vram-mb (when (plusp vram-bytes) (round vram-bytes (* 1024 1024))))
           (status
             (cond
               ((not online) "OFFLINE")
               ((plusp (length loaded))
                (let ((parts (remove nil (list (%format-vram-gb vram-mb)
                                               (%format-ctx-k ctx)
                                               (format nil "~D loaded" (length loaded))))))
                  (format nil "~{~A~^ · ~}" parts)))
               (t "ONLINE · idle"))))
      (list :online-p online :load-mode :ollama :available-models models
            :loaded-models loaded
            :vram-mb vram-mb
            :ctx-size ctx
            :busy-p nil
            :status-text status))))

(defmethod llm-stream-chat ((backend ollama-llm-backend) messages
                            &key model system-prompt (temperature 0.7) (max-tokens 2048)
                                 on-token on-thinking on-done on-error cancel-fn)
  (let* ((ep (backend-endpoint backend))
         (use-model (or model (endpoint-default-model ep) "qwen3.8:27b-unsloth"))
         (url (format nil "~A/api/chat" (%endpoint-base-clean ep)))
         (payload (list (cons "model" use-model)
                        (cons "messages" (%format-ollama-messages messages system-prompt))
                        (cons "stream" t)
                        (cons "options" (list (cons "temperature" (float temperature 1.0d0))
                                              (cons "num_predict" max-tokens)))))
         (filter (make-%think-filter))
         (tok-per-sec nil)
         (ptok nil)
         (ctok nil)
         (errored nil))
    (let ((completed
            (%curl-stream-post
             url
             (llm-json-encode payload)
             (lambda (line)
               (let ((ev (parse-ollama-ndjson-line line)))
                 (when ev
                   (cond
                     ((getf ev :error)
                      (setf errored t)
                      (when on-error (funcall on-error (getf ev :error))))
                     (t
                      (when (getf ev :tok-per-sec) (setf tok-per-sec (getf ev :tok-per-sec)))
                      (when (getf ev :prompt-tokens) (setf ptok (getf ev :prompt-tokens)))
                      (when (getf ev :completion-tokens) (setf ctok (getf ev :completion-tokens)))
                      (when (getf ev :thinking)
                        (when on-thinking (funcall on-thinking (getf ev :thinking))))
                      (when (getf ev :content)
                        (%think-filter-feed filter (getf ev :content) on-token on-thinking)))))))
             :api-key (%read-endpoint-api-key ep)
             :cancel-fn cancel-fn
             :on-error (lambda (err)
                         (setf errored t)
                         (when on-error (funcall on-error err))))))
      (%think-filter-flush filter on-token on-thinking)
      (unless errored
        (when on-done
          (funcall on-done (list :model use-model
                                 :tok-per-sec tok-per-sec
                                 :prompt-tokens ptok
                                 :completion-tokens ctok
                                 :cancelled-p (not completed))))))))

;;; ---------------------------------------------------------------------------
;;; 7. Deterministic In-Memory Mock Backend (Zero-Network Headless Testing)
;;; ---------------------------------------------------------------------------

(defclass mock-llm-backend ()
  ((endpoint :initarg :endpoint
             :initform (make-llm-endpoint
                        :id :mock
                        :name "Mock Studio (offline)"
                        :kind :mock
                        :base-url "mock://local"
                        :default-model "qwen4-35b-a3b-avalon")
             :accessor backend-endpoint)
   (models :initarg :models
           :initform '("qwen4-35b-a3b-avalon" "qwen3.8:27b-unsloth" "gemma4:26b-vision-q4_0")
           :accessor mock-models)
   (sync-p :initarg :sync-p :initform t :accessor mock-sync-p)
   (chunk-delay-s :initarg :chunk-delay-s :initform 0.0 :accessor mock-chunk-delay-s)
   (last-request :initform nil :accessor mock-last-request))
  (:documentation "Deterministic offline LLM backend with simulated telemetry, <think> reasoning,
fenced Common Lisp code blocks, vision attachment handling, and mid-stream cancellation."))

(defmethod llm-list-models ((backend mock-llm-backend))
  (copy-list (mock-models backend)))

(defmethod llm-probe-telemetry ((backend mock-llm-backend))
  (list :online-p t
        :loaded-models (list (first (mock-models backend)))
        :vram-mb 15053
        :ctx-size 262144
        :busy-p nil
        :status-text "14.7 GiB VRAM · 256K ctx · 171 tok/s"))

(defun %mock-reply-chunks (messages model)
  (let* ((last-user (find :user messages :key #'message-role :from-end t))
         (prompt (if last-user (message-content last-user) ""))
         (atts (and last-user (message-attachments last-user)))
         (images (remove-if-not (lambda (a) (eq (first a) :image)) atts))
         (buffers (remove-if-not (lambda (a) (eq (first a) :buffer)) atts))
         (vision-note (if images
                          (format nil "~%I also inspected ~D attached image~P (~A) encoded as Base64 data URI."
                                  (length images) (length images) (second (first images)))
                          ""))
         (buf-note (if buffers
                       (format nil "~%Reviewed attached Workbench buffer `~A`." (second (first buffers)))
                       "")))
    (list
     "<think>"
     (format nil "Analyzing request for ~A: ~S.~%" model (subseq prompt 0 (min 64 (length prompt))))
     "Checking zero-allocation layout constraints and constructing a runnable Common Lisp snippet."
     "</think>"
     (format nil "Here is a concise Generix-native response from **~A**.~A~A~%~%" model vision-note buf-note)
     (format nil "Review this snippet in **Workbench**. **Eval** runs trusted Lisp in your desktop process.~%~%")
     "```lisp" (string #\Newline)
     "(let ((samples '(168 171 174 171)))" (string #\Newline)
     "  (list :mean (/ (reduce #'+ samples) (length samples))" (string #\Newline)
     "        :peak (reduce #'max samples)))" (string #\Newline)
     "```" (string #\Newline)
     (string #\Newline)
     "Everything stays local, branchable, and inspectable as first-class CLOS presentations.")))

(defmethod llm-stream-chat ((backend mock-llm-backend) messages
                            &key model system-prompt (temperature 0.7) (max-tokens 2048)
                                 on-token on-thinking on-done on-error cancel-fn)
  (declare (ignore on-error))
  (let* ((use-model (or model (first (mock-models backend)) "qwen4-35b-a3b-avalon"))
         (chunks (%mock-reply-chunks messages use-model))
         (filter (make-%think-filter))
         (cancelled nil)
         (emitted 0))
    (setf (mock-last-request backend)
          (list :model use-model :system-prompt system-prompt
                :temperature temperature :max-tokens max-tokens
                :message-count (length messages)
                :openai-payload (%format-openai-messages messages system-prompt)
                :ollama-payload (%format-ollama-messages messages system-prompt)))
    (dolist (ch chunks)
      (when (and cancel-fn (funcall cancel-fn))
        (setf cancelled t)
        (return))
      (when (plusp (mock-chunk-delay-s backend))
        (sleep (mock-chunk-delay-s backend)))
      (when (and cancel-fn (funcall cancel-fn))
        (setf cancelled t)
        (return))
      (incf emitted)
      (%think-filter-feed filter ch on-token on-thinking))
    (%think-filter-flush filter on-token on-thinking)
    (when on-done
      (funcall on-done (list :model use-model
                             :tok-per-sec 171.4f0
                             :prompt-tokens (+ 42 (* 12 (length messages)))
                             :completion-tokens (+ 28 (* 9 emitted))
                             :cancelled-p cancelled)))))

(defun make-backend-for-endpoint (endpoint)
  "Construct the appropriate LLM-BACKEND-PROTOCOL implementation for ENDPOINT."
  (ecase (endpoint-kind endpoint)
    (:mock (make-instance 'mock-llm-backend :endpoint endpoint))
    (:ollama (make-instance 'ollama-llm-backend :endpoint endpoint))
    ((:openai-compat :open-webui)
     (make-instance 'openai-compat-llm-backend :endpoint endpoint))))

(defvar *llm-backend* nil
  "Optional default LLM backend override (e.g. a MOCK-LLM-BACKEND in tests).")

(defvar *llm-endpoints* nil
  "Optional custom list of LLM-ENDPOINT instances. Defaults to *DEFAULT-LLM-ENDPOINTS*.")

;;; ---------------------------------------------------------------------------
;;; 8. Optional Kokoro TTS Read-Aloud Helper (bc250-1:8880)
;;; ---------------------------------------------------------------------------

(defvar *llm-tts-url* "http://192.168.1.67:8880/v1/audio/speech"
  "Optional OpenAI-compatible Kokoro TTS speech endpoint (bc250-1:8880).")

(defvar *llm-tts-voice* "af_heart"
  "Default voice name for Kokoro TTS read-aloud.")

(defvar *llm-tts-command-fn* nil
  "Optional test hook (TEXT URL VOICE) replacing async curl + audio playback.")

(defun %find-audio-player ()
  (or (and (find-executable-in-path "pw-play") "pw-play")
      (and (find-executable-in-path "aplay") "aplay")))

(defun llm-speak-text (text &key (url *llm-tts-url*) (voice *llm-tts-voice*) on-done on-error)
  "Read TEXT aloud asynchronously via Kokoro TTS (URL) + pw-play/aplay if available.
Gracefully no-ops/notifies if no audio player or TTS server is reachable."
  (let ((clean (string-trim '(#\Space #\Tab #\Newline #\Return) (or text ""))))
    (when (zerop (length clean))
      (when on-error (funcall on-error "Nothing to speak"))
      (return-from llm-speak-text nil))
    (when *llm-tts-command-fn*
      (funcall *llm-tts-command-fn* clean url voice)
      (when on-done (funcall on-done "Spoken via TTS hook"))
      (return-from llm-speak-text t))
    (let ((player (%find-audio-player)))
      (unless player
        (let ((msg "TTS unavailable: neither pw-play nor aplay found"))
          (when on-error (funcall on-error msg))
          (return-from llm-speak-text nil)))
      (let* ((clipped (subseq clean 0 (min 2400 (length clean))))
             (payload (llm-json-encode
                       (list (cons "model" "kokoro")
                             (cons "voice" (or voice "af_heart"))
                             (cons "response_format" "wav")
                             (cons "input" clipped)))))
        (async:submit-async-job
         (lambda ()
           (let ((wav-path nil))
             (unwind-protect
                  (progn
                    (setf wav-path (%make-llm-temp-file "generix-tts-"))
                    (multiple-value-bind (_out stderr code)
                        (async:run-bounded-command
                         (list "curl" "-fsSL" "--max-time" "15"
                               "-X" "POST" "-H" "Content-Type: application/json"
                               "-d" payload "-o" (sb-ext:native-namestring wav-path) url)
                         :timeout 18)
                      (declare (ignore _out))
                      (if (not (zerop code))
                          (when on-error
                            (funcall on-error (format nil "TTS endpoint unreachable (exit ~D): ~A"
                                                      code (subseq stderr 0 (min 80 (length stderr))))))
                          (progn
                            (async:run-bounded-command
                             (list player (sb-ext:native-namestring wav-path))
                             :timeout 120)
                            (when on-done (funcall on-done "Finished TTS playback"))))))
               (when (and wav-path (probe-file wav-path))
                 (ignore-errors (delete-file wav-path))))))
         :name "LLM Studio Kokoro TTS")
        t))))
