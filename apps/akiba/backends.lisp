;;;; Akiba Backends — Canopy REST API (domain=JP), Frankfurter FX, chungus2 Avalon
;;;; EN<->JP + Qwen4 Vision OCR, bounded curl HTTPS helpers, and deterministic offline Mock.
;;;;
;;;; Explicit non-Lisp exception: invokes `curl` via generix.async:run-bounded-command
;;;; (strict argv vector, zero shell interpolation, API key passed via stdin/header without logging).

(in-package #:generix.akiba)

;;; ---------------------------------------------------------------------------
;;; 1. Pure-CL JSON Serializer, URL Encoder & Base64 Encoder
;;; ---------------------------------------------------------------------------

(defun %akiba-url-encode (text)
  "Percent-encode UTF-8 TEXT for URL query parameters."
  (let ((bytes (sb-ext:string-to-octets (or text "") :external-format :utf-8)))
    (with-output-to-string (out)
      (loop for b across bytes do
        (if (or (<= #x30 b #x39) (<= #x41 b #x5a) (<= #x61 b #x7a)
                (member b '(#x2d #x2e #x5f #x7e)))
            (write-char (code-char b) out)
            (format out "%~2,'0X" b))))))

(defun %akiba-json-write-string (str out)
  (write-char #\" out)
  (loop for ch across (or str "")
        for code = (char-code ch) do
          (cond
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

(defun %akiba-json-alist-p (obj)
  (let ((len (ignore-errors (list-length obj))))
    (and len (plusp len)
         (every (lambda (x) (and (consp x) (stringp (car x)))) obj))))

(defun %akiba-json-write (obj out)
  (cond
    ((or (null obj) (eq obj :null)) (write-string "null" out))
    ((eq obj t) (write-string "true" out))
    ((eq obj :false) (write-string "false" out))
    ((eq obj :empty-array) (write-string "[]" out))
    ((stringp obj) (%akiba-json-write-string obj out))
    ((integerp obj)
     (let ((*print-base* 10) (*print-radix* nil))
       (format out "~D" obj)))
    ((realp obj)
     (let* ((*read-default-float-format* 'double-float)
            (*print-base* 10)
            (*print-radix* nil)
            (raw (prin1-to-string (float obj 1.0d0))))
       (write-string (map 'string (lambda (c) (if (find c "dDfFsSlLE") #\e c)) raw) out)))
    ((hash-table-p obj)
     (write-char #\{ out)
     (let ((i 0))
       (maphash (lambda (k v)
                  (when (plusp i) (write-char #\, out))
                  (%akiba-json-write-string (if (stringp k) k (princ-to-string k)) out)
                  (write-char #\: out)
                  (%akiba-json-write v out)
                  (incf i))
                obj))
     (write-char #\} out))
    ((vectorp obj)
     (write-char #\[ out)
     (dotimes (i (length obj))
       (when (plusp i) (write-char #\, out))
       (%akiba-json-write (aref obj i) out))
     (write-char #\] out))
    ((%akiba-json-alist-p obj)
     (write-char #\{ out)
     (loop for (k . v) in obj for i from 0 do
       (when (plusp i) (write-char #\, out))
       (%akiba-json-write-string k out)
       (write-char #\: out)
       (%akiba-json-write v out))
     (write-char #\} out))
    ((consp obj)
     (write-char #\[ out)
     (loop for el in obj for i from 0 do
       (when (plusp i) (write-char #\, out))
       (%akiba-json-write el out))
     (write-char #\] out))
    (t (%akiba-json-write-string (princ-to-string obj) out))))

(defun %akiba-json-encode (obj)
  (with-output-to-string (out)
    (%akiba-json-write obj out)))

(defparameter +%b64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun %akiba-base64-encode (octets)
  "Encode an octet vector into standard Base64 string."
  (let* ((n (length octets))
         (out-len (* 4 (ceiling n 3)))
         (out (make-string out-len))
         (j 0))
    (loop for i from 0 below n by 3 do
      (let* ((b0 (aref octets i))
             (b1 (if (< (+ i 1) n) (aref octets (+ i 1)) 0))
             (b2 (if (< (+ i 2) n) (aref octets (+ i 2)) 0))
             (triple (logior (ash b0 16) (ash b1 8) b2)))
        (setf (char out j) (char +%b64-alphabet+ (ldb (byte 6 18) triple))
              (char out (+ j 1)) (char +%b64-alphabet+ (ldb (byte 6 12) triple))
              (char out (+ j 2)) (if (< (+ i 1) n)
                                     (char +%b64-alphabet+ (ldb (byte 6 6) triple))
                                     #\=)
              (char out (+ j 3)) (if (< (+ i 2) n)
                                     (char +%b64-alphabet+ (ldb (byte 6 0) triple))
                                     #\=))
        (incf j 4)))
    out))

(defun %jget (obj &rest keys)
  "Walk nested JSON hash tables by string KEYS, returning NIL if any segment is missing."
  (let ((cur obj))
    (dolist (k keys cur)
      (if (hash-table-p cur)
          (setf cur (gethash k cur))
          (return nil)))))

(defun %jlist (vec-or-list)
  (cond
    ((vectorp vec-or-list) (coerce vec-or-list 'list))
    ((listp vec-or-list) vec-or-list)
    (t nil)))

(defun %strip-fences (text)
  "Strip optional reasoning tags, model channel headers, and markdown fences from LLM output."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) (or text "")))
         (t-end (search "</think>" s)))
    (when t-end
      (setf s (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (subseq s (+ t-end 8)))))
    (let ((u-msg (search "to=user<|message|>" s)))
      (when u-msg
        (setf s (string-trim '(#\Space #\Tab #\Newline #\Return)
                             (subseq s (+ u-msg 18))))))
    (let ((eot (search "<|eot|>" s)))
      (when eot (setf s (subseq s 0 eot))))
    (when (and (>= (length s) 3) (string= "```" s :end2 3))
      (let ((nl (position #\Newline s)))
        (when nl (setf s (subseq s (1+ nl))))))
    (let ((close (search "```" s :from-end t)))
      (when (and close (>= close (- (length s) 5)))
        (setf s (subseq s 0 close))))
    (string-trim '(#\Space #\Tab #\Newline #\Return) s)))

(defun %parse-json-array-lenient (raw)
  "Parse RAW as a JSON array, falling back to the outer [...] slice if prose surrounds it."
  (let ((clean (%strip-fences raw)))
    (or (ignore-errors (json:parse-json clean))
        (let ((a (position #\[ clean))
              (b (position #\] clean :from-end t)))
          (when (and a b (< a b))
            (ignore-errors (json:parse-json (subseq clean a (1+ b)))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Canopy API Key Reader (Never Logs or Prints Key Material)
;;; ---------------------------------------------------------------------------

(defun akiba-read-api-key ()
  "Read the Canopy API key from ~/.config/generix/canopy-api-key (or ~/.canopy-api),
or AKIBA_CANOPY_API_KEY env var. Returns the trimmed key string or NIL."
  (let ((env-key (uiop:getenv "AKIBA_CANOPY_API_KEY")))
    (when (and (stringp env-key) (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) env-key))))
      (return-from akiba-read-api-key
        (string-trim '(#\Space #\Tab #\Newline #\Return) env-key))))
  (let ((home (user-homedir-pathname)))
    (dolist (rel *akiba-api-key-paths*)
      (let ((p (merge-pathnames rel home)))
        (when (probe-file p)
          (let* ((raw (ignore-errors (uiop:read-file-string p)))
                 (trimmed (and (stringp raw)
                               (string-trim '(#\Space #\Tab #\Newline #\Return) raw))))
            (when (and trimmed (plusp (length trimmed)))
              (return-from akiba-read-api-key trimmed))))))
    nil))

;;; ---------------------------------------------------------------------------
;;; 3. Bounded Curl HTTP Helpers
;;; ---------------------------------------------------------------------------

(defun %akiba-http-get-json (url &key (timeout 18) headers (https-only t))
  "Perform a bounded curl GET returning parsed JSON. Never prints header values on error."
  (let* ((tsec (max 2 timeout))
         (argv (append (list "curl" "-fsSL" "--globoff"
                             "--max-time" (format nil "~D" tsec)
                             "-H" "Accept: application/json"
                             "-H" "User-Agent: Generix-Akiba/0.1")
                       (when https-only
                         (list "--proto" "=https" "--proto-redir" "=https"))
                       (loop for (k . v) in headers
                             append (list "-H" (format nil "~A: ~A" k v)))
                       (list url))))
    (multiple-value-bind (stdout stderr exit-code)
        (async:run-bounded-command argv
                                   :timeout (+ tsec 4)
                                   :output-limit (* 6 1024 1024)
                                   :error-limit 8192)
      (unless (zerop exit-code)
        (error "Akiba HTTP GET failed (exit ~D): ~A"
               exit-code (subseq stderr 0 (min 140 (length stderr)))))
      (json:parse-json stdout))))

(defun %akiba-http-post-json (url body-string &key (timeout 25) headers)
  "Perform a bounded curl POST with JSON BODY-STRING via temp file (avoids argv length limits)."
  (let* ((tsec (max 2 timeout))
         (tmp (merge-pathnames
               (format nil "akiba-post-~D-~D.json" (get-universal-time) (random 1000000))
               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (s tmp :direction :output :if-exists :supersede
                                  :external-format :utf-8)
             (write-string body-string s))
           (let* ((argv (append (list "curl" "-fsSL" "--globoff"
                                      "-X" "POST"
                                      "--max-time" (format nil "~D" tsec)
                                      "-H" "Content-Type: application/json"
                                      "-H" "Accept: application/json"
                                      "--data-binary" (format nil "@~A" (uiop:native-namestring tmp)))
                                (loop for (k . v) in headers
                                      append (list "-H" (format nil "~A: ~A" k v)))
                                (list url))))
             (multiple-value-bind (stdout stderr exit-code)
                 (async:run-bounded-command argv
                                            :timeout (+ tsec 4)
                                            :output-limit (* 4 1024 1024)
                                            :error-limit 8192)
               (unless (zerop exit-code)
                 (error "Akiba HTTP POST failed (exit ~D): ~A"
                        exit-code (subseq stderr 0 (min 140 (length stderr)))))
               (json:parse-json stdout))))
      (ignore-errors (when (probe-file tmp) (delete-file tmp))))))

;;; ---------------------------------------------------------------------------
;;; 4. Glossary Pre-Expansion & Canopy JSON Parsers
;;; ---------------------------------------------------------------------------

(defun %glossary-expand-english (query)
  "Apply local hobby/retro glossary substitutions to QUERY as a deterministic fallback/hint."
  (let ((out (string-downcase (string-trim '(#\Space #\Tab) (or query "")))))
    (dolist (pair *akiba-glossary* out)
      (let* ((en (car pair))
             (jp (cdr pair))
             (pos (search en out :test #'char-equal)))
        (when pos
          (setf out (concatenate 'string
                                 (subseq out 0 pos)
                                 jp
                                 (subseq out (+ pos (length en))))))))))

(defun %append-modifiers (jp-query modifiers)
  (let ((clean (string-trim '(#\Space #\Tab) (or jp-query ""))))
    (dolist (m modifiers clean)
      (when (and (stringp m) (plusp (length m))
                 (not (search m clean :test #'string=)))
        (setf clean (if (plusp (length clean))
                        (format nil "~A ~A" clean m)
                        m))))))

(defun %parse-canopy-search-item (ht)
  "Parse one item hash-table from Canopy /api/amazon/search into an AKIBA-ITEM."
  (let* ((asin (or (%jget ht "asin") ""))
         (title (or (%jget ht "title") ""))
         (price (%jget ht "price"))
         (pval (and (hash-table-p price) (%jget price "value")))
         (pcur (or (and (hash-table-p price) (%jget price "currency")) "JPY"))
         (pdisp (or (and (hash-table-p price) (%jget price "display")) ""))
         (rating (%jget ht "rating"))
         (rtotal (or (%jget ht "ratingsTotal") 0))
         (prime (%jget ht "isPrime"))
         (spon (%jget ht "sponsored"))
         (img-url (or (%jget ht "mainImageUrl") "")))
    (make-akiba-item
     :asin asin
     :jp-title title
     :en-title (if (contains-japanese-p title) "" title)
     :jpy-price (when (realp pval) (round pval))
     :currency pcur
     :price-display pdisp
     :rating (when (realp rating) (float rating 1.0f0))
     :ratings-total (if (integerp rtotal) rtotal 0)
     :is-prime (eq prime t)
     :sponsored-p (eq spon t)
     :url (if (plusp (length asin)) (clean-amazon-jp-url asin) (or (%jget ht "url") ""))
     :main-image-url img-url
     :image-urls (when (plusp (length img-url)) (list img-url))
     :detail-loaded-p nil)))

(defun %parse-canopy-specs (raw)
  "Normalize Canopy technicalSpecifications array/object into (KEY . VALUE) string pairs."
  (let ((pairs nil))
    (cond
      ((vectorp raw)
       (loop for entry across raw do
         (when (hash-table-p entry)
           (let ((n (or (%jget entry "name") (%jget entry "key")))
                 (v (or (%jget entry "value") "")))
             (when (and (stringp n) (plusp (length n)))
               (push (cons n (if (stringp v) v (princ-to-string v))) pairs))))))
      ((hash-table-p raw)
       (maphash (lambda (k v)
                  (push (cons (princ-to-string k) (princ-to-string v)) pairs))
                raw)))
    (nreverse pairs)))

(defun %parse-canopy-seller (raw)
  (cond
    ((stringp raw) raw)
    ((hash-table-p raw) (or (%jget raw "name") (%jget raw "title") ""))
    (t "")))

(defun %parse-canopy-product (ht &optional fallback-asin)
  "Parse Canopy /api/amazon/product payload into a detailed AKIBA-ITEM."
  (let* ((p (or (%jget ht "data" "amazonProduct") ht))
         (asin (or (%jget p "asin") fallback-asin ""))
         (title (or (%jget p "title") ""))
         (price (%jget p "price"))
         (pval (and (hash-table-p price) (%jget price "value")))
         (pcur (or (and (hash-table-p price) (%jget price "currency")) "JPY"))
         (pdisp (or (and (hash-table-p price) (%jget price "display")) ""))
         (main-img (or (%jget p "mainImageUrl") ""))
         (raw-imgs (remove-if-not #'stringp (%jlist (%jget p "imageUrls"))))
         (imgs (remove-duplicates
                (append (when (plusp (length main-img)) (list main-img)) raw-imgs)
                :test #'string= :from-end t))
         (bullets (remove-if-not #'stringp (%jlist (%jget p "featureBullets"))))
         (specs (%parse-canopy-specs (%jget p "technicalSpecifications")))
         (seller (%parse-canopy-seller (%jget p "seller")))
         (brand (%jget p "brand")))
    (when (and (stringp brand) (plusp (length brand))
               (not (assoc "Brand" specs :test #'string-equal)))
      (push (cons "Brand" brand) specs))
    (make-akiba-item
     :asin asin
     :jp-title title
     :en-title (if (contains-japanese-p title) "" title)
     :jpy-price (when (realp pval) (round pval))
     :currency pcur
     :price-display pdisp
     :rating (let ((r (%jget p "rating"))) (when (realp r) (float r 1.0f0)))
     :ratings-total (let ((rt (%jget p "ratingsTotal"))) (if (integerp rt) rt 0))
     :is-prime (eq (%jget p "isPrime") t)
     :is-new (eq (%jget p "isNew") t)
     :is-in-stock (not (eq (%jget p "isInStock") :false))
     :url (if (plusp (length asin)) (clean-amazon-jp-url asin) (or (%jget p "url") ""))
     :main-image-url (or (first imgs) main-img "")
     :image-urls imgs
     :seller seller
     :jp-bullets bullets
     :jp-specs specs
     :detail-loaded-p t)))

;;; ---------------------------------------------------------------------------
;;; 5. Live Backend (Canopy + Frankfurter + chungus2 Avalon)
;;; ---------------------------------------------------------------------------

(defclass live-akiba-backend (akiba-backend)
  ((canopy-base-url :initarg :canopy-base-url
                    :initform "https://rest.canopyapi.co"
                    :accessor backend-canopy-base-url)
   (fx-url :initarg :fx-url
           :initform "https://api.frankfurter.dev/v2/rate/usd/jpy"
           :accessor backend-fx-url)
   (avalon-url :initarg :avalon-url :initform nil :accessor backend-avalon-url)
   (avalon-model :initarg :avalon-model :initform nil :accessor backend-avalon-model)
   (discovered-model :initform nil :accessor %backend-discovered-model)
   (discovered-at :initform 0 :accessor %backend-discovered-at))
  (:documentation "Live production backend talking to Canopy REST (JP), Frankfurter FX, and chungus2 Avalon."))

(defun %live-translate-url (backend)
  (or *akiba-translate-url* (backend-avalon-url backend) *akiba-avalon-url*))

(defun %live-avalon-url (backend)
  (or (backend-avalon-url backend) *akiba-avalon-url*))

(defun %avalon-models-url (chat-url)
  (let ((pos (search "/chat/completions" chat-url)))
    (if pos
        (concatenate 'string (subseq chat-url 0 pos) "/models")
        "http://192.168.1.104:18190/v1/models")))

(defun %discover-model-for-url (backend url override-model)
  (or override-model
      (let* ((now (get-universal-time))
             (cached (%backend-discovered-model backend)))
        (if (and (consp cached)
                 (string= (car cached) url)
                 (<= (- now (%backend-discovered-at backend)) 60))
            (cdr cached)
            (let ((found
                    (ignore-errors
                      (let* ((resp (%akiba-http-get-json
                                    (%avalon-models-url url)
                                    :timeout 4 :https-only nil))
                             (data (%jlist (%jget resp "data")))
                             (models (%jlist (%jget resp "models")))
                             (first-d (first data))
                             (first-m (first models)))
                        (or (and (hash-table-p first-d) (%jget first-d "id"))
                            (and (hash-table-p first-m) (%jget first-m "name")))))))
              (when (and (stringp found) (plusp (length found)))
                (setf (%backend-discovered-model backend) (cons url found)
                      (%backend-discovered-at backend) now))
              (or found (and (consp cached) (cdr cached)) "qwen4-35b-a3b-avalon"))))))

(defun %avalon-chat-single (backend url override messages max-tokens temperature timeout)
  (let* ((model (%discover-model-for-url backend url override))
         (payload (list (cons "model" model)
                        (cons "messages" messages)
                        (cons "temperature" temperature)
                        (cons "max_tokens" max-tokens)
                        (cons "stream" :false)
                        (cons "chat_template_kwargs" (list (cons "enable_thinking" :false)))))
         (resp (%akiba-http-post-json url
                                      (%akiba-json-encode payload)
                                      :timeout timeout))
         (choices (%jlist (%jget resp "choices")))
         (first-c (first choices))
         (content (and first-c (%jget first-c "message" "content"))))
    (unless (and (stringp content) (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) content))))
      (error "LLM endpoint ~A returned empty content" url))
    (%strip-fences content)))

(defun %avalon-chat (backend messages &key (max-tokens 1536) (temperature 0.1d0) (timeout 28) (role :translate))
  "Call OpenAI-compatible chat completions (using *AKIBA-TRANSLATE-URL* for :TRANSLATE with automatic
fallback to *AKIBA-AVALON-URL* if unreachable, and *AKIBA-AVALON-URL* for :VISION)."
  (let* ((primary-url (if (eq role :vision) (%live-avalon-url backend) (%live-translate-url backend)))
         (fallback-url (%live-avalon-url backend))
         (primary-ov (if (eq role :vision)
                         (or (backend-avalon-model backend) *akiba-avalon-model*)
                         (or *akiba-translate-model* (backend-avalon-model backend) *akiba-avalon-model*)))
         (fallback-ov (or (backend-avalon-model backend) *akiba-avalon-model*)))
    (if (and (eq role :translate) (not (string= primary-url fallback-url)))
        (handler-case
            (%avalon-chat-single backend primary-url primary-ov messages max-tokens temperature timeout)
          (error ()
            (%avalon-chat-single backend fallback-url fallback-ov messages max-tokens temperature timeout)))
        (%avalon-chat-single backend primary-url primary-ov messages max-tokens temperature timeout))))

(defmethod akiba-fetch-fx ((backend live-akiba-backend))
  (handler-case
      (let* ((resp (%akiba-http-get-json (backend-fx-url backend) :timeout 10))
             (rate (or (%jget resp "rate")
                       (%jget resp "rates" "JPY"))))
        (if (and (realp rate) (> rate 20.0d0))
            (values (float rate 1.0d0) "Frankfurter")
            (values 154.0d0 "Fallback")))
    (error ()
      (values 154.0d0 "Fallback"))))

(defmethod akiba-expand-query ((backend live-akiba-backend) english-query &key modifiers)
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline) (or english-query "")))
         (glossary-jp (%append-modifiers (%glossary-expand-english trimmed) modifiers)))
    (when (zerop (length trimmed))
      (return-from akiba-expand-query (values "" nil t)))
    (when (contains-japanese-p trimmed)
      (let ((q (%append-modifiers trimmed modifiers)))
        (return-from akiba-expand-query (values q (list q) t))))
    (handler-case
        (let* ((sys "You translate English Amazon Japan shopping queries into natural Japanese search keywords. Return ONLY a JSON array of 3 concise Japanese search strings ordered best-first (use native Katakana/Kanji product names and model codes; no explanations).")
               (usr (format nil "English query: ~A~%Glossary hint: ~A~%Required Japanese modifiers: ~{~A~^ ~}"
                            trimmed glossary-jp modifiers))
               (raw (%avalon-chat backend
                                  (list (list (cons "role" "system") (cons "content" sys))
                                        (list (cons "role" "user") (cons "content" usr)))
                                  :max-tokens 1536 :timeout 22))
               (parsed (%parse-json-array-lenient raw))
               (strs (remove-if-not (lambda (s) (and (stringp s) (plusp (length s))))
                                    (%jlist parsed)))
               (with-mods (remove-duplicates
                           (mapcar (lambda (s) (%append-modifiers s modifiers)) strs)
                           :test #'string= :from-end t)))
          (if with-mods
              (values (first with-mods) with-mods t)
              (values glossary-jp (list glossary-jp) nil)))
      (error ()
        (values glossary-jp (list glossary-jp) nil)))))

(defmethod akiba-search-items ((backend live-akiba-backend) jp-query &key (page 1))
  (let ((key (akiba-read-api-key)))
    (unless key
      (error "Canopy API key not found (~{~A~^ or ~})" *akiba-api-key-paths*))
    (let* ((url (format nil "~A/api/amazon/search?searchTerm=~A&domain=JP&page=~D"
                        (backend-canopy-base-url backend)
                        (%akiba-url-encode jp-query)
                        (max 1 (or page 1))))
           (resp (%akiba-http-get-json url
                                       :timeout 24
                                       :headers (list (cons "API-KEY" key))))
           (pr (%jget resp "data" "amazonProductSearchResults" "productResults"))
           (raw-items (%jlist (and pr (%jget pr "results"))))
           (pinfo (and pr (%jget pr "pageInfo")))
           (has-next (eq (and pinfo (%jget pinfo "hasNextPage")) t))
           (items (mapcar #'%parse-canopy-search-item raw-items)))
      (make-akiba-search-result
       :query-jp jp-query
       :jp-variants (list jp-query)
       :items items
       :page (max 1 (or page 1))
       :has-next-p has-next
       :from-cache-p nil
       :translated-p nil))))

(defmethod akiba-fetch-product ((backend live-akiba-backend) asin)
  (let ((key (akiba-read-api-key)))
    (unless key
      (error "Canopy API key not found (~{~A~^ or ~})" *akiba-api-key-paths*))
    (let* ((url (format nil "~A/api/amazon/product?asin=~A&domain=JP"
                        (backend-canopy-base-url backend)
                        (%akiba-url-encode asin)))
           (resp (%akiba-http-get-json url
                                       :timeout 24
                                       :headers (list (cons "API-KEY" key)))))
      (%parse-canopy-product resp asin))))

(defun %translate-chunk (backend chunk)
  (let* ((sys "Translate each Japanese e-commerce string in the input JSON array into clear, concise natural English (preserve model numbers, edition tags, and condition notes like boxed/used/junk). Return ONLY a JSON array of the exact same length.")
         (raw (%avalon-chat backend
                            (list (list (cons "role" "system") (cons "content" sys))
                                  (list (cons "role" "user") (cons "content" (%akiba-json-encode chunk))))
                            :max-tokens 4096
                            :timeout 35))
         (parsed (%jlist (%parse-json-array-lenient raw))))
    (if (and (= (length parsed) (length chunk))
             (every #'stringp parsed))
        (values parsed t)
        (values chunk nil))))

(defmethod akiba-translate-texts ((backend live-akiba-backend) texts)
  (unless texts
    (return-from akiba-translate-texts (values nil t)))
  (let ((out nil)
        (all-ok t)
        (chunk-size 10))
    (loop for tail on texts by (lambda (l) (nthcdr chunk-size l))
          for chunk = (subseq tail 0 (min chunk-size (length tail))) do
            (handler-case
                (multiple-value-bind (res ok) (%translate-chunk backend chunk)
                  (unless ok (setf all-ok nil))
                  (setf out (nconc out (copy-list res))))
              (error ()
                (setf all-ok nil
                      out (nconc out (copy-list chunk))))))
    (values out all-ok)))

(defun %akiba-download-image-file (url cache-dir)
  "Download HTTPS image URL into CACHE-DIR and return local pathname, or NIL."
  (when (and (stringp url) (> (length url) 8)
             (string-equal "https://" url :end2 8))
    (ensure-directories-exist (uiop:ensure-directory-pathname cache-dir))
    (let* ((h (sxhash url))
           (ext (cond ((search ".png" url :test #'char-equal) "png")
                      ((search ".webp" url :test #'char-equal) "webp")
                      (t "jpg")))
           (dest (merge-pathnames (format nil "img-~16,'0X.~A" (logand h #xFFFFFFFFFFFFFFFF) ext)
                                  (uiop:ensure-directory-pathname cache-dir))))
      (unless (probe-file dest)
        (let ((tmp (merge-pathnames (format nil "img-~16,'0X.tmp" (logand h #xFFFFFFFFFFFFFFFF))
                                    (uiop:ensure-directory-pathname cache-dir))))
          (multiple-value-bind (_out _err code)
              (async:run-bounded-command
               (list "curl" "-fsSL" "--globoff"
                     "--proto" "=https" "--proto-redir" "=https"
                     "--max-time" "15"
                     "-o" (uiop:native-namestring tmp)
                     url)
               :timeout 18 :output-limit 1024 :error-limit 4096)
            (declare (ignore _out _err))
            (if (and (zerop code) (probe-file tmp))
                (rename-file tmp dest)
                (ignore-errors (when (probe-file tmp) (delete-file tmp)))))))
      (when (probe-file dest) dest))))

(defmethod akiba-fetch-image ((backend live-akiba-backend) url cache-dir)
  (let ((path (%akiba-download-image-file url cache-dir)))
    (when path
      (ignore-errors (img:load-image-file path)))))

(defmethod akiba-vision-ocr ((backend live-akiba-backend) image-url &key image-path)
  (handler-case
      (let* ((path (or (and image-path (probe-file image-path))
                       (%akiba-download-image-file
                        image-url
                        (merge-pathnames "akiba-ocr/" (uiop:temporary-directory)))))
             (im (and path (img:load-image-file path))))
        (unless im
          (return-from akiba-vision-ocr (values "Image unavailable for Vision OCR." nil)))
        (let* ((png-bytes (img:encode-rgba-png (img:image-rgba im)
                                               (img:image-width im)
                                               (img:image-height im)))
               (data-uri (concatenate 'string "data:image/png;base64," (%akiba-base64-encode png-bytes)))
               (content-parts
                 (list (list (cons "type" "text")
                             (cons "text" "Read any Japanese text, dimensions, voltage, compatibility, or box contents in this Amazon Japan product image and summarize concisely in English bullet points."))
                       (list (cons "type" "image_url")
                             (cons "image_url" (list (cons "url" data-uri))))))
               (reply (%avalon-chat backend
                                    (list (list (cons "role" "user") (cons "content" content-parts)))
                                    :max-tokens 512 :timeout 30 :role :vision)))
          (values reply t)))
    (error (e)
      (values (format nil "Vision OCR unavailable (~A)" e) nil))))

;;; ---------------------------------------------------------------------------
;;; 6. Deterministic Offline Mock Backend (Zero-Network Testing & Self-Check)
;;; ---------------------------------------------------------------------------

(defclass mock-akiba-backend (akiba-backend)
  ((avalon-online-p :initarg :avalon-online-p :initform t :accessor mock-avalon-online-p
                    :documentation "Toggle NIL to test graceful fallback when chungus2 Avalon is offline.")
   (fx-rate :initarg :fx-rate :initform 154.2d0 :accessor mock-fx-rate)
   (canopy-call-count :initform 0 :accessor mock-canopy-call-count
                      :documentation "Counter of live Canopy search/product calls made against this mock."))
  (:documentation "Deterministic offline fixture backend for Akiba tests, screenshots, and self-checks."))

(defun %make-mock-thumb (r g b)
  "Synthesize a crisp 64x64 RGBA product placeholder image with a framed handheld silhouette."
  (let* ((w 64) (h 64)
         (buf (make-array (* w h 4) :element-type '(unsigned-byte 8) :initial-element 255)))
    (dotimes (y h)
      (dotimes (x w)
        (let* ((off (* 4 (+ (* y w) x)))
               (body-p (and (<= 14 x 49) (<= 8 y 55)))
               (screen-p (and (<= 19 x 44) (<= 13 y 33)))
               (btn-p (or (and (<= 20 x 26) (<= 41 y 47))
                          (and (<= 38 x 43) (<= 39 y 44))))
               (cr (cond (screen-p 42) (btn-p 28) (body-p r) (t (ash r -2))))
               (cg (cond (screen-p 68) (btn-p 28) (body-p g) (t (ash g -2))))
               (cb (cond (screen-p 46) (btn-p 34) (body-p b) (t (ash b -2)))))
          (setf (aref buf off) cr
                (aref buf (+ off 1)) cg
                (aref buf (+ off 2)) cb
                (aref buf (+ off 3)) 255))))
    (img:make-generix-image w h buf :format :rgba :name "mock-thumb")))

(defun %mock-fixture-items ()
  (list
   (make-akiba-item
    :asin "B000034DN7"
    :jp-title "ゲームボーイ カラー (ブルー)【メーカー生産終了】"
    :en-title ""
    :jpy-price 13180
    :price-display "￥13,180"
    :rating 3.7f0 :ratings-total 91
    :is-prime nil :sponsored-p nil :is-new t :is-in-stock t
    :main-image-url "mock://img/gbc-blue-1"
    :image-urls '("mock://img/gbc-blue-1" "mock://img/gbc-blue-2" "mock://img/gbc-blue-spec")
    :seller "Retro Akiba Direct JP"
    :jp-bullets '("画面：TFT液晶ディスプレイ（160×144ドット、32768色中最大56色表示可能）"
                  "電源：単3形乾電池2本（平均約20時間稼動可能）"
                  "通信：シリアル通信ポート、赤外線通信")
    :jp-specs '(("メーカー" . "任天堂")
                ("型番" . "CGB-001")
                ("状態" . "中古・箱説あり")))
   (make-akiba-item
    :asin "B0CY4SP99K"
    :jp-title "【整備済み品】 任天堂 ゲームボーイアドバンスSP ファミコンカラー 850mAhバッテリー交換済み"
    :en-title ""
    :jpy-price 16800
    :price-display "￥16,800"
    :rating 4.3f0 :ratings-total 42
    :is-prime t :sponsored-p t :is-new nil :is-in-stock t
    :main-image-url "mock://img/gbasp-fc-1"
    :image-urls '("mock://img/gbasp-fc-1" "mock://img/gbasp-fc-2")
    :seller "Tokyo Handheld Works"
    :jp-bullets '("ファミコンカラーのAGS-001本体整備済み品"
                  "850mAh大容量バッテリー交換済み・USB充電ケーブル付属")
    :jp-specs '(("モデル" . "AGS-001")
                ("保証" . "180日出品者保証")))
   (make-akiba-item
    :asin "B00005OVF1"
    :jp-title "ゲームボーイカラー クリアパープル 本体 動作確認済み"
    :en-title ""
    :jpy-price 9450
    :price-display "￥9,450"
    :rating 4.5f0 :ratings-total 128
    :is-prime t :sponsored-p nil :is-new nil :is-in-stock t
    :main-image-url "mock://img/gbc-purple-1"
    :image-urls '("mock://img/gbc-purple-1" "mock://img/gbc-purple-2")
    :seller "Suruga-ya Marketplace JP"
    :jp-bullets '("クリアパープル本体（動作確認・端子清掃済み）"
                  "本体のみ（箱・説明書なし）")
    :jp-specs '(("カラー" . "クリアパープル")
                ("付属品" . "本体のみ")))
   (make-akiba-item
    :asin "B07M9GBC04"
    :jp-title "ゲームボーイパーフェクトカタログ (G-MOOK) 大型本"
    :en-title ""
    :jpy-price 2640
    :price-display "￥2,640"
    :rating 4.6f0 :ratings-total 314
    :is-prime t :sponsored-p nil :is-new t :is-in-stock t
    :main-image-url "mock://img/gb-book-1"
    :image-urls '("mock://img/gb-book-1" "mock://img/gb-book-2")
    :seller "Amazon.co.jp"
    :jp-bullets '("ゲームボーイ全ハード＆国内全ソフト完全収録の240ページカタログ"
                  "AmazonGlobal海外発送対象")
    :jp-specs '(("ページ数" . "240ページ")
                ("言語" . "日本語")))))

(defparameter *mock-translations*
  '(("ゲームボーイ カラー (ブルー)【メーカー生産終了】"
     . "Nintendo Game Boy Color (Blue) [Discontinued]")
    ("【整備済み品】 任天堂 ゲームボーイアドバンスSP ファミコンカラー 850mAhバッテリー交換済み"
     . "[Refurbished] Nintendo GBA SP Famicom Color (850mAh Battery)")
    ("ゲームボーイカラー クリアパープル 本体 動作確認済み"
     . "Game Boy Color Clear Purple Console - Tested & Working")
    ("ゲームボーイパーフェクトカタログ (G-MOOK) 大型本"
     . "Game Boy Perfect Catalog (G-MOOK Large Reference Book)")
    ("画面：TFT液晶ディスプレイ（160×144ドット、32768色中最大56色表示可能）"
     . "Display: TFT LCD (160x144 px, up to 56 colors from 32,768 palette)")
    ("電源：単3形乾電池2本（平均約20時間稼動可能）"
     . "Power: 2x AA batteries (~20 hours typical runtime)")
    ("通信：シリアル通信ポート、赤外線通信"
     . "I/O: Game Link serial port and top IR transceiver")
    ("ファミコンカラーのAGS-001本体整備済み品"
     . "Refurbished AGS-001 console in Famicom Edition shell")
    ("850mAh大容量バッテリー交換済み・USB充電ケーブル付属"
     . "Upgraded 850mAh battery installed; USB charging cable included")
    ("クリアパープル本体（動作確認・端子清掃済み）"
     . "Clear Purple console (tested, cartridge contacts cleaned)")
    ("本体のみ（箱・説明書なし）"
     . "Console only (no box or manual)")
    ("ゲームボーイ全ハード＆国内全ソフト完全収録の240ページカタログ"
     . "240-page color guide covering every GB hardware revision and JP release")
    ("AmazonGlobal海外発送対象"
     . "Eligible for AmazonGlobal direct international shipping")
    ("メーカー" . "Manufacturer") ("任天堂" . "Nintendo")
    ("型番" . "Model") ("状態" . "Condition") ("中古・箱説あり" . "Used - Box & Manual")
    ("モデル" . "Model") ("保証" . "Warranty") ("180日出品者保証" . "180-day seller warranty")
    ("カラー" . "Color") ("クリアパープル" . "Clear Purple")
    ("付属品" . "Included") ("本体のみ" . "Console only")
    ("ページ数" . "Pages") ("240ページ" . "240 pages")
    ("言語" . "Language") ("日本語" . "Japanese")))

(defmethod akiba-fetch-fx ((backend mock-akiba-backend))
  (values (mock-fx-rate backend) "Frankfurter (Mock)"))

(defmethod akiba-expand-query ((backend mock-akiba-backend) english-query &key modifiers)
  (let* ((trimmed (string-trim '(#\Space #\Tab) (or english-query "")))
         (g (%append-modifiers (%glossary-expand-english trimmed) modifiers)))
    (if (not (mock-avalon-online-p backend))
        (values g (list g) nil)
        (let* ((v1 (%append-modifiers "ゲームボーイカラー ブルー 箱説あり" modifiers))
               (v2 (%append-modifiers "ゲームボーイ カラー 本体 青" modifiers))
               (v3 (%append-modifiers "ゲームボーイカラー 本体 動作確認済み" modifiers))
               (variants (if (contains-japanese-p trimmed)
                             (list (%append-modifiers trimmed modifiers))
                             (if (search "game" trimmed :test #'char-equal)
                                 (list v1 v2 v3)
                                 (list g (format nil "~A 本体" g))))))
          (values (first variants) variants t)))))

(defmethod akiba-search-items ((backend mock-akiba-backend) jp-query &key (page 1))
  (incf (mock-canopy-call-count backend))
  (let ((items (mapcar (lambda (it)
                         (make-akiba-item
                          :asin (item-asin it)
                          :jp-title (item-jp-title it)
                          :en-title ""
                          :jpy-price (item-jpy-price it)
                          :price-display (item-price-display it)
                          :rating (item-rating it)
                          :ratings-total (item-ratings-total it)
                          :is-prime (item-is-prime it)
                          :sponsored-p (item-sponsored-p it)
                          :url (item-url it)
                          :main-image-url (item-main-image-url it)
                          :image-urls (list (item-main-image-url it))
                          :seller (item-seller it)
                          :detail-loaded-p nil))
                       (%mock-fixture-items))))
    (make-akiba-search-result
     :query-jp jp-query
     :jp-variants (list jp-query)
     :items items
     :page (max 1 (or page 1))
     :has-next-p nil
     :from-cache-p nil
     :translated-p nil)))

(defmethod akiba-fetch-product ((backend mock-akiba-backend) asin)
  (incf (mock-canopy-call-count backend))
  (let ((hit (find asin (%mock-fixture-items) :key #'item-asin :test #'string-equal)))
    (if hit
        (progn
          (setf (item-detail-loaded-p hit) t)
          hit)
        (make-akiba-item :asin asin :jp-title (format nil "Mock JP Item ~A" asin)
                         :jpy-price 4500 :detail-loaded-p t))))

(defmethod akiba-translate-texts ((backend mock-akiba-backend) texts)
  (if (not (mock-avalon-online-p backend))
      (values texts nil)
      (values (mapcar (lambda (s)
                        (or (cdr (assoc s *mock-translations* :test #'string=))
                            s))
                      texts)
              t)))

(defmethod akiba-vision-ocr ((backend mock-akiba-backend) image-url &key image-path)
  (declare (ignore image-path))
  (if (not (mock-avalon-online-p backend))
      (values "Avalon Vision offline — press v to retry when chungus2 is ready." nil)
      (values
       (cond
         ((search "gbc-blue" (or image-url ""))
          "Qwen4 Vision OCR: Boxed JP CGB-001 unit. Includes Japanese manual & inner cardboard tray. Terminals cleaned; sound & power LED verified. No AC adapter.")
         ((search "gbasp" (or image-url ""))
          "Qwen4 Vision OCR: 850mAh battery upgrade (+40% vs OEM 600mAh), front-lit screen toggle, Type-A to GBA SP USB charge cable included.")
         (t
          "Qwen4 Vision OCR: Seller checklist — Screen Grade B (light marks), Speaker Grade A, original battery door intact."))
       t)))

(defmethod akiba-fetch-image ((backend mock-akiba-backend) url cache-dir)
  (declare (ignore cache-dir))
  (cond
    ((search "gbc-blue" (or url "")) (%make-mock-thumb 62 118 214))
    ((search "gbasp" (or url ""))    (%make-mock-thumb 176 52 66))
    ((search "gbc-purple" (or url "")) (%make-mock-thumb 120 82 178))
    ((search "gb-book" (or url ""))  (%make-mock-thumb 48 138 102))
    (t (%make-mock-thumb 110 110 120))))
