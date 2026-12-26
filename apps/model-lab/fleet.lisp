;;;; Generix Model Lab — Fleet model-ctl client, live LLM/Diffusion/Kokoro
;;;; backends (bounded curl via generix.async), deterministic Mock backend,
;;;; and SilverBullet Lab Card clipping.

(in-package #:generix.model-lab)

;;; ---------------------------------------------------------------------------
;;; 1. Configuration & Paths
;;; ---------------------------------------------------------------------------

(defvar *model-ctl-url* "http://192.168.1.104:8195"
  "Base URL of the fleet model-ctl aggregator daemon (chungus2 :8195).")

(defvar *default-llm-router-url* "http://192.168.1.104:18180/v1"
  "Default session-sticky Switchyard-aware llm-router OpenAI base URL (chungus2 :18180).")

(defvar *default-chungus2-llm-url* "http://192.168.1.104:18190/v1"
  "Default direct Caldera/Avalon OpenAI base URL on chungus2 (:18190).")

(defvar *default-cachy-llm-url* "http://192.168.1.143:18190/v1"
  "Default direct Caldera OpenAI base URL on cachy (:18190).")

(defvar *default-ollama-openai-url* "http://192.168.1.104:11434/v1"
  "Default Ollama OpenAI-compatible base URL on chungus2 (:11434).")

(defvar *model-lab-notes-dir* nil
  "Optional override for SilverBullet Lab Card clipping directory.")

(defvar *model-lab-cache-dir* nil
  "Optional override for cached Model Lab rendered PNGs.")

(defun %resolve-cache-dir ()
  (let ((dir (uiop:ensure-directory-pathname
              (or *model-lab-cache-dir*
                  (merge-pathnames ".cache/generix/model-lab/" (user-homedir-pathname))))))
    (ensure-directories-exist (merge-pathnames ".keep" dir))
    dir))

(defun %resolve-notes-dir ()
  (let ((dir (uiop:ensure-directory-pathname
              (or *model-lab-notes-dir*
                  (merge-pathnames "Documents/SilverBulletAiMemory/Notes/" (user-homedir-pathname))))))
    (ensure-directories-exist (merge-pathnames ".keep" dir))
    dir))

(defun %strip-slash (url)
  (let ((s (or url "")))
    (if (and (plusp (length s)) (char= (char s (1- (length s))) #\/))
        (subseq s 0 (1- (length s)))
        s)))

(defun %iso-timestamp (&optional (ut (get-universal-time)))
  (multiple-value-bind (sec min hr day month year) (decode-universal-time ut)
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D" year month day hr min sec)))

;;; ---------------------------------------------------------------------------
;;; 2. Token Entry Model (for Token Probability X-Ray)
;;; ---------------------------------------------------------------------------

(defclass ml-token-entry ()
  ((text :initarg :text :initform "" :accessor token-entry-text)
   (prob :initarg :prob :initform 1.0f0 :accessor token-entry-prob)
   (alternatives :initarg :alternatives :initform nil :accessor token-entry-alternatives))
  (:documentation "One generated token with its probability and top-K runner-up (TEXT . PROB) pairs."))

(setf (documentation 'token-entry-text 'function) "Return or set the surface text of an ML-TOKEN-ENTRY."
      (documentation 'token-entry-prob 'function) "Return or set the sampling probability (0..1) of an ML-TOKEN-ENTRY."
      (documentation 'token-entry-alternatives 'function) "Return or set the top-K (TEXT . PROB) runner-up alist of an ML-TOKEN-ENTRY.")

(defun make-ml-token-entry (text prob &optional alternatives)
  "Construct an ML-TOKEN-ENTRY with TEXT, PROB (0..1), and optional ALTERNATIVES alist."
  (make-instance 'ml-token-entry
                 :text (or text "")
                 :prob (float (max 0.0f0 (min 1.0f0 (or prob 1.0f0))) 1.0f0)
                 :alternatives alternatives))

;;; ---------------------------------------------------------------------------
;;; 3. Backend Protocol & Live / Mock Implementations
;;; ---------------------------------------------------------------------------

(defclass model-lab-backend ()
  ((ctl-url :initarg :ctl-url :initform *model-ctl-url* :accessor %backend-ctl-url)
   (llm-url :initarg :llm-url :initform *default-llm-router-url* :accessor %backend-llm-url)
   (playground-url :initarg :playground-url :initform "http://192.168.1.67:8190" :accessor %backend-playground-url)
   (kokoro-url :initarg :kokoro-url :initform "http://192.168.1.67:8880/v1" :accessor %backend-kokoro-url))
  (:documentation "Base protocol class for Model Lab fleet control and inference backends."))

(defclass live-model-lab-backend (model-lab-backend)
  ()
  (:documentation "Live LAN backend talking to model-ctl (:8195), llm-router (:18180), Caldera/Avalon (:18190), BC-250 (:8190), and Kokoro (:8880)."))

(defclass mock-model-lab-backend (model-lab-backend)
  ((active-llm :initarg :active-llm :initform "caldera:qwen4" :accessor %mock-active-llm)
   (active-diff :initarg :active-diff :initform "z_image_turbo-Q4_K" :accessor %mock-active-diff)
   (active-workflow :initarg :active-workflow :initform "01-z-image-turbo" :accessor %mock-active-workflow)
   (cachy-gaming-p :initarg :cachy-gaming-p :initform nil :accessor %mock-cachy-gaming-p)
   (busy-p :initarg :busy-p :initform nil :accessor %mock-busy-p)
   (last-llm-request :initform nil :accessor %mock-last-llm-request)
   (job-counter :initform 0 :accessor %mock-job-counter))
  (:documentation "Deterministic zero-network backend for headless tests, self-check, and offline exploration."))

(defvar *default-model-lab-backend* nil
  "Optional default backend override for Model Lab (defaults to LIVE-MODEL-LAB-BACKEND).")

(defgeneric ml-fetch-fleet-status (backend)
  (:documentation "Fetch aggregated fleet status (hosts, telemetry, active services, busy state) from BACKEND."))

(defgeneric ml-fetch-fleet-models (backend)
  (:documentation "Fetch switchable fleet models, ComfyUI workflows, and LoRAs from BACKEND."))

(defgeneric ml-fetch-fleet-endpoints (backend)
  (:documentation "Fetch concrete inference endpoint descriptors across the fleet from BACKEND."))

(defgeneric ml-request-switch (backend host domain target &key force)
  (:documentation "Request an asynchronous model/workflow switch on HOST/DOMAIN to TARGET.
Returns (VALUES OK-P PAYLOAD-OR-ERROR HTTP-STATUS)."))

(defgeneric ml-poll-switch-job (backend host job-id)
  (:documentation "Poll status and log lines of switch job JOB-ID on HOST."))

(defgeneric ml-run-llm-completion (backend model messages params &key system-prompt prefill image-path session-id llm-url)
  (:documentation "Execute an LLM completion returning a plist (:TEXT :THINKING :TOKENS :TIMINGS :MODEL :ROUTED-BACKEND :ROUTED-MODEL :ROUTER-STICKY :RAW-JSON)."))

(defgeneric ml-submit-image-job (backend prompt params &key negative-prompt mode src-image-path)
  (:documentation "Submit a diffusion render job and return a job plist (:ID :STATUS :IMAGE :IMAGE-PATH :ELAPSED-S :SEED)."))

(defgeneric ml-fetch-image-state (backend)
  (:documentation "Fetch diffusion queue/history state from BACKEND."))

(defgeneric ml-fetch-image-file (backend remote-url target-path)
  (:documentation "Download rendered PNG at REMOTE-URL to TARGET-PATH and return the pathname."))

(defgeneric ml-speak-kokoro (backend text voice)
  (:documentation "Synthesize TEXT using Kokoro TTS VOICE (supports blends like af_bella(2)+af_heart(1))."))

;;; ---------------------------------------------------------------------------
;;; 4. Bounded HTTP Helpers (curl via generix.async, no shell)
;;; ---------------------------------------------------------------------------

(defun %parse-http-headers-file (path)
  "Read curl -D response headers from PATH into a lowercase-keyed alist."
  (when (and path (probe-file path))
    (let ((headers nil))
      (ignore-errors
        (with-open-file (in path :external-format :utf-8)
          (loop for raw = (read-line in nil nil)
                while raw do
                  (let* ((line (string-trim '(#\Return #\Newline) raw))
                         (colon (position #\: line)))
                    (when (and colon (plusp colon))
                      (let ((k (string-downcase (string-trim '(#\Space #\Tab) (subseq line 0 colon))))
                            (v (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))
                        (push (cons k v) headers)))))))
      headers)))

(defun %curl-http-status-and-body (method url &key json-body headers capture-headers-p (timeout 10))
  "Run curl returning (VALUES HTTP-STATUS BODY-STRING RESP-HEADERS). Never throws on 4xx/5xx."
  (let* ((marker "__ML_HTTP_STATUS__:")
         (hdr-path (when capture-headers-p
                     (merge-pathnames (format nil "hdr-~D-~D.txt" (sb-posix:getpid) (get-internal-real-time))
                                      (%resolve-cache-dir))))
         (hdr-args (loop for (k . v) in headers
                         when (and (stringp k) (stringp v))
                           append (list "-H" (format nil "~A: ~A" k v))))
         (argv (append (list "curl" "-sSL" "--max-time" (format nil "~D" (max 2 timeout))
                             "-X" method
                             "-w" (concatenate 'string (string #\Newline) marker "%{http_code}"))
                       (when hdr-path
                         (list "-D" (sb-ext:native-namestring hdr-path)))
                       hdr-args
                       (when json-body
                         (list "-H" "Content-Type: application/json" "--data-binary" "@-"))
                       (list url))))
    (unwind-protect
         (multiple-value-bind (stdout stderr exit-code)
             (async:run-bounded-command argv
                                        :timeout (+ (max 2 timeout) 3)
                                        :input json-body
                                        :output-limit (* 16 1024 1024)
                                        :error-limit 16384)
           (unless (zerop exit-code)
             (error "HTTP ~A ~A failed (exit ~D): ~A"
                    method url exit-code (subseq stderr 0 (min 180 (length stderr)))))
           (let ((resp-headers (when hdr-path (%parse-http-headers-file hdr-path)))
                 (pos (search marker stdout :from-end t)))
             (if pos
                 (let* ((code-str (string-trim '(#\Space #\Tab #\Newline #\Return)
                                               (subseq stdout (+ pos (length marker)))))
                        (code (or (ignore-errors (parse-integer code-str)) 0))
                        (body (subseq stdout 0 (max 0 (if (and (plusp pos) (char= (char stdout (1- pos)) #\Newline))
                                                          (1- pos) pos)))))
                   (values code body resp-headers))
                 (values 200 stdout resp-headers))))
      (when (and hdr-path (probe-file hdr-path))
        (ignore-errors (delete-file hdr-path))))))

(defun %curl-json-req (method url &key body headers capture-headers-p (timeout 10))
  (multiple-value-bind (status raw resp-headers)
      (%curl-http-status-and-body method url
                                  :json-body (when body (ml-json-encode body))
                                  :headers headers
                                  :capture-headers-p capture-headers-p
                                  :timeout timeout)
    (let ((parsed (when (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) raw)))
                    (ignore-errors (json:parse-json raw)))))
      (values status (or parsed raw) resp-headers))))

(defun %read-file-bytes (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let* ((len (file-length in))
           (buf (make-array len :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun %encode-image-uri (path)
  (when (and path (probe-file path))
    (let* ((raw (%read-file-bytes path))
           (png-bytes
             (if (and (>= (length raw) 8)
                      (null (mismatch raw #(137 80 78 71 13 10 26 10) :end1 8)))
                 raw
                 (let ((im (load-image-file path)))
                   (encode-rgba-png (image-rgba im) (image-width im) (image-height im))))))
      (concatenate 'string "data:image/png;base64," (ml-base64-encode png-bytes)))))

(defun %extract-logprobs (choice)
  "Extract list of ML-TOKEN-ENTRY from an OpenAI/llama-server choice hash-table."
  (let* ((lp (and (hash-table-p choice) (json:json-field choice "logprobs")))
         (content (and (hash-table-p lp) (json:json-field lp "content"))))
    (when (vectorp content)
      (loop for item across content
            when (hash-table-p item)
            collect (let* ((tok (or (json:json-field item "token") ""))
                           (logp (or (json:json-field item "logprob") 0.0d0))
                           (prob (if (numberp logp) (exp (float logp 1.0d0)) 1.0d0))
                           (tops (json:json-field item "top_logprobs"))
                           (alts (when (vectorp tops)
                                   (loop for alt across tops
                                         when (hash-table-p alt)
                                         collect (cons (or (json:json-field alt "token") "")
                                                       (let ((al (json:json-field alt "logprob")))
                                                         (if (numberp al)
                                                             (float (exp (float al 1.0d0)) 1.0f0)
                                                             0.0f0)))))))
                      (make-ml-token-entry tok prob alts))))))

(defun %split-think-tags (text)
  "Split leading <think>...</think> block from TEXT, returning (VALUES CONTENT THINKING)."
  (let* ((s (or text ""))
         (open (search "<think>" s))
         (close (and open (search "</think>" s :start2 (+ open 7)))))
    (if (and open close)
        (values (string-trim '(#\Space #\Newline #\Return) (subseq s (+ close 8)))
                (string-trim '(#\Space #\Newline #\Return) (subseq s (+ open 7) close)))
        (values s ""))))

;;; ---------------------------------------------------------------------------
;;; 5. Live Backend Methods
;;; ---------------------------------------------------------------------------

(defmethod ml-fetch-fleet-status ((b live-model-lab-backend))
  (multiple-value-bind (st data)
      (%curl-json-req "GET" (format nil "~A/v1/fleet/status" (%strip-slash (%backend-ctl-url b))) :timeout 6)
    (unless (= st 200) (error "model-ctl fleet status HTTP ~D: ~A" st data))
    data))

(defmethod ml-fetch-fleet-models ((b live-model-lab-backend))
  (multiple-value-bind (st data)
      (%curl-json-req "GET" (format nil "~A/v1/fleet/models" (%strip-slash (%backend-ctl-url b))) :timeout 6)
    (unless (= st 200) (error "model-ctl fleet models HTTP ~D: ~A" st data))
    data))

(defmethod ml-fetch-fleet-endpoints ((b live-model-lab-backend))
  (multiple-value-bind (st data)
      (%curl-json-req "GET" (format nil "~A/v1/fleet/endpoints" (%strip-slash (%backend-ctl-url b))) :timeout 6)
    (unless (= st 200) (error "model-ctl fleet endpoints HTTP ~D: ~A" st data))
    data))

(defmethod ml-request-switch ((b live-model-lab-backend) host domain target &key force)
  (multiple-value-bind (st data)
      (%curl-json-req "POST"
                      (format nil "~A/v1/fleet/switch" (%strip-slash (%backend-ctl-url b)))
                      :body (list (cons "host" host)
                                  (cons "domain" domain)
                                  (cons "target" target)
                                  (cons "force" (if force t :false)))
                      :timeout 12)
    (values (member st '(200 202)) data st)))

(defmethod ml-poll-switch-job ((b live-model-lab-backend) host job-id)
  (multiple-value-bind (st data)
      (%curl-json-req "GET"
                      (format nil "~A/v1/fleet/jobs/~A/~A" (%strip-slash (%backend-ctl-url b)) host job-id)
                      :timeout 6)
    (unless (= st 200) (error "model-ctl job poll HTTP ~D: ~A" st data))
    data))

(defmethod ml-run-llm-completion ((b live-model-lab-backend) model messages params
                                  &key system-prompt prefill image-path session-id llm-url)
  (let* ((msgs (if (and image-path (probe-file image-path) messages)
                   (let* ((uri (%encode-image-uri image-path))
                          (rev (reverse messages))
                          (last-m (first rev))
                          (last-txt (or (cdr (assoc "content" last-m :test #'string=)) ""))
                          (multi (list (cons "role" (or (cdr (assoc "role" last-m :test #'string=)) "user"))
                                       (cons "content"
                                             (vector (list (cons "type" "text") (cons "text" last-txt))
                                                     (list (cons "type" "image_url")
                                                           (cons "image_url" (list (cons "url" uri)))))))))
                     (nreverse (cons multi (rest rev))))
                   messages))
         (payload (build-llm-wire-payload model msgs params
                                          :system-prompt system-prompt
                                          :prefill prefill
                                          :stream-p nil))
         (base-url (or llm-url (%backend-llm-url b)))
         (url (format nil "~A/chat/completions" (%strip-slash base-url)))
         (req-headers (when (and (stringp session-id) (plusp (length session-id)))
                        (list (cons "X-Session-Id" session-id)))))
    (multiple-value-bind (st data resp-headers)
        (%curl-json-req "POST" url :body payload :headers req-headers :capture-headers-p t :timeout 120)
      (unless (= st 200)
        (error "LLM completion HTTP ~D: ~A" st data))
      (let* ((choices (and (hash-table-p data) (json:json-field data "choices")))
             (choice (and (vectorp choices) (plusp (length choices)) (aref choices 0)))
             (msg (and (hash-table-p choice) (json:json-field choice "message")))
             (raw-content (or (and (hash-table-p msg) (json:json-field msg "content")) ""))
             (raw-reason (or (and (hash-table-p msg)
                                  (or (json:json-field msg "reasoning_content")
                                      (json:json-field msg "reasoning")))
                             ""))
             (tokens (%extract-logprobs choice))
             (timings (and (hash-table-p data) (json:json-field data "timings")))
             (usage (and (hash-table-p data) (json:json-field data "usage")))
             (routed-backend (cdr (assoc "x-llm-router-backend" resp-headers :test #'string=)))
             (routed-model (cdr (assoc "x-llm-router-model" resp-headers :test #'string=)))
             (router-sticky (cdr (assoc "x-llm-router-sticky" resp-headers :test #'string=))))
        (multiple-value-bind (clean-text tag-think) (%split-think-tags raw-content)
          (list :text clean-text
                :thinking (if (plusp (length raw-reason)) raw-reason tag-think)
                :tokens tokens
                :model (or routed-model (and (hash-table-p data) (json:json-field data "model")) model)
                :routed-backend routed-backend
                :routed-model routed-model
                :router-sticky router-sticky
                :timings (list :tok-per-sec (and (hash-table-p timings) (json:json-field timings "predicted_per_second"))
                               :prompt-tok-per-sec (and (hash-table-p timings) (json:json-field timings "prompt_per_second"))
                               :cache-n (and (hash-table-p timings) (json:json-field timings "cache_n"))
                               :prompt-tokens (or (and (hash-table-p usage) (json:json-field usage "prompt_tokens"))
                                                  (and (hash-table-p timings) (json:json-field timings "prompt_n")))
                               :completion-tokens (or (and (hash-table-p usage) (json:json-field usage "completion_tokens"))
                                                      (and (hash-table-p timings) (json:json-field timings "predicted_n"))))
                :raw-json (ml-pretty-json payload)))))))

(defmethod ml-submit-image-job ((b live-model-lab-backend) prompt params
                                &key (negative-prompt "") (mode :txt2img) src-image-path)
  (let* ((uri (when (and (eq mode :img2img) src-image-path (probe-file src-image-path))
                (%encode-image-uri src-image-path)))
         (payload (build-image-wire-payload prompt params
                                            :negative-prompt negative-prompt
                                            :mode mode
                                            :src-image-uri uri))
         (url (format nil "~A/api/jobs" (%strip-slash (%backend-playground-url b)))))
    (multiple-value-bind (st data) (%curl-json-req "POST" url :body payload :timeout 20)
      (unless (member st '(200 201 202))
        (error "BC-250 playground submit HTTP ~D: ~A" st data))
      (let ((job (or (and (hash-table-p data) (json:json-field data "job")) data)))
        (list :id (and (hash-table-p job) (json:json-field job "id"))
              :status :queued
              :prompt prompt
              :params params
              :raw-json (ml-pretty-json payload))))))

(defmethod ml-fetch-image-state ((b live-model-lab-backend))
  (multiple-value-bind (st data)
      (%curl-json-req "GET" (format nil "~A/api/state" (%strip-slash (%backend-playground-url b))) :timeout 6)
    (unless (= st 200) (error "BC-250 playground state HTTP ~D: ~A" st data))
    data))

(defmethod ml-fetch-image-file ((b live-model-lab-backend) remote-url target-path)
  (let* ((full-url (if (uiop:string-prefix-p "http" remote-url)
                       remote-url
                       (format nil "~A~A" (%strip-slash (%backend-playground-url b)) remote-url)))
         (argv (list "curl" "-fsSL" "--max-time" "15" full-url)))
    (multiple-value-bind (octets stderr exit-code)
        (async:run-bounded-command argv :timeout 18 :binary-output t
                                   :output-limit (* 32 1024 1024) :error-limit 8192)
      (unless (zerop exit-code)
        (error "Image download failed (exit ~D): ~A" exit-code stderr))
      (ensure-directories-exist target-path)
      (with-open-file (out target-path :direction :output :if-exists :supersede
                           :element-type '(unsigned-byte 8))
        (write-sequence octets out))
      target-path)))

(defmethod ml-speak-kokoro ((b live-model-lab-backend) text voice)
  (let* ((url (format nil "~A/audio/speech" (%strip-slash (%backend-kokoro-url b))))
         (body (ml-json-encode (list (cons "model" "kokoro")
                                     (cons "voice" (or voice "af_heart"))
                                     (cons "input" (or text ""))
                                     (cons "response_format" "wav"))))
         (wav-path (merge-pathnames "kokoro-preview.wav" (%resolve-cache-dir))))
    (multiple-value-bind (octets stderr exit-code)
        (async:run-bounded-command
         (list "curl" "-fsSL" "--max-time" "20" "-X" "POST"
               "-H" "Content-Type: application/json" "--data-binary" "@-" url)
         :timeout 24 :input body :binary-output t :output-limit (* 16 1024 1024) :error-limit 8192)
      (unless (zerop exit-code)
        (error "Kokoro TTS failed (exit ~D): ~A" exit-code stderr))
      (with-open-file (out wav-path :direction :output :if-exists :supersede
                           :element-type '(unsigned-byte 8))
        (write-sequence octets out))
      ;; Best-effort non-blocking playback if pw-play or aplay is available
      (ignore-errors
        (uiop:launch-program (list "pw-play" (sb-ext:native-namestring wav-path))
                             :output nil :error-output nil))
      wav-path)))

;;; ---------------------------------------------------------------------------
;;; 6. Procedural Mock Image & Deterministic Mock Backend
;;; ---------------------------------------------------------------------------

(defun %make-mock-generix-image (w h &key (hue-shift 0) (steps 8) (cfg 1.0f0) (label "mock"))
  "Render a crisp procedural gradient + observatory silhouette GENERIX-IMAGE (zero network)."
  (let* ((rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8) :initial-element 255))
         (cfg-boost (min 1.5f0 (max 0.6f0 (/ (float cfg 1.0f0) 2.5f0))))
         (cx (floor w 2))
         (cy (floor (* h 62) 100))
         (rad (max 12 (floor (min w h) 4))))
    (dotimes (y h)
      (let* ((fy (/ (float y 1.0f0) (max 1 (1- h))))
             (sky-r (min 255 (round (+ 18 (* 36 fy) (mod (* hue-shift 19) 45)))))
             (sky-g (min 255 (round (+ 24 (* 40 fy) (mod (* hue-shift 11) 35)))))
             (sky-b (min 255 (round (+ 46 (* 64 fy))))))
        (dotimes (x w)
          (let* ((idx (* 4 (+ x (* y w))))
                 (dx (- x cx))
                 (dy (- y cy))
                 (dist-sq (+ (* dx dx) (* dy dy)))
                 (in-dome (and (<= y cy) (<= dist-sq (* rad rad))))
                 (in-ground (> y (+ cy 8)))
                 (glow (max 0.0f0 (- 1.0f0 (/ (sqrt (float dist-sq 1.0f0)) (* rad 2.1f0)))))
                 (r sky-r) (g sky-g) (b sky-b))
            (cond
              (in-dome
               (setf r (min 255 (round (* (+ 155 (* 45 glow)) cfg-boost)))
                     g (min 255 (round (* (+ 108 (* 40 glow)) cfg-boost)))
                     b (min 255 (round (+ 42 (* 18 glow))))))
              (in-ground
               (setf r (min 255 (round (+ 20 (* 28 glow))))
                     g (min 255 (round (+ 22 (* 20 glow))))
                     b (min 255 (round (+ 28 (* 14 glow))))))
              (t
               (setf r (min 255 (round (+ r (* 135 glow cfg-boost))))
                     g (min 255 (round (+ g (* 88 glow cfg-boost))))
                     b (min 255 (round (+ b (* 28 glow)))))
               ;; Crisp stars proportional to steps
               (when (and (< y cy) (zerop (mod (+ (* x 31) (* y 17) hue-shift) (max 53 (- 180 (* steps 4))))))
                 (setf r 245 g 240 b 225))))
            (setf (aref rgba idx) r
                  (aref rgba (+ idx 1)) g
                  (aref rgba (+ idx 2)) b
                  (aref rgba (+ idx 3)) 255)))))
    (make-generix-image w h rgba :format :png :name label)))

(defun %ht (&rest pairs)
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (k v) on pairs by #'cddr do (setf (gethash k ht) v))
    ht))

(defmethod ml-fetch-fleet-status ((b mock-model-lab-backend))
  (let* ((llm (%mock-active-llm b))
         (diff (%mock-active-diff b))
         (is-caldera (or (uiop:string-prefix-p "caldera" llm) (string= llm "qwen4-35b-a3b-caldera")))
         (is-ollama (uiop:string-prefix-p "ollama" llm))
         (is-avalon (and (not is-caldera) (not is-ollama)))
         (cachy-avail (not (%mock-cachy-gaming-p b)))
         (avalon-alias (cond
                         ((search "125b" llm) "qwen3.8-flash-next-125b")
                         ((search "muse" llm) "muse-glimmer-1.5-30b")
                         (t "qwen4-35b-a3b-avalon")))
         (ch2-models (cond
                       (is-caldera (vector "qwen4-35b-a3b-caldera"))
                       (is-avalon (vector avalon-alias))
                       (t #())))
         (router-models (if cachy-avail
                            (vector "qwen4-auto" "qwen4-35b-a3b-caldera" "qwen4-35b-a3b-caldera-stq")
                            (vector "qwen4-auto" "qwen4-35b-a3b-caldera"))))
    (%ht "hosts"
         (%ht "chungus2"
              (%ht "host" "chungus2" "online" t "busy" (%mock-busy-p b)
                   "telemetry" (%ht "gpu" (%ht "vram_used_gib" 23.65 "vram_total_gib" 23.98 "temp_c" 56.0)
                                    "memory" (%ht "ram_available_gib" 6.4 "ram_total_gib" 30.5))
                   "services" (%ht "llm" (%ht "active_runtime" (cond (is-caldera "caldera")
                                                                     (is-ollama "ollama")
                                                                     (t "avalon"))
                                              "active_model" llm
                                              "busy" (%mock-busy-p b)
                                              "caldera" (%ht "online" is-caldera
                                                             "loaded_alias" (when is-caldera "qwen4-35b-a3b-caldera")
                                                             "build_info" (when is-caldera "basalt 0.7.3")
                                                             "n_ctx" (when is-caldera 131072)
                                                             "total_slots" (if is-caldera 4 0)
                                                             "busy_slots" (if (and is-caldera (%mock-busy-p b)) 1 0)
                                                             "reasoning_efforts" (if is-caldera
                                                                                     (vector "max" "xhigh" "high" "medium" "low" "none")
                                                                                     #()))
                                              "avalon" (%ht "online" is-avalon
                                                            "loaded_alias" (when is-avalon avalon-alias)
                                                            "n_ctx" (when is-avalon 262144)
                                                            "total_slots" (if is-avalon 4 0)
                                                            "busy_slots" (if (and is-avalon (%mock-busy-p b)) 1 0))
                                              "router" (%ht "online" t
                                                            "sticky_sessions" 1
                                                            "available_backends" (if cachy-avail 2 1)
                                                            "total_backends" 2
                                                            "in_flight" 0
                                                            "models" router-models
                                                            "backends"
                                                            (vector (%ht "name" "chungus2"
                                                                         "url" "http://127.0.0.1:18190"
                                                                         "available" (not is-ollama)
                                                                         "healthy" (not is-ollama)
                                                                         "switchyard_mode" "open"
                                                                         "switchyard_label" "Compute"
                                                                         "models" ch2-models
                                                                         "in_flight" 0)
                                                                    (%ht "name" "cachy"
                                                                         "url" "http://192.168.1.143:18190"
                                                                         "available" cachy-avail
                                                                         "healthy" cachy-avail
                                                                         "switchyard_mode" (if cachy-avail "open" "blocked")
                                                                         "switchyard_label" (if cachy-avail "Compute" "Gaming")
                                                                         "models" (if cachy-avail (vector "qwen4-35b-a3b-caldera-stq") #())
                                                                         "in_flight" 0))))
                                   "comfyui" (%ht "online" t "active_workflow" (%mock-active-workflow b) "busy" nil)))
              "bc250-1"
              (%ht "host" "bc250-1" "online" t "busy" (%mock-busy-p b)
                   "telemetry" (%ht "gpu" (%ht "vram_used_gib" 0.7 "vram_total_gib" 8.0 "temp_c" 42.0)
                                    "memory" (%ht "ram_available_gib" 4.5 "ram_total_gib" 7.5))
                   "services" (%ht "diffusion" (%ht "online" t "playground_online" t
                                                    "active_model" diff
                                                    "busy" (%mock-busy-p b)
                                                    "audio" (%ht "kokoro_tts_online" t "whisper_stt_online" t))))))))

(defmethod ml-fetch-fleet-models ((b mock-model-lab-backend))
  (let ((llm (%mock-active-llm b))
        (diff (%mock-active-diff b)))
    (%ht "hosts"
         (%ht "chungus2"
              (%ht "host" "chungus2"
                   "domains"
                   (%ht "llm" (%ht "models"
                                   (vector (%ht "id" "caldera:qwen4" "name" "qwen4-35b-a3b-caldera" "runtime" "caldera" "active" (string= llm "caldera:qwen4") "default_ctx" 131072 "supports_vision" t)
                                           (%ht "id" "avalon:qwen4" "name" "qwen4-35b-a3b-avalon" "runtime" "avalon" "active" (string= llm "avalon:qwen4") "default_ctx" 524288 "supports_vision" t)
                                           (%ht "id" "avalon:qwen125b" "name" "qwen3.8-flash-next-125b" "runtime" "avalon" "active" (or (string= llm "avalon:qwen125b") (string= llm "qwen125b")) "default_ctx" 262144 "supports_vision" t)
                                           (%ht "id" "avalon:muse-glimmer" "name" "muse-glimmer-1.5-30b" "runtime" "avalon" "active" (string= llm "avalon:muse-glimmer") "default_ctx" 524288 "supports_vision" t)
                                           (%ht "id" "ollama" "name" "Ollama ROCm (Switchyard)" "runtime" "ollama" "active" (string= llm "ollama"))))
                        "comfyui" (%ht "workflows"
                                       (vector (%ht "id" "workflow:01-z-image-turbo" "slug" "01-z-image-turbo" "name" "01-z-image-turbo")
                                               (%ht "id" "workflow:03-sdxl-lora" "slug" "03-sdxl-lora" "name" "03-sdxl-lora")))))
              "bc250-1"
              (%ht "host" "bc250-1"
                   "domains"
                   (%ht "diffusion" (%ht "active_model" diff
                                         "models"
                                         (vector (%ht "id" "diffusion_models/z_image_turbo-Q4_K.gguf" "name" "z_image_turbo-Q4_K" "preset" "z-image-turbo" "active" (string= diff "z_image_turbo-Q4_K") "size_gib" 3.6)
                                                 (%ht "id" "checkpoints/sd_xl_base_1.0.safetensors" "name" "sd_xl_base_1.0" "preset" "sdxl" "active" (string= diff "sd_xl_base_1.0") "size_gib" 6.46)
                                                 (%ht "id" "checkpoints/NoobAI-XL-Vpred-v1.0.safetensors" "name" "NoobAI-XL-Vpred-v1.0" "preset" "sdxl" "active" (string= diff "NoobAI-XL-Vpred-v1.0") "size_gib" 6.62))
                                         "loras"
                                         (vector (%ht "name" "sd_xl_offset_example-lora_1.0" "family" "sdxl" "snippet" "<lora:sd_xl_offset_example-lora_1.0:0.8>")))))))))

(defmethod ml-fetch-fleet-endpoints ((b mock-model-lab-backend))
  (%ht "endpoints"
       (vector (%ht "id" "chungus2-router" "host" "chungus2" "domain" "llm" "kind" "llm-router" "online" t "base_url" *default-llm-router-url*)
               (%ht "id" "chungus2-caldera" "host" "chungus2" "domain" "llm" "kind" "openai-compat" "online" t "base_url" *default-chungus2-llm-url*)
               (%ht "id" "router-cachy" "host" "chungus2" "domain" "llm" "kind" "openai-compat" "online" (not (%mock-cachy-gaming-p b)) "base_url" *default-cachy-llm-url*)
               (%ht "id" "bc250-playground" "host" "bc250-1" "domain" "diffusion" "online" t "base_url" "http://192.168.1.67:8190"))))

(defmethod ml-request-switch ((b mock-model-lab-backend) host domain target &key force)
  (when (and (%mock-busy-p b) (not force))
    (return-from ml-request-switch
      (values nil (%ht "error" (format nil "Refusing switch on ~A/~A: busy (retry with Force)" host domain)) 409)))
  (cond
    ((string-equal domain "llm") (setf (%mock-active-llm b) target))
    ((string-equal domain "diffusion") (setf (%mock-active-diff b) target))
    ((string-equal domain "comfyui") (setf (%mock-active-workflow b) target)))
  (let ((jid (format nil "mock-sw-~D" (incf (%mock-job-counter b)))))
    (values t (%ht "id" jid "host" host "domain" domain "target" target "status" "succeeded"
                   "logs" (vector (format nil "[mock] switched ~A/~A -> ~A" host domain target)))
            202)))

(defmethod ml-poll-switch-job ((b mock-model-lab-backend) host job-id)
  (%ht "id" job-id "host" host "status" "succeeded" "logs" (vector "[mock] switch complete")))

(defmethod ml-run-llm-completion ((b mock-model-lab-backend) model messages params
                                  &key system-prompt prefill image-path session-id llm-url)
  (let* ((temp (float (or (getf params :temperature) 0.8f0) 1.0f0))
         (pref (or prefill ""))
         (effort (or (getf params :reasoning-effort) "auto"))
         (use-url (or llm-url (%backend-llm-url b)))
         (is-router (not (null (search ":18180" use-url))))
         (routed-node (cond
                        ((and (stringp model) (search "-stq" model)) "cachy")
                        ((search "192.168.1.143" use-url) "cachy")
                        (t "chungus2")))
         (resolved-model (if (equal model "qwen4-auto")
                             (if (equal routed-node "cachy")
                                 "qwen4-35b-a3b-caldera-stq"
                                 "qwen4-35b-a3b-caldera")
                             (or model "qwen4-35b-a3b-caldera")))
         (toks (if (< temp 0.45f0)
                   (list (make-ml-token-entry "Perched" 0.76f0 '(("Perched" . 0.76f0) ("Cradled" . 0.14f0) ("Anchored" . 0.06f0) ("Built" . 0.03f0) ("Set" . 0.01f0)))
                         (make-ml-token-entry " atop" 0.88f0 '((" atop" . 0.88f0) (" on" . 0.08f0) (" over" . 0.02f0) (" above" . 0.01f0) (" beside" . 0.01f0)))
                         (make-ml-token-entry " dark" 0.62f0 '((" dark" . 0.62f0) (" fractured" . 0.21f0) (" jagged" . 0.10f0) (" ancient" . 0.05f0) (" lunar" . 0.02f0)))
                         (make-ml-token-entry " basalt," 0.91f0 '((" basalt," . 0.91f0) (" rock," . 0.05f0) (" stone," . 0.02f0) (" cliffs," . 0.01f0) (" ridges," . 0.01f0)))
                         (make-ml-token-entry " the" 0.95f0 '((" the" . 0.95f0) (" a" . 0.04f0) (" this" . 0.01f0)))
                         (make-ml-token-entry " brass" 0.84f0 '((" brass" . 0.84f0) (" tarnished" . 0.10f0) (" copper" . 0.04f0) (" bronze" . 0.02f0)))
                         (make-ml-token-entry " observatory" 0.79f0 '((" observatory" . 0.79f0) (" dome" . 0.16f0) (" spire" . 0.03f0) (" tower" . 0.02f0)))
                         (make-ml-token-entry " glows" 0.48f0 '((" glows" . 0.48f0) (" sleeps" . 0.27f0) (" waits" . 0.14f0) (" hums" . 0.07f0) (" gleams" . 0.04f0)))
                         (make-ml-token-entry " softly." 0.71f0 '((" softly." . 0.71f0) (" warmly." . 0.18f0) (" quietly." . 0.07f0) (" faintly." . 0.04f0))))
                   (list (make-ml-token-entry "Cradled" 0.42f0 '(("Cradled" . 0.42f0) ("Perched" . 0.31f0) ("Buried" . 0.12f0) ("Carved" . 0.09f0) ("Resting" . 0.06f0)))
                         (make-ml-token-entry " in" 0.96f0 '((" in" . 0.96f0) (" atop" . 0.02f0) (" within" . 0.01f0) (" beneath" . 0.01f0)))
                         (make-ml-token-entry " fractured" 0.51f0 '((" fractured" . 0.51f0) (" dark" . 0.24f0) (" jagged" . 0.14f0) (" ancient" . 0.07f0) (" black" . 0.04f0)))
                         (make-ml-token-entry " volcanic" 0.29f0 '((" basalt" . 0.38f0) (" volcanic" . 0.29f0) (" lunar" . 0.19f0) (" obsidian" . 0.08f0) (" cratered" . 0.06f0)))
                         (make-ml-token-entry " basalt," 0.89f0 '((" basalt," . 0.89f0) (" stone," . 0.06f0) (" rock," . 0.03f0) (" cliffs," . 0.02f0)))
                         (make-ml-token-entry " the" 0.94f0 '((" the" . 0.94f0) (" a" . 0.04f0) (" its" . 0.02f0)))
                         (make-ml-token-entry " tarnished" 0.61f0 '((" tarnished" . 0.61f0) (" silent" . 0.18f0) (" rusted" . 0.11f0) (" weathered" . 0.10f0)))
                         (make-ml-token-entry " brass" 0.93f0 '((" brass" . 0.93f0) (" copper" . 0.04f0) (" bronze" . 0.03f0)))
                         (make-ml-token-entry " dome" 0.78f0 '((" dome" . 0.78f0) (" observatory" . 0.15f0) (" spire" . 0.07f0)))
                         (make-ml-token-entry " slept" 0.36f0 '((" slept" . 0.36f0) (" leaned" . 0.25f0) (" waited" . 0.22f0) (" gleamed" . 0.17f0)))
                         (make-ml-token-entry " beneath" 0.88f0 '((" beneath" . 0.88f0) (" under" . 0.09f0) (" amid" . 0.03f0)))
                         (make-ml-token-entry " amber" 0.44f0 '((" amber" . 0.44f0) (" silver" . 0.31f0) (" pale" . 0.16f0) (" drifting" . 0.09f0)))
                         (make-ml-token-entry " lantern-light." 0.68f0 '((" lantern-light." . 0.68f0) (" starlight." . 0.20f0) (" dust." . 0.12f0))))))
         (body (if (and image-path (plusp (length (princ-to-string image-path))))
                   "Vision critique: strong brass dome silhouette; tighten horizon shadows and add crisp starfield contrast."
                   (concatenate 'string pref (apply #'concatenate 'string (mapcar #'token-entry-text toks)))))
         (payload (build-llm-wire-payload model messages params :system-prompt system-prompt :prefill prefill)))
    (setf (%mock-last-llm-request b)
          (list :url use-url :model model :session-id session-id :reasoning-effort effort :payload payload))
    (list :text body
          :thinking (if (and (getf params :enable-thinking t) (not (string-equal effort "none")))
                        "Comparing basalt silhouette against warm lantern rim lighting."
                        "")
          :tokens toks
          :model resolved-model
          :routed-backend (when is-router routed-node)
          :routed-model (when is-router resolved-model)
          :router-sticky (when is-router (if session-id "hit" "new"))
          :timings (list :tok-per-sec 204.2f0 :prompt-tok-per-sec 860.0f0
                         :cache-n 39 :prompt-tokens 42 :completion-tokens (length toks))
          :raw-json (ml-pretty-json payload))))

(defmethod ml-submit-image-job ((b mock-model-lab-backend) prompt params
                                &key (negative-prompt "") (mode :txt2img) src-image-path)
  (declare (ignore negative-prompt mode src-image-path))
  (let* ((id (format nil "mock-img-~D" (incf (%mock-job-counter b))))
         (steps (or (getf params :steps) 8))
         (cfg (float (or (getf params :cfg-scale) 1.0f0) 1.0f0))
         (seed (let ((s (or (getf params :seed) -1)))
                 (if (and (getf params :seed-locked) (>= s 0)) s (+ 434773770 (%mock-job-counter b)))))
         (img (%make-mock-generix-image 320 200
                                        :hue-shift (mod (+ (length (or prompt "")) (round (* cfg 10))) 36)
                                        :steps steps :cfg cfg :label id)))
    (list :id id
          :status :done
          :prompt prompt
          :params params
          :seed seed
          :elapsed-s (float (+ 4.2f0 (* steps 0.35f0)) 1.0f0)
          :image img
          :raw-json (ml-pretty-json (build-image-wire-payload prompt params)))))

(defmethod ml-fetch-image-state ((b mock-model-lab-backend))
  (%ht "sd_online" t "active_model" (%mock-active-diff b) "running" nil "queued" #() "history" #()))

(defmethod ml-fetch-image-file ((b mock-model-lab-backend) remote-url target-path)
  (declare (ignore remote-url))
  target-path)

(defmethod ml-speak-kokoro ((b mock-model-lab-backend) text voice)
  (declare (ignore text voice))
  (merge-pathnames "mock-kokoro.wav" (%resolve-cache-dir)))

;;; ---------------------------------------------------------------------------
;;; 7. Reproducible Lab Card Clipping -> SilverBullet Notes
;;; ---------------------------------------------------------------------------

(defun clip-lab-card-to-notes (title sections)
  "Write a reproducible Experiment Lab Card Markdown note to SilverBullet Notes and return its pathname."
  (let* ((dir (%resolve-notes-dir))
         (slug (with-output-to-string (out)
                 (loop for ch across (string-downcase (or title "lab-card"))
                       do (cond
                            ((alphanumericp ch) (write-char ch out))
                            ((member ch '(#\Space #\- #\_)) (write-char #\- out))))))
         (clean-slug (if (plusp (length slug)) (subseq slug 0 (min 36 (length slug))) "lab-card"))
         (stamp (multiple-value-bind (s m h d mo y) (decode-universal-time (get-universal-time))
                  (format nil "~4,'0D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D" y mo d h m s)))
         (path (merge-pathnames (format nil "model-lab-~A-~A.md" stamp clean-slug) dir)))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "---~%tags: model-lab~%created: ~A~%---~%# ~A~%~%" (%iso-timestamp) (or title "Model Lab Card"))
      (dolist (sec sections)
        (format out "## ~A~%~%~A~%~%" (car sec) (cdr sec))))
    path))
