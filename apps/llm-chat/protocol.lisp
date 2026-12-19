;;;; Generix LLM Studio — CLOS presentation models, presets, and unified
;;;; multi-backend protocol (Avalon/llama.cpp, Ollama, Open WebUI, Mock).

(defpackage #:generix.llm-chat
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:agent #:generix.agentic)
                    (#:async #:generix.async)
                    (#:json #:generix.json)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:fp #:generix.front-panel))
  (:export
   ;; Domain presentation models
   #:llm-endpoint #:make-llm-endpoint
   #:endpoint-id #:endpoint-name #:endpoint-kind #:endpoint-base-url
   #:endpoint-api-key-path #:endpoint-default-model
   #:*default-llm-endpoints* #:find-llm-endpoint
   #:llm-message #:make-llm-message
   #:message-id #:message-role #:message-content #:message-thinking
   #:message-attachments #:message-code-blocks #:message-model
   #:message-endpoint-id #:message-timestamp-ut #:message-tok-per-sec
   #:message-prompt-tokens #:message-completion-tokens
   #:llm-conversation #:make-llm-conversation
   #:conversation-id #:conversation-title #:conversation-endpoint-id
   #:conversation-model #:conversation-system-prompt #:conversation-preset-name
   #:conversation-messages #:conversation-created-ut #:conversation-updated-ut
   #:conversation-parent-id
   #:llm-code-block #:make-llm-code-block
   #:code-block-lang #:code-block-code #:code-block-message-id
   ;; Presets (REPL-editable)
   #:llm-preset #:make-llm-preset
   #:preset-name #:preset-system-prompt #:preset-temperature
   #:preset-max-tokens #:preset-description
   #:*llm-presets* #:defchat-preset #:find-llm-preset #:list-llm-presets
   ;; Backend protocol & implementations
   #:llm-backend-protocol
   #:llm-list-models #:llm-load-model #:llm-probe-telemetry #:llm-stream-chat
   #:openai-compat-llm-backend #:ollama-llm-backend #:mock-llm-backend
   #:backend-endpoint #:make-backend-for-endpoint
   #:*llm-backend* #:*llm-endpoints*
   ;; Pure-CL codecs & stream parsers
   #:base64-encode-octets #:detect-image-mime #:encode-image-base64 #:encode-image-data-uri
   #:llm-json-encode #:parse-openai-sse-line #:parse-ollama-ndjson-line
   ;; Thinking & code-block parsing
   #:split-thinking-text #:parse-code-blocks #:extract-message-code-blocks
   ;; Optional Kokoro TTS helper
   #:*llm-tts-url* #:*llm-tts-voice* #:*llm-tts-command-fn* #:llm-speak-text
   ;; Persistent conversation store & branching
   #:*llm-chats-directory* #:resolve-llm-chats-directory
   #:*llm-notes-directory* #:resolve-llm-notes-directory #:*llm-open-note-fn*
   #:save-conversation #:load-conversation #:load-conversation-index
   #:list-saved-conversations #:delete-conversation
   #:fork-conversation #:format-conversation-markdown #:clip-conversation-to-notes
   ;; Cross-app Generix hooks
   #:*llm-open-workbench-fn* #:*llm-illustrate-fn*
   #:llm-attach-active-buffer #:llm-attach-file #:llm-attach-latest-screenshot
   #:llm-eval-code-block-in-sandbox #:llm-open-code-block-in-workbench
   #:llm-illustrate-turn
   ;; Desktop application & commands
   #:llm-chat #:llm-chat-app #:open-llm-chat #:poll-llm-chat
   #:llm-app-endpoints #:llm-app-endpoint #:llm-app-backend
   #:llm-app-models #:llm-app-model #:llm-app-preset-name
   #:llm-app-telemetry #:llm-app-conversations #:llm-app-conversation
   #:llm-app-pending-attachments #:llm-app-streaming-p #:llm-app-last-eval-result
   #:llm-app-select-endpoint #:llm-app-select-model #:llm-app-load-model #:llm-app-select-preset
   #:llm-app-toggle-sidebar #:llm-app-refresh #:llm-app-new-chat #:llm-app-select-conversation
   #:llm-app-delete-conversation #:llm-app-fork-conversation
   #:llm-app-send-prompt #:llm-app-cancel-stream
   #:llm-app-attach-buffer #:llm-app-attach-file #:llm-app-attach-screenshot
   #:llm-app-clear-attachments #:llm-app-clip-notes #:llm-app-send-to-agent
   #:llm-app-inspect-current #:llm-app-eval-code-block #:llm-app-open-code-block
   #:llm-app-speak-message #:llm-app-illustrate-message
   #:llm-conversation-list #:llm-transcript-view))

(in-package #:generix.llm-chat)

;;; ---------------------------------------------------------------------------
;;; 1. Time & Identifier Helpers
;;; ---------------------------------------------------------------------------

(defvar *llm-id-counter* 0)

(defun %next-llm-id (prefix)
  "Generate a compact, filesystem-safe unique ID string with PREFIX."
  (let ((n (incf *llm-id-counter*))
        (ut (get-universal-time)))
    (format nil "~A-~D-~D" prefix ut n)))

(defun llm-format-iso-date (&optional (ut (get-universal-time)))
  (multiple-value-bind (sec min hr day month year) (decode-universal-time (or ut (get-universal-time)))
    (declare (ignore sec min hr))
    (format nil "~4,'0D-~2,'0D-~2,'0D" year month day)))

(defun llm-format-clock (&optional (ut (get-universal-time)))
  (multiple-value-bind (sec min hr) (decode-universal-time (or ut (get-universal-time)))
    (declare (ignore sec))
    (format nil "~2,'0D:~2,'0D" hr min)))

;;; ---------------------------------------------------------------------------
;;; 2. First-Class CLOS Presentation Models
;;; ---------------------------------------------------------------------------

(defclass llm-endpoint ()
  ((id :initarg :id :initform :avalon :accessor endpoint-id)
   (name :initarg :name :initform "" :accessor endpoint-name)
   (kind :initarg :kind :initform :openai-compat :accessor endpoint-kind)
   (base-url :initarg :base-url :initform "" :accessor endpoint-base-url)
   (api-key-path :initarg :api-key-path :initform nil :accessor endpoint-api-key-path)
   (default-model :initarg :default-model :initform nil :accessor endpoint-default-model))
  (:documentation "An LLM inference backend endpoint (Avalon/llama.cpp, Ollama, Open WebUI, or Mock).
API-KEY-PATH optionally points to a 0600 file; key material is NEVER printed or serialized."))

(defmethod print-object ((ep llm-endpoint) stream)
  (print-unreadable-object (ep stream :type t)
    (format stream "~S ~S (~S ~A)"
            (endpoint-id ep) (endpoint-name ep) (endpoint-kind ep) (endpoint-base-url ep))))

(defun make-llm-endpoint (&rest initargs)
  (apply #'make-instance 'llm-endpoint initargs))

(defvar *default-llm-endpoints*
  (list
   (make-llm-endpoint
    :id :avalon
    :name "Avalon (chungus2 :18190)"
    :kind :openai-compat
    :base-url "http://192.168.1.104:18190/v1"
    :default-model "qwen4-35b-a3b-avalon")
   (make-llm-endpoint
    :id :ollama
    :name "Ollama (chungus2 :11434)"
    :kind :ollama
    :base-url "http://192.168.1.104:11434"
    :default-model "qwen3.8:27b-unsloth")
   (make-llm-endpoint
    :id :open-webui
    :name "Open WebUI (chungus2 :3000)"
    :kind :open-webui
    :base-url "http://192.168.1.104:3000/api"
    :api-key-path "~/.openwebui-api-key"
    :default-model "qwen4-35b-a3b-avalon")
   (make-llm-endpoint
    :id :local-llama
    :name "Localhost (:8080)"
    :kind :openai-compat
    :base-url "http://127.0.0.1:8080/v1"
    :default-model "local-model"))
  "Preconfigured LLM endpoints for the user's fleet (configurable live in the Workbench REPL).")

(defun find-llm-endpoint (id &optional (endpoints *default-llm-endpoints*))
  "Find an LLM-ENDPOINT by ID (keyword or string, case-insensitive)."
  (find id endpoints
        :key #'endpoint-id
        :test (lambda (a b)
                (or (equal a b)
                    (and (or (symbolp a) (stringp a))
                         (or (symbolp b) (stringp b))
                         (string-equal (string a) (string b)))))))

(defclass llm-message ()
  ((id :initarg :id :initform nil :accessor message-id)
   (role :initarg :role :initform :user :accessor message-role)
   (content :initarg :content :initform "" :accessor message-content)
   (thinking :initarg :thinking :initform "" :accessor message-thinking)
   (attachments :initarg :attachments :initform nil :accessor message-attachments)
   (code-blocks :initarg :code-blocks :initform nil :accessor message-code-blocks)
   (model :initarg :model :initform nil :accessor message-model)
   (endpoint-id :initarg :endpoint-id :initform nil :accessor message-endpoint-id)
   (timestamp-ut :initarg :timestamp-ut :initform nil :accessor message-timestamp-ut)
   (tok-per-sec :initarg :tok-per-sec :initform nil :accessor message-tok-per-sec)
   (prompt-tokens :initarg :prompt-tokens :initform nil :accessor message-prompt-tokens)
   (completion-tokens :initarg :completion-tokens :initform nil :accessor message-completion-tokens))
  (:documentation "One conversation turn (:system, :user, or :assistant) with optional thinking,
attachments, parsed fenced code blocks, and streaming throughput telemetry."))

(defmethod initialize-instance :after ((m llm-message) &key)
  (unless (message-id m) (setf (message-id m) (%next-llm-id "msg")))
  (unless (stringp (message-content m)) (setf (message-content m) ""))
  (unless (stringp (message-thinking m)) (setf (message-thinking m) ""))
  (unless (message-timestamp-ut m) (setf (message-timestamp-ut m) (get-universal-time))))

(defun make-llm-message (&rest initargs)
  (apply #'make-instance 'llm-message initargs))

(defclass llm-conversation ()
  ((id :initarg :id :initform nil :accessor conversation-id)
   (title :initarg :title :initform "New Chat" :accessor conversation-title)
   (endpoint-id :initarg :endpoint-id :initform :avalon :accessor conversation-endpoint-id)
   (model :initarg :model :initform nil :accessor conversation-model)
   (system-prompt :initarg :system-prompt :initform "" :accessor conversation-system-prompt)
   (preset-name :initarg :preset-name :initform "Default Assistant" :accessor conversation-preset-name)
   (messages :initarg :messages :initform nil :accessor conversation-messages)
   (created-ut :initarg :created-ut :initform nil :accessor conversation-created-ut)
   (updated-ut :initarg :updated-ut :initform nil :accessor conversation-updated-ut)
   (parent-id :initarg :parent-id :initform nil :accessor conversation-parent-id))
  (:documentation "A local persistent, branchable LLM conversation presentation."))

(defmethod initialize-instance :after ((c llm-conversation) &key)
  (let ((now (get-universal-time)))
    (unless (conversation-id c) (setf (conversation-id c) (%next-llm-id "chat")))
    (unless (stringp (conversation-title c)) (setf (conversation-title c) "New Chat"))
    (unless (stringp (conversation-system-prompt c)) (setf (conversation-system-prompt c) ""))
    (unless (conversation-created-ut c) (setf (conversation-created-ut c) now))
    (unless (conversation-updated-ut c) (setf (conversation-updated-ut c) now))))

(defun make-llm-conversation (&rest initargs)
  (apply #'make-instance 'llm-conversation initargs))

(defclass llm-code-block ()
  ((lang :initarg :lang :initform "" :accessor code-block-lang)
   (code :initarg :code :initform "" :accessor code-block-code)
   (message-id :initarg :message-id :initform nil :accessor code-block-message-id))
  (:documentation "Presentation wrapper for one fenced code block extracted from an LLM reply."))

(defmethod initialize-instance :after ((cb llm-code-block) &key)
  (unless (stringp (code-block-lang cb)) (setf (code-block-lang cb) ""))
  (unless (stringp (code-block-code cb)) (setf (code-block-code cb) "")))

(defun make-llm-code-block (&rest initargs)
  (apply #'make-instance 'llm-code-block initargs))

;;; ---------------------------------------------------------------------------
;;; 3. Live REPL-Editable Presets (*LLM-PRESETS* + DEFCHAT-PRESET)
;;; ---------------------------------------------------------------------------

(defstruct (llm-preset (:conc-name preset-))
  (name "Default Assistant" :type string)
  (system-prompt "" :type string)
  (registered-prompt "" :type string)
  (temperature 0.7f0 :type real)
  (max-tokens 2048 :type integer)
  (description "" :type string))

(defvar *llm-presets* nil
  "Ordered list of LLM-PRESET entries editable live from the Workbench REPL via DEFCHAT-PRESET.")

(defun register-llm-preset (name &key (system-prompt "") (temperature 0.7f0) (max-tokens 2048) (description ""))
  "Define or replace a named chat preset in *LLM-PRESETS* and return it."
  (let* ((preset (make-llm-preset :name name
                                  :system-prompt system-prompt
                                  :registered-prompt system-prompt
                                  :temperature (float temperature 1.0f0)
                                  :max-tokens max-tokens
                                  :description description))
         (existing (position name *llm-presets* :key #'preset-name :test #'string-equal)))
    (if existing
        (setf (nth existing *llm-presets*) preset)
        (setf *llm-presets* (append *llm-presets* (list preset))))
    preset))

(defmacro defchat-preset (name &key (system-prompt "") (temperature 0.7f0) (max-tokens 2048) (description ""))
  "Define or redefine a live chat preset in *LLM-PRESETS*."
  `(register-llm-preset ,name
                        :system-prompt ,system-prompt
                        :temperature ,temperature
                        :max-tokens ,max-tokens
                        :description ,description))

(defun find-llm-preset (name)
  "Look up a chat preset by NAME (case-insensitive), falling back to the first preset."
  (or (and name (find name *llm-presets* :key #'preset-name :test #'string-equal))
      (first *llm-presets*)))

(defun list-llm-presets ()
  "Return the current list of registered LLM-PRESET objects."
  *llm-presets*)

(defchat-preset "Default Assistant"
  :system-prompt "You are a helpful, clear, and accurate local AI assistant running inside Generix DE."
  :temperature 0.7
  :max-tokens 2048
  :description "Balanced general-purpose assistant.")

(defchat-preset "Common Lisp Hacker"
  :system-prompt "You are an expert SBCL Common Lisp and Symbolics Genera hacker. Prefer idiomatic, clean, zero-allocation hot paths, CLOS protocols, and crisp fenced ```lisp examples."
  :temperature 0.4
  :max-tokens 3072
  :description "Idiomatic SBCL, CLOS, and Generix DE hacking.")

(defchat-preset "Systems & Kernel"
  :system-prompt "You are a Linux kernel, C11, Wayland/wlroots, and systems performance engineer. Give exact, concrete explanations with memory/ABI awareness and minimal fluff."
  :temperature 0.3
  :max-tokens 3072
  :description "Low-level C11, Wayland, memory, and kernel work.")

(defchat-preset "Concise Technical"
  :system-prompt "Answer directly and concisely. Lead with the concrete solution, use compact bullet points or code blocks, and avoid filler."
  :temperature 0.2
  :max-tokens 1536
  :description "Short, high-signal technical replies.")

(defchat-preset "Creative / RP"
  :system-prompt "Write vividly with strong voice, tactile imagery, and consistent character/world continuity. Avoid wooden summaries."
  :temperature 0.9
  :max-tokens 4096
  :description "Expressive creative writing and interactive roleplay.")

;;; ---------------------------------------------------------------------------
;;; 4. Presentations, Object Inspector & Secret-Safe Agentic Serialization
;;; ---------------------------------------------------------------------------

(define-presentation-type llm-endpoint (presentation-object)
  "An LLM inference backend endpoint (API keys are strictly redacted).")

(define-presentation-type llm-message (presentation-object)
  "A single message turn in an LLM Studio conversation.")

(define-presentation-type llm-conversation (presentation-object)
  "A persistent, branchable LLM Studio conversation.")

(define-presentation-type llm-code-block (presentation-object)
  "A fenced code block extracted from an LLM reply.")

(defmethod present-object ((ep llm-endpoint))
  (values 'llm-endpoint
          (format nil "~A [~A] (~A)" (endpoint-name ep) (endpoint-kind ep) (endpoint-base-url ep))))

(defmethod present-object ((m llm-message))
  (let* ((txt (message-content m))
         (nl (position #\Newline txt))
         (head (subseq txt 0 (min (or nl (length txt)) 72))))
    (values 'llm-message
            (format nil "[~A] ~A" (string-upcase (symbol-name (message-role m))) head))))

(defmethod present-object ((c llm-conversation))
  (values 'llm-conversation
          (format nil "~A (~D msgs~@[, ~A~])"
                  (conversation-title c) (length (conversation-messages c)) (conversation-model c))))

(defmethod present-object ((cb llm-code-block))
  (let* ((code (code-block-code cb))
         (nl (position #\Newline code))
         (first-line (subseq code 0 (min (or nl (length code)) 60))))
    (values 'llm-code-block
            (format nil "```~A ~A" (if (plusp (length (code-block-lang cb))) (code-block-lang cb) "text")
                    first-line))))

(defmethod inspect-object ((ep llm-endpoint) (body generix.apps::item-list))
  ;; SECURITY: Never expose API key values or secret file paths in inspector output.
  (generix.apps::show-rows body
    (list (format nil "ID            ~S" (endpoint-id ep))
          (format nil "Name          ~A" (endpoint-name ep))
          (format nil "Kind          ~S" (endpoint-kind ep))
          (format nil "Base URL      ~A" (endpoint-base-url ep))
          (format nil "Default Model ~A" (or (endpoint-default-model ep) "(auto)"))
          (format nil "API Key       ~A" (if (endpoint-api-key-path ep) "configured (redacted)" "none")))))

(defmethod inspect-object ((m llm-message) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (remove nil
      (list (format nil "ID            ~A" (message-id m))
            (format nil "Role          ~S" (message-role m))
            (format nil "Model         ~A" (or (message-model m) "(none)"))
            (format nil "Endpoint      ~S" (message-endpoint-id m))
            (format nil "Time          ~A" (llm-format-clock (message-timestamp-ut m)))
            (when (message-tok-per-sec m)
              (format nil "Speed         ~,1F tok/s" (message-tok-per-sec m)))
            (when (or (message-prompt-tokens m) (message-completion-tokens m))
              (format nil "Tokens        ~A prompt / ~A completion"
                      (or (message-prompt-tokens m) "?") (or (message-completion-tokens m) "?")))
            (format nil "Attachments   ~D" (length (message-attachments m)))
            (format nil "Code Blocks   ~D" (length (message-code-blocks m)))
            (when (plusp (length (message-thinking m)))
              (format nil "Thinking      ~D chars" (length (message-thinking m))))
            (format nil "Content       ~A" (subseq (message-content m) 0 (min 240 (length (message-content m)))))))))

(defmethod inspect-object ((c llm-conversation) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (remove nil
      (list (format nil "ID            ~A" (conversation-id c))
            (format nil "Title         ~A" (conversation-title c))
            (format nil "Endpoint      ~S" (conversation-endpoint-id c))
            (format nil "Model         ~A" (or (conversation-model c) "(default)"))
            (format nil "Preset        ~A" (conversation-preset-name c))
            (format nil "Messages      ~D" (length (conversation-messages c)))
            (when (conversation-parent-id c)
              (format nil "Branched From ~A" (conversation-parent-id c)))
            (format nil "Updated       ~A ~A"
                    (llm-format-iso-date (conversation-updated-ut c))
                    (llm-format-clock (conversation-updated-ut c)))))))

(defmethod inspect-object ((cb llm-code-block) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Language      ~A" (if (plusp (length (code-block-lang cb))) (code-block-lang cb) "text"))
          (format nil "Message ID    ~A" (or (code-block-message-id cb) "(none)"))
          (format nil "Length        ~D chars" (length (code-block-code cb)))
          (format nil "Preview       ~A" (subseq (code-block-code cb) 0 (min 240 (length (code-block-code cb))))))))

(defmethod agent:serialize-for-agent ((ep llm-endpoint) &key (detail-level :standard))
  (declare (ignore detail-level))
  ;; SECURITY: Never leak API key file paths or secret values to agent context packets.
  (agent:make-context-packet :llm-endpoint (endpoint-name ep)
    :fields (agent:context-fields
             "ID" (endpoint-id ep)
             "Kind" (endpoint-kind ep)
             "Base URL" (endpoint-base-url ep)
             "Default Model" (endpoint-default-model ep)
             "Auth" (if (endpoint-api-key-path ep) "keyfile configured (redacted)" "none"))))

(defmethod agent:serialize-for-agent ((m llm-message) &key (detail-level :standard))
  (let* ((limit (ecase detail-level (:brief 320) (:standard 2400) (:full 8000)))
         (txt (message-content m))
         (clipped (if (> (length txt) limit) (subseq txt 0 limit) txt)))
    (agent:make-context-packet :llm-message
      (format nil "LLM ~A turn~@[ (~A)~]" (string-downcase (symbol-name (message-role m))) (message-model m))
      :fields (agent:context-fields
               "Message ID" (message-id m)
               "Role" (message-role m)
               "Model" (message-model m)
               "Endpoint" (message-endpoint-id m)
               "Speed" (when (message-tok-per-sec m) (format nil "~,1F tok/s" (message-tok-per-sec m)))
               "Code Blocks" (length (message-code-blocks m))
               "Attachments" (length (message-attachments m)))
      :body clipped
      :language "markdown"
      :truncated-p (> (length txt) limit))))

(defmethod agent:serialize-for-agent ((c llm-conversation) &key (detail-level :standard))
  (let* ((limit (ecase detail-level (:brief 400) (:standard 3200) (:full 10000)))
         (raw (with-output-to-string (out)
                (dolist (m (conversation-messages c))
                  (format out "### ~A~%~A~%~%"
                          (string-capitalize (symbol-name (message-role m)))
                          (message-content m)))))
         (clipped (if (> (length raw) limit) (subseq raw 0 limit) raw)))
    (agent:make-context-packet :llm-conversation (conversation-title c)
      :fields (agent:context-fields
               "Conversation ID" (conversation-id c)
               "Endpoint" (conversation-endpoint-id c)
               "Model" (conversation-model c)
               "Preset" (conversation-preset-name c)
               "Messages" (length (conversation-messages c))
               "Parent ID" (conversation-parent-id c))
      :body clipped
      :language "markdown"
      :truncated-p (> (length raw) limit))))

(defmethod agent:serialize-for-agent ((cb llm-code-block) &key (detail-level :standard))
  (let* ((limit (ecase detail-level (:brief 400) (:standard 3200) (:full 12000)))
         (code (code-block-code cb))
         (clipped (if (> (length code) limit) (subseq code 0 limit) code)))
    (agent:make-context-packet :llm-code-block
      (format nil "Code block (~A)" (if (plusp (length (code-block-lang cb))) (code-block-lang cb) "text"))
      :fields (agent:context-fields
               "Language" (code-block-lang cb)
               "Message ID" (code-block-message-id cb))
      :body clipped
      :language (if (plusp (length (code-block-lang cb))) (code-block-lang cb) "text")
      :truncated-p (> (length code) limit))))

;;; ---------------------------------------------------------------------------
;;; 5. Unified Multi-Backend Protocol
;;; ---------------------------------------------------------------------------

(define-protocol llm-backend-protocol
  "Unified protocol for OpenAI-compatible (Avalon/llama.cpp, Open WebUI), Ollama, and Mock LLM backends."
  (:generic llm-list-models (backend)
   "Return a list of model identifier strings available on BACKEND.")
  (:generic llm-load-model (backend model)
   "Request an explicit preload of MODEL. Signal an error if unsupported or rejected.")
  (:generic llm-probe-telemetry (backend)
   "Return telemetry including :ONLINE-P, :LOADED-MODELS, :LOAD-MODE and :STATUS-TEXT.")
  (:generic llm-stream-chat (backend messages &key model system-prompt temperature max-tokens
                                                   on-token on-thinking on-done on-error cancel-fn)
   "Stream a chat completion from BACKEND, calling ON-TOKEN / ON-THINKING incrementally,
ON-DONE with a stats plist on completion, or ON-ERROR with an error string. Respects CANCEL-FN."))
