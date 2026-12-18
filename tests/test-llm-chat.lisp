;;;; Native Common Lisp LLM Studio (generix/llm-chat) test suite.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-llm-chat.lisp
;;;;   GENERIX_LLM_CHAT_CAPTURE=1 sbcl --noinform --non-interactive --load tests/test-llm-chat.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.llm-chat-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:lc #:generix.llm-chat)
                    (#:ag #:generix.agentic)
                    (#:async #:generix.async)
                    (#:icons #:generix.icons)
                    (#:dm #:generix.desktop-menu)))
(in-package #:generix.llm-chat-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

;;; ---------------------------------------------------------------------------
;;; 1. Unit Tests: Parsers, Codecs, Presets, Persistence, Branching, Security
;;; ---------------------------------------------------------------------------

(defun llm-unit-tests (dir)
  ;; 1. <think>...</think> splitting
  (multiple-value-bind (vis think)
      (lc:split-thinking-text "<think>Step 1: analyze.
Step 2: verify.</think>

Final answer is 42.")
    (check "split-thinking-text separates <think> reasoning from visible content"
      (and (string= "Final answer is 42." vis)
           (search "Step 1: analyze." think)
           (search "Step 2: verify." think)
           (not (search "<think>" vis))
           (not (search "<think>" think)))))

  ;; 2. Fenced code block parsing
  (let* ((md (format nil "Intro text.~%```lisp~%(+ 20 22)~%```~%Middle.~%```c~%int x = 1;~%```~%"))
         (blocks (lc:parse-code-blocks md)))
    (check "parse-code-blocks extracts fenced (LANG CODE) pairs in order"
      (and (= 2 (length blocks))
           (equal '("lisp" "(+ 20 22)") (first blocks))
           (equal '("c" "int x = 1;") (second blocks)))))

  ;; 3. Pure-CL Base64 & vision image data URI encoding
  (let* ((png-path (merge-pathnames "sample.png" dir))
         (rgba (make-array 16 :element-type '(unsigned-byte 8)
                           :initial-contents '(255 0 0 255  0 255 0 255  0 0 255 255  255 255 255 255))))
    (write-rgba-png png-path rgba 2 2)
    (multiple-value-bind (b64 mime) (lc:encode-image-base64 png-path)
      (let ((uri (lc:encode-image-data-uri png-path)))
        (check "Pure-CL base64 encoder encodes RFC 4648 octets and PNG vision data URIs"
          (and (string= "TWFu" (lc:base64-encode-octets #(77 97 110)))
               (string= "TWE=" (lc:base64-encode-octets #(77 97)))
               (string= "TQ==" (lc:base64-encode-octets #(77)))
               (string= "image/png" mime)
               (plusp (length b64))
               (zerop (mod (length b64) 4))
               (uiop:string-prefix-p "data:image/png;base64," uri))))))

  ;; 4. OpenAI SSE & Ollama NDJSON chunk parsing
  (let ((ev1 (lc:parse-openai-sse-line
              "data: {\"choices\":[{\"delta\":{\"reasoning_content\":\"plan\",\"content\":\"hi\"}}],\"timings\":{\"predicted_per_second\":168.5,\"prompt_n\":12,\"predicted_n\":34}}"))
        (ev-done (lc:parse-openai-sse-line "data: [DONE]"))
        (ev-ign (lc:parse-openai-sse-line ": keep-alive"))
        (ol1 (lc:parse-ollama-ndjson-line
              "{\"message\":{\"role\":\"assistant\",\"content\":\"hello\",\"thinking\":\"hmm\"},\"done\":true,\"prompt_eval_count\":20,\"eval_count\":50,\"eval_duration\":500000000}")))
    (check "OpenAI SSE and Ollama NDJSON parsers decode content, thinking, timings, and [DONE]"
      (and (string= "hi" (getf ev1 :content))
           (string= "plan" (getf ev1 :thinking))
           (< (abs (- 168.5 (getf ev1 :tok-per-sec))) 0.1)
           (= 12 (getf ev1 :prompt-tokens))
           (= 34 (getf ev1 :completion-tokens))
           (eq t (getf ev-done :done))
           (null ev-ign)
           (string= "hello" (getf ol1 :content))
           (string= "hmm" (getf ol1 :thinking))
           (eq t (getf ol1 :done))
           (< (abs (- 100.0 (getf ol1 :tok-per-sec))) 0.1)
           (= 20 (getf ol1 :prompt-tokens))
           (= 50 (getf ol1 :completion-tokens)))))

  ;; 5. Live presets & defchat-preset
  (let ((orig (copy-list lc:*llm-presets*)))
    (unwind-protect
         (progn
           (lc:defchat-preset "Unit Test Preset"
             :system-prompt "Speak in haiku." :temperature 0.5 :max-tokens 512)
           (let ((p-cl (lc:find-llm-preset "Common Lisp Hacker"))
                 (p-custom (lc:find-llm-preset "Unit Test Preset")))
             (check "Starter presets and live defchat-preset register and resolve cleanly"
               (and (>= (length lc:*llm-presets*) 6)
                    p-cl (string= "Common Lisp Hacker" (lc:preset-name p-cl))
                    p-custom (string= "Speak in haiku." (lc:preset-system-prompt p-custom))
                    (= 512 (lc:preset-max-tokens p-custom))))))
      (setf lc:*llm-presets* orig)))

  ;; 6. Conversation save / reload / fork / delete
  (let* ((chats-dir (merge-pathnames "chats/" dir))
         (m1 (lc:make-llm-message :role :user :content "Explain arenas in SBCL."))
         (m2 (lc:make-llm-message :role :assistant
                                  :thinking "Consider sb-vm:with-arena."
                                  :content (format nil "Use arenas:~%```lisp~%(+ 1 2)~%```")
                                  :code-blocks '(("lisp" "(+ 1 2)"))
                                  :model "qwen4-35b-a3b-avalon" :tok-per-sec 171.2f0))
         (conv (lc:make-llm-conversation :title "SBCL Arenas" :endpoint-id :avalon
                                         :model "qwen4-35b-a3b-avalon"
                                         :preset-name "Common Lisp Hacker"
                                         :messages (list m1 m2))))
    (lc:save-conversation conv chats-dir)
    (let* ((reloaded (lc:load-conversation (lc:conversation-id conv) chats-dir))
           (forked (lc:fork-conversation reloaded 0)))
      (lc:save-conversation forked chats-dir)
      (let ((idx (lc:load-conversation-index chats-dir)))
        (check "Conversations save atomically, reload intact, and fork with parent-id lineage"
          (and reloaded
               (string= "SBCL Arenas" (lc:conversation-title reloaded))
               (= 2 (length (lc:conversation-messages reloaded)))
               (string= "Consider sb-vm:with-arena."
                        (lc:message-thinking (second (lc:conversation-messages reloaded))))
               (equal (lc:conversation-id conv) (lc:conversation-parent-id forked))
               (= 1 (length (lc:conversation-messages forked)))
               (= 2 (length idx)))))
      (lc:delete-conversation (lc:conversation-id forked) chats-dir)
      (check "delete-conversation removes file and index entry"
        (= 1 (length (lc:load-conversation-index chats-dir))))))

  ;; 7. SilverBullet Markdown note clipping (Lua-delimiter safe)
  (let* ((notes-dir (merge-pathnames "notes/" dir))
         (m (lc:make-llm-message :role :assistant
                                 :content (concatenate 'string "Beware $" "{lua} injection!")
                                 :model "qwen4-35b-a3b-avalon" :tok-per-sec 170.0f0))
         (conv (lc:make-llm-conversation :title "Clipping Safety" :model "qwen4-35b-a3b-avalon"
                                         :messages (list m))))
    (multiple-value-bind (path md) (lc:clip-conversation-to-notes conv :directory notes-dir)
      (let ((disk (uiop:read-file-string path :external-format :utf-8)))
        (check "clip-conversation-to-notes writes valid SilverBullet YAML frontmatter without Lua delimiter"
          (and (probe-file path)
               (string= md disk)
               (search "tags: [clipping, llm-chat]" disk)
               (search "Clipping Safety" disk)
               (not (search (concatenate 'string "$" "{") disk)))))))

  ;; 8. Presentations, serialize-for-agent & strict API key secret redaction
  (let* ((secret-val "sk-super-secret-token-NEVER-LEAK-99999")
         (key-path (merge-pathnames "secret-api.key" dir)))
    (with-open-file (out key-path :direction :output :if-exists :supersede)
      (write-line secret-val out))
    (let* ((ep (lc:make-llm-endpoint :id :open-webui :name "Open WebUI Test"
                                     :kind :open-webui :base-url "http://192.168.1.104:3000/api"
                                     :api-key-path (sb-ext:native-namestring key-path)
                                     :default-model "qwen4-35b-a3b-avalon"))
           (msg (lc:make-llm-message :role :assistant :content "Answer text" :model "qwen4-35b-a3b-avalon"))
           (conv (lc:make-llm-conversation :title "Secret Audit" :messages (list msg)))
           (cb (lc:make-llm-code-block :lang "lisp" :code "(+ 6 7)" :message-id (lc:message-id msg)))
           (p-ep (ag:serialize-for-agent ep))
           (p-msg (ag:serialize-for-agent msg))
           (p-conv (ag:serialize-for-agent conv))
           (p-cb (ag:serialize-for-agent cb))
           (ep-str (princ-to-string ep))
           (ep-md (ag:packet-markdown p-ep)))
      (check "All 4 presentation types serialize cleanly and NEVER leak API key paths or secrets"
        (and (find-presentation-type 'lc:llm-endpoint)
             (find-presentation-type 'lc:llm-message)
             (find-presentation-type 'lc:llm-conversation)
             (find-presentation-type 'lc:llm-code-block)
             (eq 'lc:llm-endpoint (present-object ep))
             (eq 'lc:llm-message (present-object msg))
             (eq 'lc:llm-conversation (present-object conv))
             (eq 'lc:llm-code-block (present-object cb))
             (typep p-ep 'ag:agent-context-packet)
             (typep p-msg 'ag:agent-context-packet)
             (typep p-conv 'ag:agent-context-packet)
             (typep p-cb 'ag:agent-context-packet)
             (not (search secret-val ep-md))
             (not (search "secret-api.key" ep-md))
             (not (search secret-val ep-str))
             (not (search "secret-api.key" ep-str))
             (search "redacted" ep-md)))))

  ;; 9. Live Lisp, Workbench hook, Illustrate hook, and Kokoro TTS hook
  (multiple-value-bind (ok res)
      (lc:llm-eval-code-block-in-sandbox (lc:make-llm-code-block :lang "lisp" :code "(+ 20 22)"))
    (check "llm-eval-code-block-in-sandbox evaluates trusted Lisp and returns formatted result"
      (and ok (search "42" res))))
  (multiple-value-bind (ok res)
      (lc:llm-eval-code-block-in-sandbox "(error \"boom\")")
    (check "llm-eval-code-block-in-sandbox catches errors without unwinding caller"
      (and (not ok) (search "boom" res))))

  (let ((generix.session:*active-session* nil))
    (check "Illustrate cannot report delivery without an active desktop"
      (not (lc:llm-illustrate-turn "bridge")))
    (dolist (receiver (list (constantly nil) (lambda (text) (declare (ignore text)) (error "closed"))))
      (let ((lc:*llm-illustrate-fn* receiver))
        (check "Illustrate reports rejected and failed deliveries"
          (not (lc:llm-illustrate-turn "bridge"))))))

  ;; 10. Icon resolution & Desktop Menu registration
  (let ((ic1 (icons:find-icon :llm-chat))
        (ic2 (icons:find-icon :llm-studio))
        (menu-item (dm:find-desktop-menu-item :llm-chat)))
    (check "Chroma Lithograph :llm-chat / :llm-studio 32x32 icon and Desktop Menu item resolve"
      (and ic1 ic2
           (= 32 (icons:icon-width ic1) (icons:icon-height ic1))
           (= 32 (icons:icon-width ic2) (icons:icon-height ic2))
           (= 10 (length (icons:list-icons)))
           menu-item
           (string-equal "OPEN-LLM-CHAT" (dm:desktop-menu-item-command menu-item))))))

;;; ---------------------------------------------------------------------------
;;; 2. Headless wlroots Compositor UI, Streaming, Cancellation, Capture & 0 B Gate
;;; ---------------------------------------------------------------------------

(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defclass deferred-mock (lc:mock-llm-backend)
  ((ready :initform (sb-thread:make-semaphore) :reader mock-ready)
   (callbacks :accessor mock-callbacks))
  (:default-initargs :sync-p nil))

(defmethod lc:llm-stream-chat ((backend deferred-mock) messages
                               &key model system-prompt temperature max-tokens
                                 on-token on-thinking on-done on-error cancel-fn)
  (declare (ignore messages model system-prompt temperature max-tokens))
  ;; Capture the actual worker callbacks so the test controls the ordering
  ;; of posts relative to selection, Stop and mailbox drain without sleeps.
  (funcall on-token "partial")
  (setf (mock-callbacks backend)
        (list :token on-token :think on-thinking :done on-done :error on-error :cancel cancel-fn))
  (sb-thread:signal-semaphore (mock-ready backend)))

(defun stream-ownership-tests (app win)
  (let ((backend (make-instance 'deferred-mock)))
    (setf (lc:llm-app-backend app) backend)
    (labels ((start ()
               (let ((reply (lc:llm-app-send-prompt app "test question")))
                 (assert (sb-thread:wait-on-semaphore (mock-ready backend) :timeout 5))
                 (lc::%llm-drain-inbox app)
                 (assert (equal "partial" (lc:message-content reply)))
                 reply))
             (saved (chat) (lc:load-conversation (lc:conversation-id chat)))
             (status () (ui-label-text (lc::%llm-status-lbl app)))
             (reject-late (reply callbacks)
               (let ((before (status)))
                 (funcall (getf callbacks :token) " stale")
                 (funcall (getf callbacks :think) "stale thought")
                 (funcall (getf callbacks :error) "stale failure")
                 (funcall (getf callbacks :done) '(:completion-tokens 999))
                 (and (not (lc::%llm-drain-inbox app))
                      (equal before (status))
                      (equal "partial" (lc:message-content reply))
                      (equal "" (lc:message-thinking reply))))))
      (let* ((chat (lc:llm-app-new-chat app))
             (reply (start))
             (callbacks (mock-callbacks backend)))
        (funcall (getf callbacks :done) '(:completion-tokens 50))
        (lc:llm-app-cancel-stream app)
        (check "Stop retires queued completion and late replies without saving"
          (and (reject-late reply callbacks)
               (funcall (getf callbacks :cancel))
               (not (lc:llm-app-streaming-p app))
               (search "unsaved" (status)) (null (saved chat))))
        (let ((next (start)))
          (check "Previous callbacks cannot finish another turn of the same chat"
            (and (reject-late reply callbacks) (lc:llm-app-streaming-p app)
                 (equal "partial" (lc:message-content next)) (null (saved chat))))
          (funcall (getf (mock-callbacks backend) :done) '(:completion-tokens 2))
          (lc::%llm-drain-inbox app)
          (check "A later completion saves prior partial text and ignores duplicate completion"
            (and (reject-late next (mock-callbacks backend))
                 (not (lc:llm-app-streaming-p app))
                 (equal '("test question" "partial" "test question" "partial")
                        (mapcar #'lc:message-content (lc:conversation-messages (saved chat)))))))
        (let* ((other (lc:llm-app-new-chat app))
               (reply (start))
               (pending (list (list :text "sample" "draft attachment"))))
          (setf (ui-value (lc::%llm-composer app)) "draft"
                (lc:llm-app-pending-attachments app) pending
                (lc:conversation-title chat) "unsaved edit")
          (lc:llm-app-select-conversation app chat)
          (check "Opening history preserves the app draft and leaves both disk snapshots alone"
            (and (reject-late reply (mock-callbacks backend))
                 (null (saved other)) (equal "test question" (lc:conversation-title (saved chat)))
                 (equal "draft" (ui-value (lc::%llm-composer app)))
                 (eq pending (lc:llm-app-pending-attachments app))))
          (lc:llm-app-clear-attachments app)
          (setf (ui-value (lc::%llm-composer app)) "")))
      (let* ((parent (lc:llm-app-new-chat app))
             (reply (start))
             (fresh (lc:llm-app-new-chat app)))
        (check "Late events cannot create a saved New Chat"
          (and (reject-late reply (mock-callbacks backend))
               (null (saved parent)) (null (saved fresh))))
        (let* ((reply (start))
               (branch (lc:llm-app-fork-conversation app)))
          (check "Fork stops generation, saving only the chosen branch snapshot"
            (and (reject-late reply (mock-callbacks backend))
                 (funcall (getf (mock-callbacks backend) :cancel))
                 (not (lc:llm-app-streaming-p app)) (null (saved fresh))
                 (equal "partial" (lc:message-content (second (lc:conversation-messages (saved branch)))))))
          (let ((reply (start)))
            (lc:llm-app-delete-conversation app branch)
            (let ((index (lc:load-conversation-index)))
              (check "Late callbacks cannot restore a deleted conversation or save its successor"
                (and (reject-late reply (mock-callbacks backend))
                     (null (saved branch)) (equal index (lc:load-conversation-index))
                     (not (find (lc:conversation-id branch) (lc:llm-app-conversations app)
                                :test #'equal :key #'lc:conversation-id))))))))
      (let* ((chat (lc:llm-app-new-chat app))
             (reply (start))
             (callbacks (mock-callbacks backend)))
        (invoke-command 'close-window (window-entry win))
        (check "Window closure retires the stream before further replies can save the chat"
          (and (not (native-window-live-p win)) (funcall (getf callbacks :cancel))
               (reject-late reply callbacks) (null (saved chat))))))))

(defun compositor-tests (s dir)
  (let* ((lc:*llm-chats-directory* (merge-pathnames "live-chats/" dir))
         (lc:*llm-notes-directory* (merge-pathnames "live-notes/" dir))
         (opened-wb nil)
         (illustrated nil)
         (spoken nil)
         (lc:*llm-open-workbench-fn* (lambda (lang code)
                                       (push (cons lang code) opened-wb)
                                       (values t "llm-snippet-1.lisp")))
         (lc:*llm-illustrate-fn* (lambda (prompt) (push prompt illustrated)))
         (lc:*llm-tts-command-fn* (lambda (txt url voice) (push (list txt url voice) spoken)))
         (backend (make-instance 'lc:mock-llm-backend :sync-p t))
         (sample-png (merge-pathnames "vision-shot.png" dir)))
    ;; Write a valid PNG to test vision screenshot attachment end-to-end
    (write-rgba-png sample-png
                    (make-array 16 :element-type '(unsigned-byte 8)
                                :initial-contents '(110 66 173 255  27 125 76 255  245 242 232 255  24 24 22 255))
                    2 2)

    ;; 1. Launch LLM Studio with mock backend
    (let* ((win (lc:open-llm-chat :backend backend))
           (app (and win (native-window-app win))))
      (pump s 6)
      (check "LLM Studio window opens live with mock models and VRAM/ctx/tok/s telemetry"
        (and win (native-window-live-p win)
             (typep app 'lc:llm-chat-app)
             (= 3 (length (lc:llm-app-models app)))
             (string= "qwen4-35b-a3b-avalon" (lc:llm-app-model app))
             (getf (lc:llm-app-telemetry app) :online-p)
             (search "14.7 GiB" (getf (lc:llm-app-telemetry app) :status-text))))

      ;; 2. Attach vision screenshot + send streaming turn end-to-end
      (lc:llm-app-select-preset app "Common Lisp Hacker")
      (lc:llm-app-attach-screenshot app sample-png)
      (check "Screenshot attaches cleanly as pending :image attachment"
        (and (= 1 (length (lc:llm-app-pending-attachments app)))
             (eq :image (first (first (lc:llm-app-pending-attachments app))))))

      (lc:llm-app-send-prompt app "Inspect this frame and give me a quick Lisp throughput check.")
      (pump s 4)
      (let* ((conv (lc:llm-app-conversation app))
             (msgs (lc:conversation-messages conv))
             (asst (second msgs))
             (blocks (lc:extract-message-code-blocks asst)))
        (check "Streaming turn parses <think>, content, fenced Lisp code block, vision payload, and saves chat"
          (and (= 2 (length msgs))
               (null (lc:llm-app-pending-attachments app))
               (plusp (length (lc:message-thinking asst)))
               (search "Base64 data URI" (lc:message-content asst))
               (= 1 (length blocks))
               (string-equal "lisp" (lc:code-block-lang (first blocks)))
               (lc:load-conversation (lc:conversation-id conv) lc:*llm-chats-directory*)))

        ;; Expand the assistant thinking card & evaluate the code block so the demo screenshot is rich!
        (setf (gethash (lc:message-id asst) (lc::tv-expanded-think-ids (lc::%llm-transcript app))) t)
        (lc::%llm-refresh-transcript app)
        (let ((banner (lc::%llm-confirmation app)))
          (flet ((request () (lc::%llm-handle-transcript-action app :code-eval 1 (first blocks))))
            (request)
            (check "Eval must disclose the live process before any code runs"
              (and (ui-visible-p banner)
                   (search "desktop process" (ui-label-text (generix.ui::banner-prompt-label banner)))
                   (equal "" (lc:llm-app-last-eval-result app))))
            (app-handle-key app win (session-engine s) 0 #xff1b 0 1)
            (generix.ui::banner-trigger-confirm banner)
            (check "Escape drops the evaluation callback"
              (and (not (ui-visible-p banner)) (equal "" (lc:llm-app-last-eval-result app))))
            (request)
            (lc::%llm-refresh-transcript app)
            (generix.ui::banner-trigger-confirm banner)
            (check "Changing the displayed transcript cancels the pending evaluation"
              (equal "" (lc:llm-app-last-eval-result app)))
            (request)
            (generix.ui::banner-trigger-confirm banner)
            (let ((res (lc:llm-app-last-eval-result app)))
              (check "Explicit confirmation runs the trusted mock Lisp block"
                (and (search ":MEAN 171" res) (search ":PEAK 174" res))))))
        (lc:llm-app-open-code-block app (first blocks))
        (lc:llm-app-speak-message app asst)
        (lc::%llm-handle-transcript-action app :turn-illustrate 1 asst)
        (check "Illustrate waits for replacement consent" (null illustrated))
        (generix.ui::banner-trigger-confirm (lc::%llm-confirmation app))
        (pump s 4)
        (check "Code-block Workbench handoff, Kokoro TTS hook, and Illustrate hook work cleanly"
          (and (= 1 (length opened-wb))
               (= 1 (length spoken))
               (= 1 (length illustrated))))

        ;; Fork conversation so the sidebar shows both parent & branched ↳ conversation in the screenshot!
        (let* ((orig-conv conv)
               (branch (lc:llm-app-fork-conversation app 1)))
          (pump s 4)
          (check "Forking conversation creates child with parent-id and 2 conversations in sidebar"
            (and branch
                 (equal (lc:conversation-id orig-conv) (lc:conversation-parent-id branch))
                 (= 2 (length (lc:llm-app-conversations app)))))

          ;; Capture demo screenshot while thinking card, code block, live Lisp, and branched sidebar are visible!
          (when (uiop:getenvp "GENERIX_LLM_CHAT_CAPTURE")
            (capture s "build/llm-chat-demo.png"))))

      ;; 3. Clip to Notes & Present to Agent
      (multiple-value-bind (npath _md) (lc:llm-app-clip-notes app)
        (declare (ignore _md))
        (check "llm-app-clip-notes writes SilverBullet Markdown note to notes directory"
          (and npath (probe-file npath))))
      (let ((before (length (ag:list-dispatch-history))))
        (lc:llm-app-send-to-agent app)
        (check "llm-app-send-to-agent dispatches conversation to Agent Desk"
          (> (length (ag:list-dispatch-history)) before)))

      ;; 4. Async streaming + mid-stream cancellation test
      (let ((async-backend (make-instance 'lc:mock-llm-backend :sync-p nil :chunk-delay-s 0.04)))
        (setf (lc:llm-app-backend app) async-backend)
        (lc:llm-app-new-chat app)
        (lc:llm-app-send-prompt app "Stream slowly so we can cancel mid-flight.")
        (check "Async stream enters streaming state immediately"
          (lc:llm-app-streaming-p app))
        (sleep 0.09)
        (pump s 3)
        (lc:llm-app-cancel-stream app)
        (sleep 0.12)
        (pump s 4)
        (check "Cancelling an active async stream stops generation cleanly"
          (not (lc:llm-app-streaming-p app))))

      ;; 5. Strict 0 B idle allocation gate across 4,096 idle session-step calls
      (setf (lc:llm-app-backend app) backend)
      (generix.notifications:dismiss-notification :all)
      (sb-ext:gc :full t)
      (pump s 12)
      (dotimes (i 60) (session-step s :timeout-ms 0))
      (let* ((root (ui-app-root app))
             (paints-before (ui-paint-count root))
             (bytes-before (sb-ext:get-bytes-consed)))
        (dotimes (i 4096) (session-step s :timeout-ms 0))
        (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before)))
          (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
          (check "4096 idle session-step calls allocate 0 B with 0 repaints"
            (and (zerop bytes) (= paints-before (ui-paint-count root))))))
      ;; 6. Exercise exact callback ordering through final window close.
      (stream-ownership-tests app win))))

(ensure-directories-exist "build/")
(with-checks ("LLM Studio (generix/llm-chat)")
  (with-temp-dir (dir "llm-chat-" :in "build/")
    (llm-unit-tests dir)
    (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
      (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
    (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect (compositor-tests s dir) (destroy-desktop-session s)))))
(format t "~&LLM Studio checks passed.~%")
