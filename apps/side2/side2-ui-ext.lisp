(in-package #:generix.side2-ui)

(export '(side2-nav-tree
          side2-node-status-dot
          side2-status-glyph
          *status-spinner-frames*
          *status-glyph-blocked*
          *status-glyph-done-unread*
          *status-glyph-idle*
          *status-spinner-interval-ms*
          *status-spinner-animate-p*
          side2-tick-status-spinner
          side2-auto-claim-p
          set-side2-auto-claim
          *side2-names-path*
          *side2-names-persist-p*
          side2-terminal-custom-name
          side2-terminal-display-name
          side2-rename-terminal
          side2-begin-rename-terminal
          side2-save-terminal-names
          side2-load-terminal-names
          *side2-tree-font-size*
          side2-tree-font-size
          set-side2-tree-font-size
          *side2-notify-on-idle-p*
          side2-begin-add-space
          side2-cancel-add-space
          side2-commit-add-space))

;;; ===========================================================================
;;; 1. Antigravity (agy) JSONL Transcript Parser & Large Transcript Catch-Up
;;; ===========================================================================

(defparameter *chat-tail-chunk-bytes* 262144
  "Maximum bytes requested per TranscriptTail / TranscriptWatch chunk.")
(defparameter *chat-skip-threshold-bytes* 524288
  "When initial TranscriptWatch leaves more than this many bytes unread, jump straight to the tail.")
(defparameter *chat-max-catchup-chunks* 6
  "Maximum chained TranscriptTail chunks on initial catch-up before re-watching at EOF.")

(defparameter *agy-arg-priority-keys*
  '("Path" "CommandLine" "TargetFile" "AbsolutePath" "SearchPath" "Query" "Url"
    "file_path" "path" "command" "pattern" "query" "url")
  "Ordered tool-call argument keys surfaced as the concise tool detail in Chat view.")

(defparameter *agy-ignored-types*
  '("GENERIC" "RUN_COMMAND" "VIEW_FILE" "WRITE_TO_FILE" "REPLACE_FILE_CONTENT"
    "MULTI_REPLACE_FILE_CONTENT" "FIND_BY_NAME" "GREP_SEARCH" "LIST_DIR"
    "EPHEMERAL_MESSAGE" "CONVERSATION_HISTORY" "THINKING" "REASONING"
    "TASK_BOUNDARY" "NOTIFY_USER" "COMMAND_STATUS")
  "Noisy Antigravity transcript step types ignored unless they carry status=ERROR.")

(defun %trim-ws (s)
  (if (stringp s)
      (string-trim '(#\Space #\Tab #\Newline #\Return) s)
      ""))

(defun %strip-tag-wrapper (text open-tag close-tag)
  "Extract trimmed content inside OPEN-TAG ... CLOSE-TAG if present, else trimmed TEXT."
  (let ((s (if (stringp text) text "")))
    (let ((start (search open-tag s)))
      (if start
          (let* ((inner-start (+ start (length open-tag)))
                 (end (search close-tag s :start2 inner-start)))
            (if end
                (%trim-ws (subseq s inner-start end))
                (%trim-ws s)))
          (%trim-ws s)))))

(defun %agy-unquote-arg (val)
  "Antigravity encodes each tool arg value as a JSON string (e.g. \"\\\"ls -la\\\"\"). Decode it."
  (if (and (stringp val) (plusp (length val))
           (member (char val 0) '(#\" #\[ #\{)))
      (let ((decoded (ignore-errors (generix.json:parse-json val))))
        (if (not (null decoded)) decoded val))
      val))

(defun %agy-format-arg-val (val)
  (let ((unquoted (%agy-unquote-arg val)))
    (cond ((stringp unquoted) (%trim-ws unquoted))
          ((vectorp unquoted)
           (let ((parts (loop for el across unquoted
                              for i from 0 below 4
                              for s = (cond ((stringp el) el)
                                            ((or (numberp el) (symbolp el)) (princ-to-string el))
                                            (t nil))
                              when (and s (plusp (length s))) collect s)))
             (format nil "~{~A~^ ~}" parts)))
          ((numberp unquoted) (princ-to-string unquoted))
          (t ""))))

(defun %agy-tool-args-detail (args)
  "Summarize Antigravity tool_calls[].args into a short human-readable string."
  (cond
    ((hash-table-p args)
     (or (loop for k in *agy-arg-priority-keys*
               for raw = (generix.json:json-field args k)
               for formatted = (when raw (%agy-format-arg-val raw))
               when (and formatted (plusp (length formatted)))
                 return formatted)
         (let ((fallback (%tool-input-detail args)))
           (when (and (stringp fallback) (plusp (length fallback)))
             (%agy-format-arg-val fallback)))
         (block first-str
           (maphash (lambda (k v)
                      (declare (ignore k))
                      (let ((formatted (%agy-format-arg-val v)))
                        (when (plusp (length formatted))
                          (return-from first-str formatted))))
                    args)
           "")))
    ((stringp args) (%agy-format-arg-val args))
    (t "")))

(defparameter *tool-diff-names*
  '("edit_file" "Edit" "replace_file_content" "multi_replace_file_content"
    "write_file" "Write" "write_to_file")
  "Tool names inspected for inline mini-diff extraction in Side2 Chat mode.")

(defun %split-lines-capped (text max-lines &optional (max-cols 140))
  "Split TEXT into up to MAX-LINES displayable lines, each capped at MAX-COLS."
  (when (and (stringp text) (plusp (length text)))
    (let ((lines (uiop:split-string text :separator '(#\Newline)))
          (out nil)
          (count 0))
      (dolist (ln lines)
        (when (>= count max-lines) (return))
        (let ((clean (string-right-trim '(#\Return) ln)))
          (push (display-text clean max-cols) out)
          (incf count)))
      (nreverse out))))

(defun %extract-pair-diff (old-raw new-raw &optional (max-each 8))
  "Build (:del . line) / (:add . line) pairs from OLD-RAW and NEW-RAW strings."
  (let* ((old-str (let ((u (%agy-unquote-arg old-raw))) (when (stringp u) u)))
         (new-str (let ((u (%agy-unquote-arg new-raw))) (when (stringp u) u)))
         (diff nil))
    (when (and old-str (plusp (length old-str)))
      (dolist (ln (%split-lines-capped old-str max-each 120))
        (push (cons :del ln) diff)))
    (when (and new-str (plusp (length new-str)))
      (dolist (ln (%split-lines-capped new-str max-each 120))
        (push (cons :add ln) diff)))
    (nreverse diff)))

(defun %extract-tool-diff (tool-name args)
  "Extract a compact list of (KIND . TEXT) diff lines (:del/:add/:ctx) for edit/write tools."
  (when (and (stringp tool-name) (hash-table-p args)
             (member tool-name *tool-diff-names* :test #'string-equal))
    (let ((old-v (or (generix.json:json-field args "old_string")
                     (generix.json:json-field args "Target")
                     (generix.json:json-field args "TargetContent")))
          (new-v (or (generix.json:json-field args "new_string")
                     (generix.json:json-field args "Replacement")
                     (generix.json:json-field args "ReplacementContent")))
          (edits (let ((raw (or (generix.json:json-field args "Edits")
                                (generix.json:json-field args "ReplacementChunks"))))
                   (%agy-unquote-arg raw)))
          (content (or (generix.json:json-field args "Content")
                       (generix.json:json-field args "CodeContent")
                       (generix.json:json-field args "content"))))
      (cond
        ((or old-v new-v)
         (%extract-pair-diff old-v new-v 8))
        ((or (vectorp edits) (listp edits))
         (let ((all nil) (total 0))
           (flet ((add-chunk (chunk)
                    (when (and (hash-table-p chunk) (< total 16))
                      (let ((o (or (generix.json:json-field chunk "Target")
                                   (generix.json:json-field chunk "TargetContent")
                                   (generix.json:json-field chunk "old_string")))
                            (n (or (generix.json:json-field chunk "Replacement")
                                   (generix.json:json-field chunk "ReplacementContent")
                                   (generix.json:json-field chunk "new_string"))))
                        (dolist (pair (%extract-pair-diff o n 4))
                          (when (< total 16)
                            (push pair all)
                            (incf total)))))))
             (if (vectorp edits)
                 (loop for c across edits do (add-chunk c))
                 (dolist (c edits) (add-chunk c))))
           (nreverse all)))
        (content
         (%extract-pair-diff nil content 8))
        (t nil)))))

(defun %format-tool-args (args &optional has-diff-p)
  "Format tool ARGS hash-table into a clean multi-line summary for an expanded tool card."
  (cond
    ((hash-table-p args)
     (let ((lines nil) (count 0)
           (skip (when has-diff-p
                   '("old_string" "new_string" "Target" "Replacement"
                     "TargetContent" "ReplacementContent" "Edits"
                     "ReplacementChunks" "Content" "CodeContent" "content"))))
       (maphash (lambda (k v)
                  (when (and (< count 6)
                             (not (and skip (member k skip :test #'string-equal))))
                    (let ((fv (%agy-format-arg-val v)))
                      (when (plusp (length fv))
                        (push (format nil "~A: ~A" k (display-text fv 96)) lines)
                        (incf count)))))
                args)
       (when lines
         (format nil "~{~A~^~%~}" (nreverse lines)))))
    ((and (stringp args) (plusp (length (%trim-ws args))))
     (display-text (%trim-ws args) 240))
    (t nil)))

(defun %extract-result-text (raw)
  "Flatten a tool_result or step output field (string or block vector) into concise text."
  (cond
    ((stringp raw) (%trim-ws raw))
    ((vectorp raw)
     (let ((parts nil))
       (loop for b across raw do
         (cond ((stringp b) (push b parts))
               ((hash-table-p b)
                (let ((t1 (or (generix.json:json-field b "text")
                              (generix.json:json-field b "output")
                              (generix.json:json-field b "content"))))
                  (when (and (stringp t1) (plusp (length t1)))
                    (push t1 parts))))))
       (%trim-ws (format nil "~{~A~^~%~}" (nreverse parts)))))
    (t "")))

(defun %cap-tool-output (text &optional (max-chars 1200))
  (let ((trimmed (%trim-ws text)))
    (when (plusp (length trimmed))
      (if (> (length trimmed) max-chars)
          (concatenate 'string (subseq trimmed 0 max-chars) "...")
          trimmed))))

(defun %parse-agy-jsonl-entry (obj base-dir &optional pending-tools)
  "Parse one Antigravity (agy) JSONL object.
Returns (VALUES chat-messages handled-p new-pending-pairs)."
  (let ((type (generix.json:json-field obj "type")))
    (cond
      ((equal type "USER_INPUT")
       (let ((inner (%strip-tag-wrapper (generix.json:json-field obj "content")
                                        "<USER_REQUEST>" "</USER_REQUEST>")))
         (values (when (plusp (length inner))
                   (list (make-chat-message :role :user :text inner
                                            :file-refs (extract-file-refs inner base-dir))))
                 t nil)))
      ((equal type "PLANNER_RESPONSE")
       (let ((messages nil)
             (added-tools nil)
             (content (%trim-ws (generix.json:json-field obj "content")))
             (model (let ((m (or (generix.json:json-field obj "model")
                                 (generix.json:json-field obj "model_name")
                                 (generix.json:json-field obj "modelName"))))
                      (when (and (stringp m) (plusp (length (%trim-ws m))))
                        (%trim-ws m))))
             (calls (generix.json:json-field obj "tool_calls")))
         (when (plusp (length content))
           (push (make-chat-message :role :assistant :text content
                                    :model model
                                    :file-refs (extract-file-refs content base-dir))
                 messages))
         (flet ((emit-call (call)
                  (when (hash-table-p call)
                    (let* ((name-raw (or (generix.json:json-field call "name") "tool"))
                           (name (if (stringp name-raw) name-raw (princ-to-string name-raw)))
                           (args (generix.json:json-field call "args"))
                           (call-id (or (generix.json:json-field call "id")
                                        (generix.json:json-field call "tool_call_id")))
                           (detail (display-text (%agy-tool-args-detail args) 80))
                           (diff (%extract-tool-diff name args))
                           (args-str (%format-tool-args args (not (null diff))))
                           (msg (make-chat-message :role :tool
                                                   :tool-name name
                                                   :tool-detail detail
                                                   :tool-args args-str
                                                   :tool-diff diff
                                                   :file-refs (extract-file-refs detail base-dir))))
                      (push msg messages)
                      (push (cons call-id msg) added-tools)))))
           (cond ((vectorp calls) (loop for c across calls do (emit-call c)))
                 ((listp calls) (dolist (c calls) (emit-call c)))))
         (values (nreverse messages) t (nreverse added-tools))))
      ((or (equal type "SYSTEM_MESSAGE") (equal type "ERROR_MESSAGE"))
       (let* ((is-err (equal type "ERROR_MESSAGE"))
              (err-field (generix.json:json-field obj "error"))
              (content-field (generix.json:json-field obj "content"))
              (raw (if is-err (or err-field content-field "") (or content-field err-field "")))
              (stripped (%strip-tag-wrapper raw "<SYSTEM_MESSAGE>" "</SYSTEM_MESSAGE>"))
              (text (cond ((zerop (length stripped)) "")
                          ((and is-err
                                (not (and (>= (length stripped) 6)
                                          (string-equal "Error:" stripped :end2 6))))
                           (concatenate 'string "Error: " stripped))
                          (t stripped)))
              (capped (if (> (length text) 2000) (subseq text 0 2000) text)))
         (values (when (plusp (length capped))
                   (list (make-chat-message :role :system :text capped
                                            :file-refs (extract-file-refs capped base-dir))))
                 t nil)))
      ((equal type "CHECKPOINT")
       (values (list (make-chat-message :role :system :text "Context compacted")) t nil))
      ((or (member type *agy-ignored-types* :test #'equal)
           (equal (generix.json:json-field obj "source") "MODEL"))
       (let* ((status (generix.json:json-field obj "status"))
              (err (%trim-ws (generix.json:json-field obj "error")))
              (out-raw (or (generix.json:json-field obj "output")
                           (generix.json:json-field obj "result")
                           (generix.json:json-field obj "CombinedOutput")
                           (generix.json:json-field obj "stdout")
                           (generix.json:json-field obj "content")))
              (out-text (%cap-tool-output (%extract-result-text out-raw)))
              (call-id (or (generix.json:json-field obj "tool_call_id")
                           (generix.json:json-field obj "id")))
              (is-err (equal status "ERROR"))
              (target (when pending-tools
                        (or (and call-id
                                 (cdr (find call-id pending-tools :key #'car :test #'equal)))
                            (cdr (find-if (lambda (pair)
                                            (null (chat-message-tool-output (cdr pair))))
                                          pending-tools))))))
         (when target
           (cond
             ((and is-err (plusp (length err)))
              (setf (chat-message-tool-error-p target) t
                    (chat-message-tool-output target) (%cap-tool-output err)))
             (out-text
              (setf (chat-message-tool-output target) out-text)
              (when is-err
                (setf (chat-message-tool-error-p target) t)))))
         (if (and is-err (plusp (length err)))
             (let ((msg (display-text (if (and (>= (length err) 6)
                                               (string-equal "Error:" err :end2 6))
                                          err
                                          (concatenate 'string "Error: " err))
                                      240)))
               (values (list (make-chat-message :role :system :text msg
                                                :file-refs (extract-file-refs err base-dir)))
                       t nil))
             (values nil t nil))))
      (t (values nil nil nil)))))

(defun %parse-claude-content-ext (role content base-dir model pending-tools)
  "Enriched Claude/Codex block parser preserving model, tool-args, tool-diff, and tool_result pairing."
  (let ((messages nil)
        (added-tools nil))
    (cond
      ((stringp content)
       (let ((trimmed (%trim-ws content)))
         (when (plusp (length trimmed))
           (push (make-chat-message :role role :text trimmed
                                    :model (when (eq role :assistant) model)
                                    :file-refs (extract-file-refs trimmed base-dir))
                 messages))))
      ((vectorp content)
       (let ((text-buf (make-string-output-stream))
             (has-text nil))
         (flet ((flush-text ()
                  (when has-text
                    (let ((txt (%trim-ws (get-output-stream-string text-buf))))
                      (when (plusp (length txt))
                        (push (make-chat-message :role role :text txt
                                                 :model (when (eq role :assistant) model)
                                                 :file-refs (extract-file-refs txt base-dir))
                              messages)))
                    (setf text-buf (make-string-output-stream) has-text nil))))
           (loop for block across content
                 when (hash-table-p block) do
                   (let ((btype (generix.json:json-field block "type")))
                     (cond
                       ((equal btype "tool_use")
                        (flush-text)
                        (let* ((name (or (generix.json:json-field block "name") "tool"))
                               (tid (generix.json:json-field block "id"))
                               (input (generix.json:json-field block "input"))
                               (detail (display-text (%tool-input-detail input) 80))
                               (diff (%extract-tool-diff name input))
                               (args-str (%format-tool-args input (not (null diff))))
                               (refs (extract-file-refs detail base-dir))
                               (m (make-chat-message :role :tool :text ""
                                                     :tool-name name :tool-detail detail
                                                     :tool-args args-str :tool-diff diff
                                                     :file-refs refs)))
                          (push m messages)
                          (push (cons tid m) added-tools)))
                       ((equal btype "tool_result")
                        (let* ((tid (generix.json:json-field block "tool_use_id"))
                               (is-err (eq t (generix.json:json-field block "is_error")))
                               (out-text (%cap-tool-output
                                          (%extract-result-text (generix.json:json-field block "content"))))
                               (target (when pending-tools
                                         (or (and tid
                                                  (cdr (find tid pending-tools :key #'car :test #'equal)))
                                             (cdr (find-if (lambda (pair)
                                                             (null (chat-message-tool-output (cdr pair))))
                                                           pending-tools))))))
                          (when target
                            (when out-text
                              (setf (chat-message-tool-output target) out-text))
                            (when is-err
                              (setf (chat-message-tool-error-p target) t)))))
                       (t
                        (let ((txt (or (generix.json:json-field block "text")
                                       (generix.json:json-field block "output_text"))))
                          (when (and (stringp txt) (plusp (length txt)))
                            (when has-text (terpri text-buf))
                            (write-string txt text-buf)
                            (setf has-text t)))))))
           (flush-text)))))
    (values (nreverse messages) (nreverse added-tools))))

(defun %parse-transcript-jsonl-ext (text &optional base-dir)
  "Enriched JSONL transcript parser supporting Antigravity, Claude Code, Codex, and generic
transcripts with model metadata, tool args, inline mini-diffs, tool output pairing, and turn indices."
  (when (and (stringp text) (plusp (length text)))
    (let* ((messages nil)
           (existing-unpaired
             (when *chat-pairing-app*
               (loop for m in (chat-messages-data *chat-pairing-app*)
                     when (and (eq (chat-message-role m) :tool)
                               (null (chat-message-tool-output m)))
                       collect (cons nil m))))
           (pending-tools (copy-list existing-unpaired))
           (turn-idx 0))
      (flet ((record-msgs (new-msgs added-tools)
               (dolist (pair added-tools)
                 (setf pending-tools (nconc pending-tools (list pair))))
               (dolist (m new-msgs)
                 (when (eq (chat-message-role m) :user)
                   (incf turn-idx)
                   (setf (chat-message-turn-index m) turn-idx))
                 (push m messages))))
        (dolist (raw (uiop:split-string text :separator '(#\Newline)))
          (let ((line (string-trim '(#\Space #\Tab #\Return) raw)))
            (when (and (plusp (length line)) (char= #\{ (char line 0)))
              (let ((parsed (ignore-errors (generix.json:parse-json line))))
                (when (hash-table-p parsed)
                  (multiple-value-bind (agy-msgs handled-p added)
                      (%parse-agy-jsonl-entry parsed base-dir pending-tools)
                    (if handled-p
                        (record-msgs agy-msgs added)
                        (let ((type (generix.json:json-field parsed "type"))
                              (msg (generix.json:json-field parsed "message")))
                          (cond
                            ((and (member type '("user" "assistant") :test #'equal)
                                  (hash-table-p msg))
                             (let* ((mrole (%role-keyword (or (generix.json:json-field msg "role") type)))
                                    (model (let ((m (generix.json:json-field msg "model")))
                                             (when (and (stringp m) (plusp (length (%trim-ws m))))
                                               (%trim-ws m)))))
                               (multiple-value-bind (cmsgs ctools)
                                   (%parse-claude-content-ext
                                    mrole (generix.json:json-field msg "content")
                                    base-dir model pending-tools)
                                 (record-msgs cmsgs ctools))))
                            (t
                             (let ((fallback (%parse-jsonl-entry parsed base-dir)))
                               (record-msgs fallback nil)))))))))))))
      (when (and *chat-pairing-app* existing-unpaired (fboundp 'refresh-moshi-tool-card-for-message))
        (dolist (pair existing-unpaired)
          (let ((m (cdr pair)))
            (when (or (chat-message-tool-output m) (chat-message-tool-error-p m))
              (funcall 'refresh-moshi-tool-card-for-message *chat-pairing-app* m)))))
      (nreverse messages))))

(defun %chat-watch-active-p (app tok)
  (and (not (closed-p app)) (= tok (chat-watch-token app))))

(defun %chat-surface-error (app message fallback)
  (setf (chat-status-text app)
        (if (and (stringp message) (plusp (length message))) message fallback))
  (refresh-chat-ui app))

(defun %chat-rewatch-at-eof (app daemon path tok offset)
  "Re-subscribe TranscriptWatch at OFFSET so live daemon pushes stream from EOF."
  (when (and (%chat-watch-active-p app tok) (side2-daemon-live-p daemon))
    (side2-transcript-watch
     daemon path :offset (max 0 offset) :max-bytes *chat-tail-chunk-bytes*
     :continuation
     (lambda (ev)
       (when (%chat-watch-active-p app tok)
         (case (getf ev :kind)
           (:error
            (%chat-surface-error app (getf ev :message) "Could not watch transcript"))
           (:transcript-update
            (ingest-chat-transcript-chunk app ev :allow-truncate nil))))))))

(defun %chat-catchup-tail (app daemon path tok cur-offset remaining)
  "Chain TranscriptTail up to REMAINING chunks to reach EOF, then re-watch at EOF."
  (when (and (%chat-watch-active-p app tok) (side2-daemon-live-p daemon))
    (side2-transcript-tail
     daemon path :offset (max 0 cur-offset) :max-bytes *chat-tail-chunk-bytes*
     :continuation
     (lambda (cev)
       (when (%chat-watch-active-p app tok)
         (case (getf cev :kind)
           (:error
            (%chat-surface-error app (getf cev :message) "Could not read transcript"))
           (:transcript-chunk
            (ingest-chat-transcript-chunk app cev :allow-truncate nil)
            (let ((next-off (or (getf cev :next-offset) cur-offset))
                  (fsize (or (getf cev :file-size) 0)))
              (if (and (> fsize next-off) (> next-off cur-offset) (> remaining 1))
                  (%chat-catchup-tail app daemon path tok next-off (1- remaining))
                  (%chat-rewatch-at-eof app daemon path tok next-off))))))))))

(defun %sync-chat-watch-ext (app)
  "Ensure the active terminal's transcript watch matches (TERM-VIEW-MODE APP) and tab visibility,
with error surfacing and large-transcript backfill / tail-skip catch-up."
  (let* ((node (widget app :terminal-view))
         (terminal (and node (term-terminal node)))
         (want (and (not (closed-p app))
                    (terminal-shown-p app)
                    (eq (term-view-mode app) :chat)
                    terminal
                    (side2-daemon-live-p (side2-object-daemon terminal)))))
    (cond
      ((not want)
       (when (or (chat-watch-path app) (chat-watch-terminal app))
         (chat-stop-watch app)))
      ((not (eq terminal (chat-watch-terminal app)))
       (chat-stop-watch app)
       (let ((daemon (side2-object-daemon terminal))
             (tok (incf (chat-watch-token app))))
         (setf (chat-watch-terminal app) terminal
               (chat-watch-daemon app) daemon)
         (clear-chat-messages app)
         (cond
           ((not (side2-transcript-available-p))
            (setf (chat-status-text app)
                  "Transcript streaming requires ABI 5 side2 shim — switch to PTY or rebuild libgenerix_side2.so")
            (refresh-chat-ui app))
           (t
            (setf (chat-status-text app) "Finding agent transcript...")
            (refresh-chat-ui app)
            (side2-transcript-find
             terminal
             :continuation
             (lambda (event)
               (when (%chat-watch-active-p app tok)
                 (cond
                   ((eq (getf event :kind) :error)
                    (setf (chat-watch-path app) nil)
                    (%chat-surface-error app (getf event :message) "Could not find transcript"))
                   ((and (eq (getf event :kind) :transcript-path)
                         (stringp (getf event :path))
                         (plusp (length (getf event :path))))
                    (let ((path (getf event :path)))
                      (setf (chat-watch-path app) path
                            (chat-watch-offset app) 0
                            (chat-status-text app)
                            (format nil "Transcript: ~A" (file-namestring path)))
                      (side2-register-transcript-listener
                       app (lambda (ep ev) (on-chat-transcript-update app ep ev)))
                      (side2-transcript-watch
                       daemon path :offset 0 :max-bytes *chat-tail-chunk-bytes*
                       :continuation
                       (lambda (ev)
                         (when (%chat-watch-active-p app tok)
                           (case (getf ev :kind)
                             (:error
                              (%chat-surface-error app (getf ev :message)
                                                   "Could not watch transcript"))
                             (:transcript-update
                              (let ((fsize (or (getf ev :file-size) 0))
                                    (next-off (or (getf ev :next-offset) 0)))
                                (cond
                                  ((> (- fsize next-off) *chat-skip-threshold-bytes*)
                                   ;; Huge transcript: jump straight to the last 256 KiB.
                                   (let ((skip-off (max 0 (- fsize *chat-tail-chunk-bytes*))))
                                     (clear-chat-messages app)
                                     (setf (chat-watch-offset app) skip-off)
                                     (side2-transcript-tail
                                      daemon path :offset skip-off
                                                  :max-bytes *chat-tail-chunk-bytes*
                                      :continuation
                                      (lambda (cev)
                                        (when (%chat-watch-active-p app tok)
                                          (case (getf cev :kind)
                                            (:error
                                             (%chat-surface-error app (getf cev :message)
                                                                  "Could not tail transcript"))
                                            (:transcript-chunk
                                             (ingest-chat-transcript-chunk
                                              app cev :drop-first-line (plusp skip-off)
                                                      :allow-truncate nil)
                                             (%chat-rewatch-at-eof
                                              app daemon path tok
                                              (or (getf cev :next-offset)
                                                  (chat-watch-offset app))))))))))
                                  ((and (> fsize next-off) (plusp next-off))
                                   ;; Medium-large transcript: ingest first chunk then chain tails.
                                   (ingest-chat-transcript-chunk app ev :allow-truncate nil)
                                   (%chat-catchup-tail
                                    app daemon path tok next-off *chat-max-catchup-chunks*))
                                  (t
                                   (ingest-chat-transcript-chunk app ev)))))))))
                      (refresh-chat-ui app)))
                   (t
                    (setf (chat-watch-path app) nil
                          (chat-status-text app)
                          "No agent transcript for this shell — switch to PTY or type below to send input")
                    (refresh-chat-ui app))))))))))
      (t
       (refresh-chat-prompt-bar app)))))

;;; ===========================================================================
;;; 2. Colored Status Dots in Side2 Left Tree (and Roll-up to Tab & Space)
;;; ===========================================================================

(defparameter *dot-color-blocked*     #xef4444ff)
(defparameter *dot-color-working*     #x3b82f6ff)
(defparameter *dot-color-done-unread* #x22c55eff)
(defparameter *dot-color-idle*        #x8c95a3ff)

(defparameter *status-spinner-frames*
  #("⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏")
  "Braille spinner glyphs cycled for :WORKING agents via the active font stack.")
(defparameter *status-glyph-blocked* "◆"
  "Unicode status glyph rendered for :BLOCKED / prompt-waiting agents.")
(defparameter *status-glyph-done-unread* "λ"
  "Unicode status glyph rendered for :DONE-UNREAD agents (finished working, unread).")
(defparameter *status-glyph-idle* "○"
  "Unicode status glyph rendered for :IDLE agents and shells.")
(defparameter *status-spinner-interval-ms* 120
  "Milliseconds between Braille spinner frame advances while any agent is :WORKING.")
(defparameter *status-spinner-animate-p* :auto
  "Controls Braille spinner animation: :AUTO animates on real display backends (off on mock HAL), T forces ON, NIL forces OFF.")

(declaim (type fixnum *status-spinner-frame* *status-spinner-next-tick*
               *status-glyph-advance-px* *status-glyph-advance-font-size*))
(defvar *status-spinner-frame* 0
  "Current index into *STATUS-SPINNER-FRAMES*.")
(defvar *status-spinner-next-tick* 0
  "Next internal-real-time tick at which the Braille spinner advances.")
(defvar *any-agent-working-p* nil
  "Cached boolean updated on SIDE2-MODEL-GENERATION changes: true if any live agent is :WORKING.")
(defvar *status-hal-mock-p* :unknown
  "Cached probe for mock HAL (libhal_mock.so) so :AUTO animation never disturbs mock idle gates.")
(defvar *status-glyph-advance-px* 14
  "Cached horizontal pixel advance for the status glyph column in side2-nav-tree.")
(defvar *status-glyph-advance-font-size* -1
  "UI font size at which *STATUS-GLYPH-ADVANCE-PX* was measured.")

(defvar *terminal-last-agent-state* (make-hash-table :test #'eq)
  "Maps live SIDE2-TERMINAL -> last observed agent state keyword.")
(defvar *terminal-done-unread* (make-hash-table :test #'eq)
  "Maps live SIDE2-TERMINAL -> T when it transitioned :WORKING -> :IDLE while not visible.")
(defvar *terminal-unread-cleared* (make-hash-table :test #'eq)
  "Maps live SIDE2-TERMINAL -> T when the user viewed it while side2d's unread flag was set.")
(declaim (type fixnum *status-dot-generation*))
(defvar *status-dot-generation* -1
  "Last SIDE2-MODEL-GENERATION scanned by SIDE2-UPDATE-AGENT-UNREAD-STATE.")

(defun %terminal-currently-viewed-p (terminal)
  "True when TERMINAL is currently shown in a visible Terminal/Chat tab of a live Mission Control app."
  (dolist (view *mounted-controls*)
    (let ((app (embedded-control view)))
      (when (and app (not (closed-p app)) (terminal-shown-p app))
        (let ((tv (widget app :terminal-view)))
          (when (and tv (eq terminal (term-terminal tv)))
            (return-from %terminal-currently-viewed-p t))))))
  (let* ((session (and (boundp 'generix.session:*active-session*)
                       (symbol-value 'generix.session:*active-session*)))
         (win (and session (fboundp 'generix.session:session-side2-win)
                   (ignore-errors (funcall 'generix.session:session-side2-win session))))
         (app (and win (native-window-live-p win) (native-window-app win))))
    (when (and (typep app 'mission-control-app) (not (closed-p app)) (terminal-shown-p app))
      (let ((tv (widget app :terminal-view)))
        (and tv (eq terminal (term-terminal tv)))))))

(defun side2-mark-terminal-viewed (terminal)
  "Clear done-unread state for TERMINAL now that the user is viewing it.
Returns true if a done-unread indicator was cleared."
  (when terminal
    (let ((cleared (remhash terminal *terminal-done-unread*)))
      (when (side2-terminal-unread-p terminal)
        (unless (gethash terminal *terminal-unread-cleared*)
          (setf (gethash terminal *terminal-unread-cleared*) t
                cleared t)))
      (and cleared t))))

(defun %prune-status-dot-tables ()
  "Drop dead terminals from status-dot tables when they grow large."
  (when (> (hash-table-count *terminal-last-agent-state*) 64)
    (let ((live (make-hash-table :test #'eq)))
      (dolist (daemon (side2-daemons))
        (dolist (term (side2-daemon-terminals daemon))
          (setf (gethash term live) t)))
      (dolist (tbl (list *terminal-last-agent-state* *terminal-done-unread*
                         *terminal-unread-cleared*))
        (let ((dead nil))
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (unless (gethash k live) (push k dead)))
                   tbl)
          (dolist (k dead) (remhash k tbl)))))))

(defvar *side2-notify-on-idle-p* t
  "When T, emit a desktop notification when a non-visible Side2 agent transitions :WORKING -> :IDLE.")

(defun %enqueue-agent-finished (terminal)
  "Enqueue (:AGENT-FINISHED . TERMINAL) onto *ATTENTION-QUEUE* without duplicating pending entries."
  (when (and *side2-notify-on-idle-p* terminal)
    (unless (find-if (lambda (ev)
                       (and (consp ev)
                            (eq (car ev) :agent-finished)
                            (eq (cdr ev) terminal)))
                     *attention-queue*)
      (push (cons :agent-finished terminal) *attention-queue*))))

(defun %focus-terminal-in-mission-control (terminal)
  "Open/focus Mission Control and switch to TERMINAL."
  (open-mission-control)
  (dolist (app (%live-mission-control-apps))
    (unless (closed-p app)
      (setf (term-choice app) terminal)
      (let ((tabs (widget app :tabs)))
        (when (and tabs (not (eql (ui-selected-index tabs) *terminal-tab*)))
          (setf (ui-selected-index tabs) *terminal-tab*
                (last-tab app) *terminal-tab*)))
      (when (compact-chrome-p app)
        (setf (active-view app)
              (if (eq (term-view-mode app) :chat) :chat :terminal)))
      (show-terminal app terminal)
      (refresh app))))

(defun side2-notify-agent-finished (terminal)
  "Emit a desktop notification when TERMINAL's agent finished working while not viewed."
  (when (and *side2-notify-on-idle-p*
             (typep terminal 'side2-terminal)
             (not (%terminal-currently-viewed-p terminal)))
    (let ((daemon (side2-object-daemon terminal)))
      (when (and daemon (side2-daemon-live-p daemon))
        (let* ((disp (or (side2-terminal-display-name terminal)
                         (terminal-name terminal)
                         "Agent"))
               (summary (display-text (format nil "~A finished" disp) 48))
               (pane (side2-terminal-pane terminal))
               (tab (and pane (side2-pane-tab pane)))
               (space (and tab (side2-tab-space tab)))
               (space-name (and space (side2-space-name space)))
               (agent (side2-terminal-agent terminal))
               (raw-detail (and agent (side2-agent-detail agent)))
               (detail (if (and (stringp raw-detail) (plusp (length (%trim-ws raw-detail))))
                           (%trim-ws raw-detail)
                           "Ready for review"))
               (body (display-text
                      (if (and (stringp space-name) (plusp (length space-name)))
                          (format nil "~A · ~A" space-name detail)
                          detail)
                      90)))
          (push-notification
           :app-name "side2"
           :summary summary
           :body body
           :urgency :normal
           :timeout-ms 7000
           :action-fn (lambda () (%focus-terminal-in-mission-control terminal))))))))

(defun side2-update-agent-unread-state ()
  "Scan live agents whenever the Side2 model generation advances, tracking
:WORKING -> :IDLE transitions on non-visible terminals as :DONE-UNREAD, queueing
:AGENT-FINISHED notifications when *SIDE2-NOTIFY-ON-IDLE-P* is true, and caching
whether any live agent is currently :WORKING.
Allocates 0 B when the model generation is unchanged."
  (let ((gen (side2-model-generation)))
    (unless (= gen *status-dot-generation*)
      (setf *status-dot-generation* gen)
      (let ((any-working nil))
        (dolist (daemon (side2-daemons))
          (cond
            ((side2-daemon-live-p daemon)
             (dolist (terminal (side2-daemon-terminals daemon))
               (unless (side2-terminal-unread-p terminal)
                 (remhash terminal *terminal-unread-cleared*))
               (let* ((viewed (%terminal-currently-viewed-p terminal))
                      (agent (side2-terminal-agent terminal)))
                 (when agent
                   (let ((prev (gethash terminal *terminal-last-agent-state*))
                         (cur (side2-agent-state agent)))
                     (when (eq cur :working)
                       (setf any-working t))
                     (cond
                       ((and (eq prev :working) (eq cur :idle) (not viewed))
                        (setf (gethash terminal *terminal-done-unread*) t)
                        (%enqueue-agent-finished terminal))
                       ((eq cur :working)
                        (remhash terminal *terminal-done-unread*)))
                     (setf (gethash terminal *terminal-last-agent-state*) cur)))
                 (when viewed
                   (side2-mark-terminal-viewed terminal)))))
            (t
             ;; Drop cached last-state for offline daemons so reconnect snapshots
             ;; never fire a spurious :working -> :idle finished notification.
             (let ((drop nil))
               (maphash (lambda (term st)
                          (declare (ignore st))
                          (when (eq daemon (side2-object-daemon term))
                            (push term drop)))
                        *terminal-last-agent-state*)
               (dolist (term drop) (remhash term *terminal-last-agent-state*))))))
        (setf *any-agent-working-p* any-working))
      (%prune-status-dot-tables)
      t)))

(declaim (inline %status-dot-rank %merge-status-dot %dot-color))
(defun %status-dot-rank (dot)
  (case dot
    (:blocked 4)
    (:working 3)
    (:done-unread 2)
    (:idle 1)
    (otherwise 0)))

(defun %merge-status-dot (a b)
  (if (>= (%status-dot-rank a) (%status-dot-rank b)) a b))

(defun %dot-color (dot &optional theme selected)
  "Resolve status dot RGBA color for DOT with guaranteed contrast against THEME's well or active selection."
  (if theme
      (let ((surface (if selected :active :well)))
        (case dot
          (:blocked     (theme-semantic-fg theme :err    :surface surface))
          (:working     (theme-semantic-fg theme :accent :surface surface))
          (:done-unread (theme-semantic-fg theme :ok     :surface surface))
          (:idle        (theme-semantic-fg theme :muted  :surface surface))
          (otherwise 0)))
      (case dot
        (:blocked *dot-color-blocked*)
        (:working *dot-color-working*)
        (:done-unread *dot-color-done-unread*)
        (:idle *dot-color-idle*)
        (otherwise 0))))

(defun %terminal-has-open-prompt-p (terminal)
  "0 B check for an open prompt targeting TERMINAL's session id on its daemon."
  (let ((daemon (side2-object-daemon terminal))
        (sid (side2-object-id terminal)))
    (when daemon
      (dolist (p (side2-daemon-prompts daemon))
        (when (and (side2-prompt-open-p p) (= (side2-prompt-session-id p) sid))
          (return-from %terminal-has-open-prompt-p t))))))

(defun side2-node-status-dot (object)
  "Return the status dot keyword for OBJECT (:BLOCKED, :WORKING, :DONE-UNREAD, :IDLE, or NIL).
Rolls up across panes -> tabs -> spaces by priority:
  :BLOCKED (red) > :WORKING (blue) > :DONE-UNREAD (green) > :IDLE (grey) > NIL.
Allocates 0 B on steady frames."
  (side2-update-agent-unread-state)
  (typecase object
    (side2-terminal
     (let* ((agent (side2-terminal-agent object))
            (astate (and agent (side2-agent-state agent))))
       (cond
         ((or (%terminal-has-open-prompt-p object) (eq astate :blocked)) :blocked)
         ((eq astate :working) :working)
         ((or (gethash object *terminal-done-unread*)
              (and (side2-terminal-unread-p object)
                   (not (gethash object *terminal-unread-cleared*))
                   (or (null agent) (member astate '(:idle :unknown :exited)))))
          :done-unread)
         ((or (side2-terminal-alive-p object) (eq astate :idle) (eq astate :exited)) :idle)
         (t nil))))
    (side2-agent
     (let ((term (side2-agent-terminal object)))
       (if term
           (side2-node-status-dot term)
           (case (side2-agent-state object)
             (:blocked :blocked)
             (:working :working)
             ((:idle :exited) :idle)
             (otherwise nil)))))
    (side2-pane
     (let ((term (side2-pane-terminal object)))
       (when term (side2-node-status-dot term))))
    (side2-tab
     (let ((best nil))
       (dolist (pane (side2-tab-panes object) best)
         (let ((d (side2-node-status-dot pane)))
           (setf best (%merge-status-dot best d))
           (when (eq best :blocked) (return :blocked))))))
    (side2-space
     (let ((best nil))
       (dolist (tab (side2-space-tabs object) best)
         (let ((d (side2-node-status-dot tab)))
           (setf best (%merge-status-dot best d))
           (when (eq best :blocked) (return :blocked))))))
    (t nil)))

(defun %status-spinner-enabled-p ()
  (cond ((eq *status-spinner-animate-p* t) t)
        ((null *status-spinner-animate-p*) nil)
        (t
         (when (eq *status-hal-mock-p* :unknown)
           (setf *status-hal-mock-p*
                 (not (null (sb-sys:find-foreign-symbol-address "hal_mock_inject_key")))))
         (not *status-hal-mock-p*))))

(defun side2-status-glyph (status &optional (frame *status-spinner-frame*))
  "Return the Unicode status glyph string for STATUS (:BLOCKED, :WORKING, :DONE-UNREAD, :IDLE, or NIL).
Allocates 0 B."
  (case status
    (:blocked *status-glyph-blocked*)
    (:working
     (let ((n (length *status-spinner-frames*)))
       (if (plusp n)
           (svref *status-spinner-frames* (mod frame n))
           "⠋")))
    (:done-unread *status-glyph-done-unread*)
    (:idle *status-glyph-idle*)
    (otherwise nil)))

(defun side2-tick-status-spinner (app &optional now)
  "Advance the Braille spinner for :WORKING agents when *STATUS-SPINNER-INTERVAL-MS* elapses
and invalidate APP's nav tree (and Moshi chat header if visible) so it repaints smoothly.
Allocates 0 B on steady ticks."
  (side2-update-agent-unread-state)
  (when (and *any-agent-working-p* (%status-spinner-enabled-p))
    (let* ((tree (widget app :tree))
           (hdr (widget app :chat-header))
           (tnow (or now (get-internal-real-time))))
      (when (and (or (and tree (ui-visible-p tree))
                     (and hdr (ui-visible-p hdr)))
                 (>= (the fixnum tnow) *status-spinner-next-tick*))
        (let ((n (length *status-spinner-frames*))
              (step (max 1 (truncate (* *status-spinner-interval-ms*
                                        internal-time-units-per-second)
                                     1000))))
          (when (plusp n)
            (setf *status-spinner-frame* (mod (1+ *status-spinner-frame*) n)))
          (setf *status-spinner-next-tick* (+ (the fixnum tnow) step))
          (when (and tree (ui-visible-p tree))
            (ui-invalidate tree))
          (when (and hdr (ui-visible-p hdr) (eq (term-view-mode app) :chat))
            (ui-invalidate hdr))
          t)))))

;;; Larger, easily readable Side2 left-hand sidebar tree font & row height (0 B idle)

(defvar *side2-tree-font-size* nil
  "Explicit pixel size (11..24) for side2-nav-tree rows, or NIL for auto (max 14 (+ *ui-font-size* 1)).")
(declaim (type fixnum *side2-tree-font-cache-px* *side2-tree-font-cell-h* *side2-tree-glyph-cell-h*))
(defvar *side2-tree-font-cache-px* -1
  "Pixel size at which cached tree font specs and metrics were computed.")
(defvar *side2-tree-font-normal* (cons :ui 14)
  "0-B reused font spec for normal side2-nav-tree rows (tabs, panes, agents).")
(defvar *side2-tree-font-bold* (cons :ui-bold 14)
  "0-B reused font spec for structural side2-nav-tree header rows (hosts, daemons, spaces).")
(defvar *side2-tree-glyph-font* (cons :mono 13)
  "0-B reused font spec for scaled Unicode status glyphs in side2-nav-tree.")
(defvar *side2-tree-font-cell-h* 17
  "Cached pixel line height of *SIDE2-TREE-FONT-NORMAL*.")
(defvar *side2-tree-glyph-cell-h* 16
  "Cached pixel line height of *SIDE2-TREE-GLYPH-FONT*.")

(defun side2-tree-font-size ()
  "Effective pixel font size for side2-nav-tree rows (0 B)."
  (if (integerp *side2-tree-font-size*)
      (max 11 (min 24 (the fixnum *side2-tree-font-size*)))
      (let ((base (if (boundp 'generix.canvas:*ui-font-size*)
                      (the fixnum generix.canvas:*ui-font-size*)
                      13)))
        (max 14 (+ base 1)))))

(defun side2-tree-row-height ()
  "Effective pixel row height for side2-nav-tree rows (at least 28 px, 0 B)."
  (max 28 (+ (side2-tree-font-size) 12) (generix.ui::ui-control-height)))

(defun %ensure-side2-tree-font-cache ()
  "Refresh cached font specs and metrics only when the effective tree font size changes (0 B steady)."
  (let ((px (side2-tree-font-size)))
    (unless (= px *side2-tree-font-cache-px*)
      (setf (cdr *side2-tree-font-normal*) px
            (cdr *side2-tree-font-bold*) px
            (cdr *side2-tree-glyph-font*) (max 12 (- px 1))
            *side2-tree-font-cache-px* px)
      (multiple-value-bind (_cw ch _asc)
          (generix.canvas:font-metrics :font *side2-tree-font-normal*)
        (declare (ignore _cw _asc))
        (setf *side2-tree-font-cell-h* (max px ch)))
      (multiple-value-bind (_gw gh _gasc)
          (generix.canvas:font-metrics :font *side2-tree-glyph-font*)
        (declare (ignore _gw _gasc))
        (setf *side2-tree-glyph-cell-h* (max 12 gh)))
      (let ((w (max (measure-text *status-glyph-blocked* :font *side2-tree-glyph-font*)
                    (measure-text *status-glyph-done-unread* :font *side2-tree-glyph-font*)
                    (measure-text *status-glyph-idle* :font *side2-tree-glyph-font*)
                    (measure-text (side2-status-glyph :working 0) :font *side2-tree-glyph-font*))))
        (setf *status-glyph-advance-px* (max 15 (+ w 6))
              *status-glyph-advance-font-size* px)))))

(defun set-side2-tree-font-size (size)
  "Set *SIDE2-TREE-FONT-SIZE* to an integer pixel size (11..24) or NIL/:AUTO, and relayout live trees."
  (let ((norm (cond ((or (null size) (eq size :auto)) nil)
                    ((numberp size) (max 11 (min 24 (round size))))
                    (t nil))))
    (setf *side2-tree-font-size* norm
          *side2-tree-font-cache-px* -1)
    (%ensure-side2-tree-font-cache)
    (dolist (app (%live-mission-control-apps))
      (unless (closed-p app)
        (let ((tree (widget app :tree)))
          (when tree
            (setf (generix.ui::table-cached-pref-w tree) nil
                  (generix.ui::table-vis-dirty-p tree) t
                  (generix.ui::table-vis-rh tree) (side2-tree-row-height))
            (ui-invalidate tree :layout t)
            (let* ((body (widget app :body))
                   (root (or (and body (ui-root-of body)) (ui-app-root app))))
              (when root (ui-repair-root root)))))))
    (side2-tree-font-size)))

(defun %status-glyph-column-advance ()
  "Cached horizontal pixel advance for the Unicode status glyph column (0 B steady-state)."
  (%ensure-side2-tree-font-cache)
  *status-glyph-advance-px*)

(defun %paint-status-glyph (canvas x y glyph color selected-p theme)
  "Render Unicode status GLYPH via the scaled tree glyph font stack (0 B allocation)."
  (%ensure-side2-tree-font-cache)
  (when selected-p
    ;; Subtle 1px drop shadow keeps colored glyphs crisp on highlighted selection bevels.
    (canvas-draw-text canvas glyph (1+ x) (1+ y) (theme-well-base theme)
                      :font *side2-tree-glyph-font*))
  (canvas-draw-text canvas glyph x y color :font *side2-tree-glyph-font*))

(defun %sync-side2-tree-viewport (table vx vy vw vh)
  "Sync virtualized SIDE2-NAV-TREE viewport using SIDE2-TREE-ROW-HEIGHT (0 B steady-state)."
  (declare (ignore vx vw))
  (when (generix.ui::table-virtualized-p table)
    (let* ((count (generix.ui::table-row-count table))
           (rh (side2-tree-row-height))
           (hh (if (generix.ui::table-headers table) rh 0))
           (tx (ui-x table))
           (ty (ui-y table))
           (tw (ui-w table))
           (overscan 2)
           (content-top (+ ty hh))
           (vis-y0 (- vy content-top))
           (vis-y1 (+ vis-y0 vh))
           (raw-first (- (floor vis-y0 rh) overscan))
           (raw-last (+ (ceiling vis-y1 rh) overscan))
           (start (max 0 (min count raw-first)))
           (end (max start (min count raw-last))))
      (generix.ui::%sync-table-window table start end tx ty tw rh))))

(defmethod ui-measure :around ((n side2-nav-tree) w h)
  (declare (ignore w h))
  (let ((rh (side2-tree-row-height)))
    (setf (generix.ui::table-vis-rh n) rh)
    (multiple-value-bind (mw mh) (call-next-method)
      (let ((total-h (* rh (+ (if (generix.ui::table-headers n) 1 0)
                              (generix.ui::table-row-count n)))))
        (values mw (max mh total-h (ui-min-h n)))))))

(defmethod ui-measure ((n side2-nav-tree) w h)
  (declare (ignore w h))
  (%ensure-side2-tree-font-cache)
  (let* ((rh (side2-tree-row-height))
         (total-h (* rh (+ (if (generix.ui::table-headers n) 1 0)
                           (generix.ui::table-row-count n)))))
    (setf (generix.ui::table-vis-rh n) rh)
    (if (generix.ui::table-fit-viewport-p n)
        (values (ui-min-w n) total-h)
        (if (generix.ui::table-virtualized-p n)
            (let ((gen (theme-generation)))
              (unless (and (generix.ui::table-cached-pref-w n)
                           (eql gen (generix.ui::table-pref-w-gen n)))
                (setf (generix.ui::table-cached-pref-w n)
                      (max 100 (+ (generix.ui::%table-sample-pref-w n) 28))
                      (generix.ui::table-pref-w-gen n) gen))
              (values (generix.ui::table-cached-pref-w n) total-h))
            (let ((best 100)
                  (glyph-adv (%status-glyph-column-advance)))
              (dolist (row (ui-children n))
                (let* ((obj (ui-object row))
                       (font (if (typep obj '(or side2-daemon side2-endpoint side2-space))
                                 *side2-tree-font-bold*
                                 *side2-tree-font-normal*))
                       (cell (first (generix.ui::row-cells row)))
                       (txt (if (stringp cell) cell (princ-to-string cell))))
                  (setf best (max best (+ (* 14 (generix.ui::row-depth row))
                                          24 glyph-adv
                                          (measure-text txt :font font))))))
              (values best total-h))))))

(defmethod ui-layout ((n side2-nav-tree) x y w h)
  (declare (ignore h))
  (let ((rh (side2-tree-row-height)))
    (setf (generix.ui::table-vis-rh n) rh)
    (if (generix.ui::table-virtualized-p n)
        (multiple-value-bind (vx vy vw vh) (generix.ui::enclosing-viewport-rect n)
          (%sync-side2-tree-viewport n vx vy vw vh))
        (loop for row in (ui-children n)
              for ry from (+ y (if (generix.ui::table-headers n) rh 0)) by rh
              do (ui-layout row x ry w rh)))))

(defmethod ui-sync-viewport ((n side2-nav-tree) vx vy vw vh)
  (when (generix.ui::table-virtualized-p n)
    (let* ((x0 (max vx (ui-x n)))
           (y0 (max vy (ui-y n)))
           (x1 (min (+ vx vw) (+ (ui-x n) (ui-w n))))
           (y1 (min (+ vy vh) (+ (ui-y n) (ui-h n)))))
      (%sync-side2-tree-viewport n x0 y0 (max 0 (- x1 x0)) (max 0 (- y1 y0))))))

(defmethod ui-hit-test ((n side2-nav-tree) x y)
  (if (generix.ui::table-virtualized-p n)
      (let* ((rh (side2-tree-row-height))
             (hh (if (generix.ui::table-headers n) rh 0))
             (rel-y (- y (ui-y n))))
        (if (< rel-y hh)
            n
            (let* ((idx (floor (- rel-y hh) rh))
                   (start (generix.ui::table-vis-start n))
                   (end (generix.ui::table-vis-end n))
                   (pool (generix.ui::table-row-pool n)))
              (or (when (and pool (<= start idx) (< idx end))
                    (let ((row (aref pool (- idx start))))
                      (when (and (ui-visible-p row) (ui-enabled-p row)
                                 (generix.ui::contains-point-p row x y))
                        (ui-hit-test row x y))))
                  n))))
      (call-next-method)))

(defmethod ui-render ((n side2-nav-tree) c theme root)
  (let ((rh (side2-tree-row-height)))
    (canvas-fill-rect c (ui-draw-x n root) (ui-draw-y n root) (ui-w n) (ui-h n) (theme-well-base theme))
    (dolist (child (generix.ui::ui-active-children n))
      (when (ui-visible-p child)
        (ui-render child c theme root)))
    (when (and (generix.ui::table-headers n) (not (litho-theme-p theme)))
      (generix.ui::paint-cells c (ui-draw-x n root) (ui-draw-y n root) (ui-w n) rh
                               (generix.ui::table-headers n) theme t
                               :weights (generix.ui::table-column-weights n) :header-p t
                               :sort-keys (generix.ui::table-sort-keys n)
                               :sort-key (generix.ui::table-sort-key n)
                               :sort-asc (generix.ui::table-sort-ascending n)))))

(defmethod ui-render :around ((row generix.ui::data-row) c theme root)
  (let ((table (generix.ui::row-owner row)))
    (if (typep table 'side2-nav-tree)
        (progn
          (%ensure-side2-tree-font-cache)
          (let* ((obj (ui-object row))
                 (dot (side2-node-status-dot obj))
                 (header-p (typep obj '(or side2-daemon side2-endpoint side2-space)))
                 (font (if header-p *side2-tree-font-bold* *side2-tree-font-normal*))
                 (indent (* 14 (generix.ui::row-depth row)))
                 (rx (ui-draw-x row root))
                 (rw (ui-w row))
                 (x (+ rx indent))
                 (y (ui-draw-y row root))
                 (rh (ui-h row))
                 (selected (eql (ui-value table) obj))
                 (hovered (eq row (ui-hovered-node root)))
                 (cells (generix.ui::row-cells row))
                 (branch (generix.ui::row-branch row))
                 (litho (litho-theme-p theme))
                 (ar (theme-active-ramp theme))
                 (bg (if litho
                         (cond (selected (if (theme-chrome-light-p theme)
                                             (theme-hairline theme)
                                             (theme-surface-2 theme)))
                               (hovered (theme-cur-line-bg theme))
                               ((evenp (generix.ui::row-index row)) (theme-well-base theme))
                               (t (theme-surface-0 theme)))
                         (cond (selected (bevel-ramp-base ar))
                               (hovered (theme-cur-line-bg theme))
                               ((evenp (generix.ui::row-index row)) (theme-well-base theme))
                               (t (theme-gutter-bg theme)))))
                 (fg (if litho
                         (if selected
                             (if (theme-chrome-light-p theme)
                                 (theme-surface-2 theme)
                                 (theme-well-fg theme))
                             (theme-well-fg theme))
                         (if selected (bevel-ramp-fg ar) (theme-well-fg theme))))
                 (branch-fg (if selected fg (theme-syn-kw theme)))
                 (dot-selected-p (if (and litho (not (theme-chrome-light-p theme))) nil selected))
                 (glyph (when dot (side2-status-glyph dot)))
                 (lead-x (+ x (if branch 18 8)))
                 (text-y (+ y (max 1 (floor (- rh *side2-tree-font-cell-h*) 2))))
                 (glyph-y (+ y (max 1 (floor (- rh *side2-tree-glyph-cell-h*) 2))))
                 (text-x (if glyph (+ lead-x (%status-glyph-column-advance)) lead-x))
                 (clip-w (max 0 (- (+ rx rw) text-x 4))))
            (canvas-fill-rect c rx y rw rh bg)
            (if litho
                (cond (selected
                       (canvas-fill-rect c rx y (min 3 rw) rh (theme-signal-accent theme)))
                      ((and header-p (> rh 1))
                       (canvas-fill-rect c rx (+ y rh -1) rw 1 (theme-rule-muted theme))))
                (when selected
                  (paint-bevel c rx y rw rh
                               (bevel-ramp-base ar) (bevel-ramp-hi ar)
                               (bevel-ramp-lo ar) :bevel 1)))
            (when branch
              (canvas-draw-triangle c (+ x 8) (+ y (floor rh 2)) 4
                                    (if (generix.ui::tree-expanded-p table obj)
                                        :down :right)
                                    branch-fg))
            (when glyph
              (%paint-status-glyph c lead-x glyph-y glyph (%dot-color dot theme dot-selected-p)
                                   (and selected (not litho)) theme))
            (with-widget-clip (c text-x y clip-w rh)
              (let ((cell (first cells)))
                (canvas-draw-text c (if (stringp cell) cell (princ-to-string cell))
                                  text-x text-y fg
                                  :font font)))))
        (call-next-method))))

;;; ===========================================================================
;;; 3. Auto-Claim & Resize When Browsing to a Terminal
;;; ===========================================================================

(defun side2-auto-claim-p (target)
  "True when TARGET automatically claims & resizes terminals as you browse to them."
  (let ((app (%resolve-mc-app target)))
    (and app (not (null (auto-claim-p app))))))

(defun maybe-auto-claim-terminal (app)
  "Automatically claim & resize the shown terminal when AUTO-CLAIM-P is true,
the terminal is attached, alive, ready (state=2), laid out, and not yet claimed."
  (when (and (auto-claim-p app)
             (terminal-shown-p app)
             (eq (term-view-mode app) :pty))
    (let* ((node (widget app :terminal-view))
           (terminal (and node (term-terminal node))))
      (when (and terminal
                 (not (eq terminal (term-claim app)))
                 (side2-terminal-alive-p terminal)
                 (side2-terminal-attached-p terminal)
                 (plusp (ui-w node))
                 (zerop (length (term-note app))))
        (multiple-value-bind (cols rows state) (side2-terminal-geometry terminal)
          (declare (ignore cols rows))
          (when (= state 2)
            (when (claim-terminal-size app)
              (refresh-terminal-status app)
              t)))))))

(defun set-side2-auto-claim (target on)
  "Enable or disable automatic terminal size claiming on TARGET."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((flag (not (null on))))
        (setf (auto-claim-p app) flag)
        (if flag
            (progn
              (setf (term-note app) "")
              (maybe-auto-claim-terminal app))
            (when (term-claim app)
              (release-terminal-claim app)))
        (refresh-terminal-status app)
        flag))))

;;; ===========================================================================
;;; 4. Persisted Custom Terminal Names & Inline Rename Bar
;;; ===========================================================================

(defvar *side2-names-path* nil
  "Optional override path for persisted Side2 terminal names; NIL uses ~/.config/generix/side2-names.sexp.")
(defvar *side2-names-persist-p* t
  "When T, custom Side2 terminal names load from and save to *SIDE2-NAMES-PATH*.")
(defvar *side2-names-table* (make-hash-table :test #'equal)
  "Maps (host-key . session-id) and (host-key :ext external-session-id) -> custom name string.")
(defvar *side2-names-loaded-path* :unloaded
  "Path most recently loaded into *SIDE2-NAMES-TABLE*.")

(defun %side2-names-file (&optional path)
  (or path *side2-names-path*
      (merge-pathnames ".config/generix/side2-names.sexp" (user-homedir-pathname))))

(defun %terminal-host-key (terminal)
  (let* ((daemon (and terminal (side2-object-daemon terminal)))
         (ep (and daemon (side2-daemon-endpoint daemon))))
    (cond ((and ep (typep ep 'side2-forwarded-endpoint)
                (plusp (length (endpoint-ssh-host ep))))
           (endpoint-ssh-host ep))
          ((and ep (plusp (length (endpoint-name ep))))
           (endpoint-name ep))
          (daemon (format nil "daemon-~D" (side2-daemon-id daemon)))
          (t "local"))))

(defun %terminal-ext-id (terminal)
  (let* ((agent (and terminal (side2-terminal-agent terminal)))
         (ext (and agent (side2-agent-external-session-id agent))))
    (when (and (stringp ext) (plusp (length ext)))
      ext)))

(defun side2-load-terminal-names (&optional path &key force)
  "Load custom Side2 terminal names from PATH (default *SIDE2-NAMES-PATH*)."
  (let ((target (%side2-names-file path)))
    (when (or force (not (equal target *side2-names-loaded-path*)))
      (clrhash *side2-names-table*)
      (setf *side2-names-loaded-path* target)
      (when (probe-file target)
        (ignore-errors
          (with-open-file (in target :direction :input :external-format :utf-8)
            (let* ((*read-eval* nil)
                   (data (read in nil nil)))
              (when (and (listp data) (eq (getf data :schema) :generix-side2-names))
                (dolist (entry (getf data :entries))
                  (when (and (consp entry) (stringp (cdr entry)) (plusp (length (cdr entry))))
                    (setf (gethash (car entry) *side2-names-table*) (cdr entry))))))))))
    (hash-table-count *side2-names-table*)))

(defun side2-save-terminal-names (&optional path)
  "Persist custom Side2 terminal names atomically as S-expressions."
  (let* ((target (%side2-names-file path))
         (tmp (make-pathname :name (format nil ".~A.tmp" (pathname-name target))
                             :defaults target))
         (entries nil))
    (maphash (lambda (k v)
               (when (and (stringp v) (plusp (length v)))
                 (push (cons k v) entries)))
             *side2-names-table*)
    (ensure-directories-exist target)
    (with-open-file (out tmp :direction :output :if-exists :supersede
                             :if-does-not-exist :create :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* t) (*print-case* :downcase))
          (prin1 (list :schema :generix-side2-names :version 1 :entries (nreverse entries)) out)
          (terpri out))))
    (rename-file tmp target)
    (setf *side2-names-loaded-path* target)
    target))

(defun %ensure-names-loaded ()
  (when *side2-names-persist-p*
    (let ((target (%side2-names-file)))
      (unless (equal target *side2-names-loaded-path*)
        (side2-load-terminal-names target)))))

(defun %clear-local-terminal-name (terminal)
  "Remove TERMINAL's local override entries from *SIDE2-NAMES-TABLE* and persist if needed."
  (when (typep terminal 'side2-terminal)
    (%ensure-names-loaded)
    (let* ((host (%terminal-host-key terminal))
           (sid-key (cons host (side2-object-id terminal)))
           (ext (%terminal-ext-id terminal))
           (ext-key (when ext (list host :ext ext)))
           (removed nil))
      (when (remhash sid-key *side2-names-table*)
        (setf removed t))
      (when (and ext-key (remhash ext-key *side2-names-table*))
        (setf removed t))
      (when (and removed *side2-names-persist-p*)
        (ignore-errors (side2-save-terminal-names)))
      removed)))

(defun %on-protocol-pane-name-changed (terminal old-name new-name)
  "When a WorkspaceStateUpdated clears a previously non-empty protocol pane_name
to \"\" (e.g. from a remote client), drop any stale local override so Mission
Control immediately restores the default display name."
  (when (and (typep terminal 'side2-terminal)
             (stringp old-name) (plusp (length old-name))
             (or (null new-name) (and (stringp new-name) (zerop (length new-name)))))
    (%clear-local-terminal-name terminal)))

(setf *side2-pane-name-hook* '%on-protocol-pane-name-changed)

(defun side2-terminal-custom-name (terminal)
  "Return the custom name assigned to TERMINAL, or NIL if unnamed.
Prefers the protocol-backed pane_name from side2d when non-empty, falling back
to *SIDE2-NAMES-TABLE* for offline or older (< rev 7) daemons."
  (when (typep terminal 'side2-terminal)
    (let* ((pane (side2-terminal-pane terminal))
           (pname (and pane (side2-pane-name pane))))
      (if (and (stringp pname) (plusp (length pname)))
          pname
          (progn
            (%ensure-names-loaded)
            (when (plusp (hash-table-count *side2-names-table*))
              (let* ((host (%terminal-host-key terminal))
                     (by-sid (gethash (cons host (side2-object-id terminal)) *side2-names-table*)))
                (or by-sid
                    (let ((ext (%terminal-ext-id terminal)))
                      (when ext
                        (gethash (list host :ext ext) *side2-names-table*)))))))))))

(defun side2-terminal-display-name (terminal)
  "Return TERMINAL's custom name if set, otherwise its default agent/terminal name."
  (when (typep terminal 'side2-terminal)
    (terminal-name terminal)))

(defun side2-rename-terminal (terminal new-name &key (sync-tab t) continuation)
  "Assign a custom display name to TERMINAL (or clear it when NEW-NAME is blank).
Persists when *SIDE2-NAMES-PERSIST-P* is true. On a live daemon speaking
protocol revision >= 7, sends TerminalRename for both single-pane and multi-pane
tabs (including \"\" to clear). On older (< 7) live daemons, falls back to
updating a sole-pane tab's title via SIDE2-UPDATE-TAB-LAYOUT when SYNC-TAB is true."
  (when (typep terminal 'side2-terminal)
    (%ensure-names-loaded)
    (let* ((trimmed (%trim-ws new-name))
           (host (%terminal-host-key terminal))
           (sid-key (cons host (side2-object-id terminal)))
           (ext (%terminal-ext-id terminal))
           (ext-key (when ext (list host :ext ext)))
           (daemon (side2-object-daemon terminal)))
      (cond
        ((zerop (length trimmed))
         (remhash sid-key *side2-names-table*)
         (when ext-key (remhash ext-key *side2-names-table*)))
        (t
         (setf (gethash sid-key *side2-names-table*) trimmed)
         (when ext-key (setf (gethash ext-key *side2-names-table*) trimmed))))
      (when *side2-names-persist-p*
        (ignore-errors (side2-save-terminal-names)))
      (cond
        ((and daemon (side2-terminal-rename-available-p daemon))
         (side2-rename-terminal-protocol terminal trimmed continuation))
        ((and sync-tab (plusp (length trimmed)))
         (let* ((pane (side2-terminal-pane terminal))
                (tab (and pane (side2-pane-tab pane))))
           (when (and tab
                      (= 1 (length (side2-tab-panes tab)))
                      (side2-tab-editable-p tab)
                      daemon
                      (side2-daemon-live-p daemon)
                      (side2-layout-available-p))
             (side2-update-tab-layout tab (side2-tab-layout tab) :title trimmed
                                      :continuation continuation)))))
      (dolist (app (%live-mission-control-apps))
        (unless (closed-p app) (refresh app)))
      (when (plusp (length trimmed)) trimmed))))

;;; Inline rename bar widget (hidden by default; 0 visual clutter when closed)

(defclass side2-rename-input (ui-text-input)
  ((on-cancel :initarg :on-cancel :initform nil :accessor rename-input-on-cancel)))

(defmethod ui-handle-key ((node side2-rename-input) kc ks mods state)
  (if (and (= state 1) (= ks #xff1b) (rename-input-on-cancel node))
      (progn (funcall (rename-input-on-cancel node)) t)
      (call-next-method)))

(defclass side2-rename-bar (ui-hstack)
  ((target-terminal :initform nil :accessor rename-bar-target)))

(defun %refocus-after-rename (app)
  (when (terminal-shown-p app)
    (if (eq (term-view-mode app) :chat)
        (focus-chat-input app)
        (focus-terminal app))))

(defun cancel-rename-terminal (app &key (focus t))
  "Hide the inline rename bar without saving."
  (let ((bar (widget app :term-rename-bar)))
    (when (and bar (ui-visible-p bar))
      (setf (rename-bar-target bar) nil
            (ui-visible-p bar) nil)
      (let* ((body (widget app :body))
             (root (or (and body (ui-root-of body)) (ui-app-root app))))
        (when root
          (ui-repair-root root)
          (ui-invalidate root :layout t)))
      (when focus (%refocus-after-rename app)))))

(defun save-rename-terminal (app)
  "Save the inline rename input to the target terminal, hide the bar, and refocus."
  (let ((bar (widget app :term-rename-bar))
        (input (widget app :term-rename-input)))
    (when (and bar input)
      (let ((term (or (rename-bar-target bar)
                      (let ((tv (widget app :terminal-view)))
                        (and tv (term-terminal tv))))))
        (setf (rename-bar-target bar) nil
              (ui-visible-p bar) nil)
        (when term
          (side2-rename-terminal term (ui-value input)))
        ;; Always refresh APP even if it is not registered in %live-mission-control-apps.
        (refresh app)
        (let* ((body (widget app :body))
               (root (or (and body (ui-root-of body)) (ui-app-root app))))
          (when root
            (ui-repair-root root)
            (ui-invalidate root :layout t)))
        (%refocus-after-rename app)))))

(defun build-terminal-rename-bar (app)
  "Build the hidden inline terminal rename bar placed right below the terminal header."
  (let* ((input (control app 'side2-rename-input :term-rename-input :weight 1
                         :action (lambda (node) (declare (ignore node))
                                   (save-rename-terminal app))
                         :on-cancel (lambda () (cancel-rename-terminal app :focus t))))
         (save-btn (control app 'ui-button :term-rename-save :label "SAVE" :primary t
                            :action (lambda (node) (declare (ignore node))
                                      (save-rename-terminal app))))
         (cancel-btn (control app 'ui-button :term-rename-cancel :label "CANCEL"
                              :action (lambda (node) (declare (ignore node))
                                        (cancel-rename-terminal app :focus t)))))
    (control app 'side2-rename-bar :term-rename-bar :visible-p nil :padding 2
             :children (list (ui-lbl "NAME:") input save-btn cancel-btn))))

(defun %ensure-rename-bar (app)
  (or (widget app :term-rename-bar)
      (let ((term-box (widget app :terminal)))
        (when term-box
          (let ((bar (build-terminal-rename-bar app))
                (kids (ui-children term-box)))
            (ui-rebuild-children term-box (list* (first kids) bar (rest kids)))
            bar)))))

(defun side2-begin-rename-terminal (target &optional terminal)
  "Open the inline rename bar for TERMINAL (or TARGET's active terminal), pre-populated
with its current custom or display name."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((term (or terminal
                      (let ((tv (widget app :terminal-view)))
                        (and tv (term-terminal tv)))
                      (choose-terminal app))))
        (when (typep term 'side2-terminal)
          (let* ((bar (%ensure-rename-bar app))
                 (input (widget app :term-rename-input))
                 (initial (or (side2-terminal-custom-name term)
                              (terminal-name term))))
            (when (and bar input)
              (setf (rename-bar-target bar) term
                    (ui-value input) initial
                    (ui-visible-p bar) t)
              (ui-text-set-caret input 0 nil)
              (ui-text-set-caret input (length initial) t)
              (let* ((body (widget app :body))
                     (root (or (and body (ui-root-of body)) (ui-app-root app))))
                (when root
                  (ui-repair-root root)
                  (ui-invalidate root :layout t)
                  (ui-focus root input)))
              term)))))))

;;; ===========================================================================
;;; 5. Inline "Add Space" (+ SPACE) Bar in Side2 LAYOUT Panel
;;; ===========================================================================

(defclass side2-add-space-bar (ui-vstack)
  ((target-endpoint :initform nil :accessor add-space-bar-endpoint)))

(defun %resolve-add-space-endpoint (app)
  "Pick the target live Side2 endpoint for + SPACE from APP's selection, or first live daemon."
  (let ((target (layout-target app)))
    (or (typecase target
          (side2-endpoint
           (let ((d (endpoint-daemon target)))
             (when (and d (side2-daemon-live-p d)) target)))
          (side2-daemon
           (when (side2-daemon-live-p target) (side2-daemon-endpoint target)))
          (side2-object
           (let ((d (side2-object-daemon target)))
             (when (and d (side2-daemon-live-p d)) (side2-daemon-endpoint d)))))
        (loop for d in (side2-daemons)
              when (side2-daemon-live-p d)
                return (side2-daemon-endpoint d)))))

(defun %default-add-space-cwd (app)
  "Pre-fill CWD from the selected Space's directory, falling back to $HOME absolute path."
  (let* ((sp (layout-space (layout-target app)))
         (sp-cwd (and sp (side2-space-cwd sp))))
    (if (and (stringp sp-cwd) (plusp (length sp-cwd)) (char= #\/ (char sp-cwd 0)))
        sp-cwd
        (let* ((home (namestring (user-homedir-pathname)))
               (trimmed (string-right-trim '(#\/) home)))
          (if (plusp (length trimmed)) trimmed "/")))))

(defun build-add-space-bar (app)
  "Build the hidden inline Add Space bar inside :LAYOUT-BAR."
  (let* ((name-in (control app 'side2-rename-input :layout-space-name :weight 1
                           :action (lambda (node) (declare (ignore node))
                                     (side2-commit-add-space app))
                           :on-cancel (lambda () (side2-cancel-add-space app))))
         (cwd-in (control app 'side2-rename-input :layout-space-cwd :weight 1
                          :action (lambda (node) (declare (ignore node))
                                    (side2-commit-add-space app))
                          :on-cancel (lambda () (side2-cancel-add-space app))))
         (create-btn (control app 'ui-button :layout-space-create :label "CREATE" :primary t
                              :action (lambda (node) (declare (ignore node))
                                        (side2-commit-add-space app))))
         (cancel-btn (control app 'ui-button :layout-space-cancel :label "CANCEL"
                              :action (lambda (node) (declare (ignore node))
                                        (side2-cancel-add-space app)))))
    (control app 'side2-add-space-bar :layout-space-bar :visible-p nil :padding 3 :gap 3
             :raised-p t
             :children (list (make-instance 'ui-hstack :padding 0 :gap 4
                                            :children (list (ui-lbl "NAME:") name-in))
                             (make-instance 'ui-hstack :padding 0 :gap 4
                                            :children (list (ui-lbl "CWD:") cwd-in))
                             (make-instance 'ui-hstack :padding 0 :gap 4
                                            :children (list create-btn cancel-btn))))))

(defun %ensure-add-space-bar (app)
  (or (widget app :layout-space-bar)
      (let ((lbar (widget app :layout-bar)))
        (when lbar
          (let ((bar (build-add-space-bar app)))
            (ui-attach lbar bar)
            bar)))))

(defun side2-begin-add-space (target)
  "Open the inline Add Space bar inside :LAYOUT-BAR, pre-filled with default CWD and focused on name."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((ep (%resolve-add-space-endpoint app)))
        (cond
          ((null ep)
           (setf (layout-note app) "+ SPACE: No live side2d connected")
           (refresh-layout app)
           nil)
          (t
           (let* ((bar (%ensure-add-space-bar app))
                  (name-in (widget app :layout-space-name))
                  (cwd-in (widget app :layout-space-cwd))
                  (cwd (%default-add-space-cwd app)))
             (when (and bar name-in cwd-in)
               (setf (add-space-bar-endpoint bar) ep
                     (ui-value name-in) ""
                     (ui-value cwd-in) cwd
                     (ui-visible-p bar) t)
               (ui-text-set-caret name-in 0 nil)
               (let* ((body (widget app :body))
                      (root (or (and body (ui-root-of body)) (ui-app-root app))))
                 (when root
                   (ui-repair-root root)
                   (ui-invalidate root :layout t)
                   (ui-focus root name-in)))
               bar))))))))

(defun side2-cancel-add-space (target)
  "Hide the inline Add Space bar without creating a Space."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((bar (widget app :layout-space-bar)))
        (when (and bar (ui-visible-p bar))
          (setf (add-space-bar-endpoint bar) nil
                (ui-visible-p bar) nil)
          (let* ((body (widget app :body))
                 (root (or (and body (ui-root-of body)) (ui-app-root app))))
            (when root
              (ui-repair-root root)
              (ui-invalidate root :layout t)))
          t)))))

(defun side2-commit-add-space (target)
  "Create a new Side2 Space from the inline Add Space bar inputs."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let* ((bar (widget app :layout-space-bar))
             (name-in (widget app :layout-space-name))
             (cwd-in (widget app :layout-space-cwd))
             (ep (or (and bar (add-space-bar-endpoint bar))
                     (%resolve-add-space-endpoint app)))
             (name (if name-in (%trim-ws (ui-value name-in)) ""))
             (cwd (if cwd-in (%trim-ws (ui-value cwd-in)) "")))
        (cond
          ((null ep)
           (setf (layout-note app) "+ SPACE: side2d is not connected")
           (refresh-layout app)
           nil)
          ((zerop (length name))
           (setf (layout-note app) "+ SPACE: Enter a Space name")
           (refresh-layout app)
           nil)
          (t
           (setf (layout-note app) (format nil "Creating Space ~A..." name))
           (refresh-layout app)
           (side2-create-space
            ep name :cwd cwd
            :continuation
            (lambda (result problem)
              (unless (closed-p app)
                (cond
                  (result
                   (when bar
                     (setf (add-space-bar-endpoint bar) nil
                           (ui-visible-p bar) nil))
                   (setf (layout-target app) result
                         (layout-note app)
                         (format nil "Created Space ~A"
                                 (if (typep result 'side2-space)
                                     (side2-space-name result)
                                     name)))
                   (let ((tree (widget app :tree)))
                     (when tree (setf (ui-value tree) result)))
                   (when (typep result 'side2-space)
                     (side2-select-space result))
                   (refresh app)
                   (let* ((body (widget app :body))
                          (root (or (and body (ui-root-of body)) (ui-app-root app))))
                     (when root
                       (ui-repair-root root)
                       (ui-invalidate root :layout t))))
                  (t
                   (setf (layout-note app)
                         (format nil "+ SPACE: ~A" (or problem "Could not create Space")))
                   (refresh-layout app))))))))))))
