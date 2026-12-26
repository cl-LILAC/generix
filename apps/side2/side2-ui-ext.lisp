(in-package #:generix.side2-ui)

(export '(side2-nav-tree
          side2-node-status-dot
          side2-status-glyph
          side2-node-harness-kind
          side2-harness-sigil
          paint-side2-harness-emblem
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
          side2-commit-add-space
          side2-unread-terminals
          side2-unread-section
          side2-unread-entry
          unread-entry-terminal
          side2-finder-candidates
          side2-current-marginalia-context
          side2-marginalia-signature
          side2-focus-terminal-by-id
          side2-agent-question-p
          side2-notify-agent-blocked
          side2-blocked-agents-for-card
          side2-build-blocked-agent-card-widgets
          side2-rename-object
          side2-begin-rename-target
          side2-commit-rename-target
          side2-cancel-rename-target
          side2-tree-row-tooltip
          side2-open-tree-row-menu))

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
    "EPHEMERAL_MESSAGE" "CONVERSATION_HISTORY"
    "TASK_BOUNDARY" "NOTIFY_USER" "COMMAND_STATUS")
  "Noisy Antigravity transcript step types ignored unless they carry status=ERROR or media.")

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

;;; Inline image descriptor helpers (shared by Antigravity, Claude Code, Codex, and Markdown)

(defparameter *chat-image-ext-mimes*
  '(("png"  . "image/png")
    ("bmp"  . "image/bmp")
    ("ppm"  . "image/x-portable-pixmap")
    ("pgm"  . "image/x-portable-graymap")
    ("jpg"  . "image/jpeg")
    ("jpeg" . "image/jpeg")
    ("webp" . "image/webp")
    ("gif"  . "image/gif"))
  "File extensions recognized as inline chat images.")

(defun %strip-uri-query (path)
  (let ((q (position-if (lambda (ch) (or (char= ch #\?) (char= ch #\#))) path)))
    (if q (subseq path 0 q) path)))

(defun %image-ext-mime (path)
  "Return the MIME type for PATH if its extension is an image type, else NIL."
  (when (and (stringp path) (plusp (length path)))
    (let* ((clean (%strip-uri-query path))
           (dot (position #\. clean :from-end t))
           (slash (position #\/ clean :from-end t)))
      (when (and dot (or (null slash) (> dot slash)) (< (1+ dot) (length clean)))
        (cdr (assoc (string-downcase (subseq clean (1+ dot)))
                    *chat-image-ext-mimes* :test #'string=))))))

(defun %parse-data-image-uri (uri)
  "Parse data:image/...;base64,<payload> into (VALUES mime data) or NIL."
  (when (and (stringp uri) (>= (length uri) 19)
             (string-equal "data:" uri :end2 5))
    (let ((semi (search ";base64," uri :test #'char-equal)))
      (when (and semi (> semi 5) (< (+ semi 8) (length uri)))
        (let ((mime (string-downcase (subseq uri 5 semi)))
              (payload (%trim-ws (subseq uri (+ semi 8)))))
          (when (and (>= (length mime) 6)
                     (string-equal "image/" mime :end2 6)
                     (plusp (length payload)))
            (values mime payload)))))))

(defun %make-image-spec-from-uri (uri &key alt mime (allow-unknown-ext nil))
  "Normalize URI (file://..., /abs/path, data:image/...;base64,..., or remote URL) into a chat image spec plist."
  (when (stringp uri)
    (let ((trimmed (%trim-ws uri))
          (alt-s (if (stringp alt) (%trim-ws alt) ""))
          (mime-s (when (and (stringp mime) (plusp (length (%trim-ws mime))))
                    (string-downcase (%trim-ws mime)))))
      (when (plusp (length trimmed))
        (cond
          ;; data:image/...;base64,...
          ((and (>= (length trimmed) 11) (string-equal "data:image/" trimmed :end2 11))
           (multiple-value-bind (dm b64) (%parse-data-image-uri trimmed)
             (when (and dm b64)
               (list :kind :base64 :data b64 :alt alt-s :mime dm))))
          ;; Remote http(s):// -> preserved as :path so chat-inline-image shows a safe unavailable placeholder.
          ((or (and (>= (length trimmed) 7) (string-equal "http://" trimmed :end2 7))
               (and (>= (length trimmed) 8) (string-equal "https://" trimmed :end2 8)))
           (list :kind :path :path trimmed :alt alt-s :mime (or mime-s (%image-ext-mime trimmed) "image/png")))
          ;; file:///...
          ((and (>= (length trimmed) 7) (string-equal "file://" trimmed :end2 7))
           (let* ((raw-path (%percent-decode-uri (subseq trimmed 7)))
                  (clean (%strip-uri-query raw-path))
                  (ext-mime (%image-ext-mime clean)))
             (when (and (plusp (length clean))
                        (or ext-mime allow-unknown-ext
                            (and mime-s (>= (length mime-s) 6)
                                 (string-equal "image/" mime-s :end2 6))))
               (list :kind :path :path clean :alt alt-s :mime (or ext-mime mime-s "image/png")))))
          ;; Ignore other URI schemes (e.g. ftp://, mailto:)
          ((search "://" trimmed)
           nil)
          ;; Local file path
          (t
           (let* ((clean (%strip-uri-query trimmed))
                  (ext-mime (%image-ext-mime clean)))
             (when (and (plusp (length clean))
                        (or ext-mime allow-unknown-ext
                            (and mime-s (>= (length mime-s) 6)
                                 (string-equal "image/" mime-s :end2 6))))
               (list :kind :path :path clean :alt alt-s :mime (or ext-mime mime-s "image/png"))))))))))

(defun %extract-agy-media-images (media)
  "Extract normalized image spec plists from an Antigravity obj.media array/list."
  (when (or (vectorp media) (listp media))
    (let ((imgs nil))
      (flet ((handle-item (m)
               (when (hash-table-p m)
                 (let* ((mime (or (generix.json:json-field m "mime_type")
                                  (generix.json:json-field m "mimeType")
                                  (generix.json:json-field m "media_type")
                                  ""))
                        (alt (or (generix.json:json-field m "alt")
                                 (generix.json:json-field m "name")
                                 (generix.json:json-field m "caption")
                                 ""))
                        (data (generix.json:json-field m "data"))
                        (uri (or (generix.json:json-field m "uri")
                                 (generix.json:json-field m "path")
                                 (generix.json:json-field m "url")))
                        (spec
                          (cond
                            ((and (stringp data) (plusp (length (%trim-ws data))))
                             (multiple-value-bind (dm b64) (%parse-data-image-uri data)
                               (if (and dm b64)
                                   (list :kind :base64 :data b64 :alt (if (stringp alt) alt "") :mime dm)
                                   (list :kind :base64 :data (%trim-ws data)
                                         :alt (if (stringp alt) alt "")
                                         :mime (if (and (stringp mime) (plusp (length (%trim-ws mime))))
                                                   (string-downcase (%trim-ws mime))
                                                   "image/png")))))
                            ((and (stringp uri) (plusp (length (%trim-ws uri))))
                             (%make-image-spec-from-uri
                              uri :alt alt :mime mime
                              :allow-unknown-ext (and (stringp mime)
                                                      (>= (length mime) 6)
                                                      (string-equal "image/" mime :end2 6))))
                            (t nil))))
                   (when spec (push spec imgs))))))
        (if (vectorp media)
            (loop for m across media do (handle-item m))
            (dolist (m media) (handle-item m))))
      (nreverse imgs))))

(defun %extract-claude-image-block (block)
  "Extract a normalized image spec plist from a Claude Code / Codex image content block."
  (when (hash-table-p block)
    (let ((btype (generix.json:json-field block "type")))
      (when (member btype '("image" "input_image" "image_url") :test #'equal)
        (let ((alt (or (generix.json:json-field block "alt")
                       (generix.json:json-field block "name")
                       ""))
              (src (generix.json:json-field block "source"))
              (iu (or (generix.json:json-field block "image_url")
                      (generix.json:json-field block "url")))
              (data (generix.json:json-field block "data"))
              (path (generix.json:json-field block "path")))
          (cond
            ((hash-table-p src)
             (let ((stype (generix.json:json-field src "type"))
                   (sdata (generix.json:json-field src "data"))
                   (smime (or (generix.json:json-field src "media_type")
                              (generix.json:json-field src "mime_type")
                              "image/png"))
                   (surl (or (generix.json:json-field src "url")
                             (generix.json:json-field src "path"))))
               (cond
                 ((and (equal stype "base64") (stringp sdata) (plusp (length (%trim-ws sdata))))
                  (list :kind :base64 :data (%trim-ws sdata)
                        :alt (if (stringp alt) alt "")
                        :mime (if (stringp smime) (string-downcase smime) "image/png")))
                 ((and (stringp surl) (plusp (length (%trim-ws surl))))
                  (%make-image-spec-from-uri surl :alt alt :mime smime :allow-unknown-ext t)))))
            ((or (stringp iu) (hash-table-p iu))
             (let ((url (if (hash-table-p iu) (generix.json:json-field iu "url") iu)))
               (when (stringp url)
                 (%make-image-spec-from-uri url :alt alt :allow-unknown-ext t))))
            ((and (stringp data) (plusp (length (%trim-ws data))))
             (multiple-value-bind (dm b64) (%parse-data-image-uri data)
               (if (and dm b64)
                   (list :kind :base64 :data b64 :alt (if (stringp alt) alt "") :mime dm)
                   (list :kind :base64 :data (%trim-ws data)
                         :alt (if (stringp alt) alt "")
                         :mime (or (generix.json:json-field block "media_type")
                                   (generix.json:json-field block "mime_type")
                                   "image/png")))))
            ((and (stringp path) (plusp (length (%trim-ws path))))
             (%make-image-spec-from-uri path :alt alt :allow-unknown-ext t))
            (t nil)))))))

(defun %extract-result-images (raw)
  "Extract any image specs from a tool_result content vector."
  (when (vectorp raw)
    (let ((imgs nil))
      (loop for b across raw
            for spec = (%extract-claude-image-block b)
            when spec do (push spec imgs))
      (nreverse imgs))))

(defun %extract-codex-reasoning-text (payload)
  "Extract reasoning/thinking text from a Codex response_item payload."
  (when (hash-table-p payload)
    (let ((summary (generix.json:json-field payload "summary"))
          (content (generix.json:json-field payload "content"))
          (text (generix.json:json-field payload "text")))
      (flet ((flatten (val)
               (cond
                 ((stringp val) (%trim-ws val))
                 ((vectorp val)
                  (let ((parts nil))
                    (loop for el across val do
                      (cond ((stringp el)
                             (let ((s (%trim-ws el)))
                               (when (plusp (length s)) (push s parts))))
                            ((hash-table-p el)
                             (let ((s (%trim-ws (or (generix.json:json-field el "text")
                                                    (generix.json:json-field el "summary")
                                                    (generix.json:json-field el "content")))))
                               (when (plusp (length s)) (push s parts))))))
                    (when parts (format nil "~{~A~^~%~%~}" (nreverse parts)))))
                 (t ""))))
        (let ((s (flatten summary)))
          (if (and (stringp s) (plusp (length s)))
              s
              (let ((c (flatten content)))
                (if (and (stringp c) (plusp (length c)))
                    c
                    (flatten text)))))))))

(defun %parse-agy-jsonl-entry (obj base-dir &optional pending-tools)
  "Parse one Antigravity (agy) JSONL object.
Returns (VALUES chat-messages handled-p new-pending-pairs)."
  (let ((type (generix.json:json-field obj "type")))
    (cond
      ((equal type "USER_INPUT")
       (let ((inner (%strip-tag-wrapper (generix.json:json-field obj "content")
                                        "<USER_REQUEST>" "</USER_REQUEST>"))
             (imgs (%extract-agy-media-images (generix.json:json-field obj "media"))))
         (values (when (or (plusp (length inner)) imgs)
                   (list (make-chat-message :role :user :text inner
                                            :file-refs (extract-file-refs inner base-dir)
                                            :images imgs)))
                 t nil)))
      ((or (equal type "THINKING") (equal type "REASONING"))
       (let ((txt (%trim-ws (or (generix.json:json-field obj "summary")
                                (generix.json:json-field obj "content")
                                (generix.json:json-field obj "thinking")))))
         (values (when (plusp (length txt))
                   (list (make-chat-message :role :thinking :text txt)))
                 t nil)))
      ((equal type "PLANNER_RESPONSE")
       (let ((messages nil)
             (added-tools nil)
             (thinking (%trim-ws (generix.json:json-field obj "thinking")))
             (content (%trim-ws (generix.json:json-field obj "content")))
             (imgs (%extract-agy-media-images (generix.json:json-field obj "media")))
             (model (let ((m (or (generix.json:json-field obj "model")
                                 (generix.json:json-field obj "model_name")
                                 (generix.json:json-field obj "modelName"))))
                      (when (and (stringp m) (plusp (length (%trim-ws m))))
                        (%trim-ws m))))
             (calls (generix.json:json-field obj "tool_calls")))
         (when (plusp (length thinking))
           (push (make-chat-message :role :thinking :text thinking :model model)
                 messages))
         (when (or (plusp (length content)) imgs)
           (push (make-chat-message :role :assistant :text content
                                    :model model
                                    :file-refs (extract-file-refs content base-dir)
                                    :images imgs)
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
              (imgs (%extract-agy-media-images (generix.json:json-field obj "media")))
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
                (setf (chat-message-tool-error-p target) t))))
           (when imgs
             (setf (chat-message-images target)
                   (append (chat-message-images target) imgs))))
         (cond
           ((and is-err (plusp (length err)))
            (let ((msg (display-text (if (and (>= (length err) 6)
                                              (string-equal "Error:" err :end2 6))
                                         err
                                         (concatenate 'string "Error: " err))
                                     240)))
              (values (list (make-chat-message :role :system :text msg
                                               :file-refs (extract-file-refs err base-dir)
                                               :images (unless target imgs)))
                      t nil)))
           ((and imgs (null target))
            (values (list (make-chat-message :role :assistant :text "" :images imgs)) t nil))
           (t
            (values nil t nil)))))
      (t (values nil nil nil)))))

(defun %parse-claude-content-ext (role content base-dir model pending-tools)
  "Enriched Claude/Codex block parser preserving model, thinking, images, tool-args, tool-diff, and tool_result pairing."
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
             (has-text nil)
             (pending-imgs nil))
         (flet ((flush-text ()
                  (when (or has-text pending-imgs)
                    (let ((txt (if has-text (%trim-ws (get-output-stream-string text-buf)) ""))
                          (imgs (nreverse pending-imgs)))
                      (when (or (plusp (length txt)) imgs)
                        (push (make-chat-message :role role :text txt
                                                 :model (when (eq role :assistant) model)
                                                 :file-refs (extract-file-refs txt base-dir)
                                                 :images imgs)
                              messages)))
                    (setf text-buf (make-string-output-stream)
                          has-text nil
                          pending-imgs nil))))
           (loop for block across content
                 when (hash-table-p block) do
                   (let ((btype (generix.json:json-field block "type")))
                     (cond
                       ((or (equal btype "thinking") (equal btype "redacted_thinking"))
                        (flush-text)
                        (let ((think-txt (%trim-ws (or (generix.json:json-field block "thinking")
                                                       (generix.json:json-field block "text")))))
                          (when (plusp (length think-txt))
                            (push (make-chat-message :role :thinking :text think-txt
                                                     :model (when (eq role :assistant) model))
                                  messages))))
                       ((member btype '("image" "input_image" "image_url") :test #'equal)
                        (let ((spec (%extract-claude-image-block block)))
                          (when spec (push spec pending-imgs))))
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
                               (raw-content (generix.json:json-field block "content"))
                               (out-text (%cap-tool-output (%extract-result-text raw-content)))
                               (tr-imgs (%extract-result-images raw-content))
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
                              (setf (chat-message-tool-error-p target) t))
                            (when tr-imgs
                              (setf (chat-message-images target)
                                    (append (chat-message-images target) tr-imgs))))))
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
transcripts with model metadata, thinking, inline images, tool args, mini-diffs, tool output pairing, and turn indices."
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
                              (msg (generix.json:json-field parsed "message"))
                              (payload (generix.json:json-field parsed "payload")))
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
                            ((and (equal type "response_item") (hash-table-p payload))
                             (let ((ptype (generix.json:json-field payload "type")))
                               (cond
                                 ((equal ptype "reasoning")
                                  (let ((rtxt (%extract-codex-reasoning-text payload)))
                                    (when (and (stringp rtxt) (plusp (length rtxt)))
                                      (record-msgs (list (make-chat-message :role :thinking :text rtxt)) nil))))
                                 ((equal ptype "message")
                                  (let ((mrole (%role-keyword (or (generix.json:json-field payload "role") "assistant"))))
                                    (multiple-value-bind (cmsgs ctools)
                                        (%parse-claude-content-ext
                                         mrole (generix.json:json-field payload "content")
                                         base-dir nil pending-tools)
                                      (record-msgs cmsgs ctools))))
                                 (t
                                  (record-msgs (%parse-jsonl-entry parsed base-dir) nil)))))
                            (t
                             (let ((fallback (%parse-jsonl-entry parsed base-dir)))
                               (record-msgs fallback nil)))))))))))))
      (when (and *chat-pairing-app* existing-unpaired (fboundp 'refresh-moshi-tool-card-for-message))
        (dolist (pair existing-unpaired)
          (let ((m (cdr pair)))
            (when (or (chat-message-tool-output m)
                      (chat-message-tool-error-p m)
                      (chat-message-images m))
              (funcall 'refresh-moshi-tool-card-for-message *chat-pairing-app* m)))))
      (nreverse messages))))

(defun %chat-watch-active-p (app tok)
  (and (not (closed-p app)) (= tok (chat-watch-token app))))

(defun %chat-surface-error (app message fallback)
  (setf (chat-status-text app)
        (if (and (stringp message) (plusp (length message))) message fallback))
  (refresh-chat-ui app))

(defun %sync-chat-watch-ext (app)
  "Ensure the active terminal's transcript watch matches (TERM-VIEW-MODE APP), tab visibility,
or an open Activity/Thinking overlay, with error surfacing and large-transcript catch-up."
  (let* ((node (widget app :terminal-view))
         (terminal (or (and node (term-terminal node)) (term-choice app)))
         (want (and (not (closed-p app))
                    terminal
                    (not (nanocoder-terminal-p terminal))
                    (or (and (terminal-shown-p app) (eq (term-view-mode app) :chat))
                        (activity-overlay-open-p app))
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
         (setf (chat-status-text app) "Transcript")
         (let ((cached (side2-terminal-transcript-entries terminal)))
           (when (and cached (fboundp 'apply-transcript-stream-entries))
             (funcall 'apply-transcript-stream-entries app cached)))
         (refresh-chat-ui app)
         (side2-register-transcript-stream-listener
          app
          (lambda (ep ev)
            (when (and (%chat-watch-active-p app tok)
                       (eq ep (side2-daemon-endpoint daemon))
                       (eql (getf ev :session-id) (side2-object-id terminal))
                       (fboundp 'apply-transcript-stream-entries))
              (funcall 'apply-transcript-stream-entries app (getf ev :entries) nil ev))))
         (side2-transcript-subscribe
          terminal :continuation
          (lambda (event)
            (when (and (%chat-watch-active-p app tok) (eq (getf event :kind) :error))
              (%chat-surface-error app (getf event :message) "No transcript for this shell"))))))
      (t
       (refresh-chat-prompt-bar app)))))

;;; ===========================================================================
;;; 2. Colored Status Dots in Side2 Left Tree (and Roll-up to Tab & Space)
;;; ===========================================================================

(defclass side2-unread-section () ()
  (:documentation "Singleton branch row heading for the Unread section in side2-nav-tree."))

(defclass side2-unread-entry ()
  ((terminal   :initarg :terminal   :reader unread-entry-terminal)
   (pane       :initarg :pane       :initform nil :accessor unread-entry-pane)
   (space-name :initarg :space-name :initform ""  :accessor unread-entry-space-name))
  (:documentation "Cached leaf row in the Unread section pointing to a :DONE-UNREAD terminal."))

(defvar *side2-unread-section* (make-instance 'side2-unread-section)
  "Stable sentinel object for the Unread branch so tree expand state persists across refreshes.")

(defvar *unread-entry-cache* (make-hash-table :test #'eq)
  "Maps live SIDE2-TERMINAL -> stable SIDE2-UNREAD-ENTRY instance.")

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
  (let ((session (and (boundp 'generix.session:*active-session*)
                      (symbol-value 'generix.session:*active-session*))))
    (when session
      (let* ((win (and (fboundp 'generix.session:session-side2-win)
                       (ignore-errors (funcall 'generix.session:session-side2-win session))))
             (app (and win (native-window-live-p win) (native-window-app win))))
        (when (and (typep app 'mission-control-app) (not (closed-p app)) (terminal-shown-p app))
          (let ((tv (widget app :terminal-view)))
            (when (and tv (eq terminal (term-terminal tv)))
              (return-from %terminal-currently-viewed-p t)))))
      (when (fboundp 'generix.session:session-side2-detached-windows)
        (dolist (dwin (ignore-errors (funcall 'generix.session:session-side2-detached-windows session)))
          (let ((app (and dwin (native-window-live-p dwin) (native-window-app dwin))))
            (when (and (typep app 'mission-control-app) (not (closed-p app)) (terminal-shown-p app))
              (let ((tv (widget app :terminal-view)))
                (when (and tv (eq terminal (term-terminal tv)))
                  (return-from %terminal-currently-viewed-p t)))))))))
  nil)

(defvar *question-notices* (make-hash-table :test #'eq)
  "Live terminal to its pending question notification ID.")

(defun %dismiss-question-notice (terminal)
  (let ((id (gethash terminal *question-notices*)))
    (when id
      (dismiss-notification id)
      (remhash terminal *question-notices*))))

(defun %live-question-p (term)
  (and (side2-object-current-p term)
       (side2-daemon-live-p (side2-object-daemon term))
       (let ((agent (side2-terminal-agent term)))
         (and agent (side2-agent-question-pending-p agent)))))

(defun side2-mark-terminal-viewed (terminal)
  "Clear done-unread state for TERMINAL now that the user is viewing it, and
send TerminalClearFlags to side2d when remote unread/attention flags are set so
other clients (e.g. cadrlet) clear their badge live.
Returns true if a done-unread or remote flag was cleared."
  (when terminal
    ;; Acknowledging the toast does not answer the question.
    (%dismiss-question-notice terminal)
    (let ((cleared (side2-acknowledge-completion terminal))
          (has-remote-flag (or (side2-terminal-unread-p terminal)
                               (side2-terminal-attention-p terminal))))
      (when has-remote-flag
        (unless (gethash terminal *terminal-unread-cleared*)
          (setf (gethash terminal *terminal-unread-cleared*) t
                cleared t)
          (let ((daemon (side2-object-daemon terminal)))
            (when (and daemon (side2-daemon-live-p daemon)
                       (side2-clear-flags-available-p))
              (side2-clear-terminal-flags terminal)))))
      (and cleared t))))

(defun %on-terminal-unread-cleared (terminal)
  "Clear local :DONE-UNREAD state when side2d broadcasts TerminalStatusUpdate
clearing TERMINAL's unread/attention flags (e.g. viewed remotely in cadrlet)."
  (when terminal
    (side2-acknowledge-completion terminal)
    (remhash terminal *terminal-unread-cleared*)
    (setf *status-dot-generation* -1)))

(setf *side2-terminal-unread-cleared-hook* #'%on-terminal-unread-cleared)

(defun %prune-status-dot-tables ()
  "Drop dead terminals from status-dot tables when they grow large."
  (when (or (> (hash-table-count *terminal-unread-cleared*) 64)
            (> (hash-table-count *unread-entry-cache*) 64))
    (let ((live (make-hash-table :test #'eq)))
      (dolist (daemon (side2-daemons))
        (dolist (term (side2-daemon-terminals daemon))
          (setf (gethash term live) t)))
      (dolist (tbl (list *terminal-unread-cleared* *unread-entry-cache*))
        (let ((dead nil))
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (unless (gethash k live) (push k dead)))
                   tbl)
          (dolist (k dead) (remhash k tbl)))))))

(defvar *side2-notify-on-idle-p* t
  "When T, notify once after one minute of continuous, unseen idle following work.")

(defun %focus-terminal-in-app (app terminal &key force-pty)
  "Switch APP to TERMINAL (forcing raw :PTY terminal view when FORCE-PTY is true) and focus it."
  (when (and app (not (closed-p app)) terminal)
    (setf (term-choice app) terminal)
    (when (and force-pty (eq (term-view-mode app) :chat))
      (set-side2-terminal-view-mode app :pty))
    (let ((tabs (widget app :tabs)))
      (when (and tabs (not (eql (ui-selected-index tabs) *terminal-tab*)))
        (setf (ui-selected-index tabs) *terminal-tab*
              (last-tab app) *terminal-tab*)))
    (when (compact-chrome-p app)
      (setf (active-view app)
            (if (and (not force-pty) (eq (term-view-mode app) :chat)) :chat :terminal)))
    (show-terminal app terminal)
    (refresh app)
    (if (and (not force-pty) (eq (term-view-mode app) :chat))
        (focus-chat-input app)
        (focus-terminal app))))

(defun %focus-terminal-in-mission-control (terminal &key force-pty)
  "Focus Side2 Mission Control (or live Workbench Side2) and switch directly to TERMINAL."
  (unless *mounted-controls*
    (open-mission-control))
  (let ((apps (%live-mission-control-apps)))
    (unless apps
      (open-mission-control)
      (setf apps (%live-mission-control-apps)))
    (dolist (app apps)
      (%focus-terminal-in-app app terminal :force-pty force-pty))))

(defun side2-agent-question-p (agent)
  "True when AGENT is blocked on an interactive TUI question (source \"screen:question\"
or detail starting with \"Question\", case-insensitive)."
  (when (typep agent 'side2-agent)
    (let ((src (or (side2-agent-source agent) ""))
          (det (string-left-trim '(#\Space #\Tab #\Return #\Newline)
                                 (or (side2-agent-detail agent) ""))))
      (or (side2-agent-question-pending-p agent)
          (string-equal src "screen:question")
          (and (>= (length det) 8)
               (string-equal det "Question" :end1 8))))))

(defun side2-notify-agent-question (agent)
  "One informational alert per newly opened inline question group."
  (let ((term (side2-agent-terminal agent)))
    (when (and term (%live-question-p term) (eq agent (side2-terminal-agent term))
               (not (open-session-prompt term)) (not (%terminal-currently-viewed-p term))
               (not (gethash term *question-notices*)))
      (let ((name (or (side2-terminal-custom-name term) (side2-agent-name agent))))
        (setf (gethash term *question-notices*)
              (notification-id
               (push-notification
                :app-name "side2"
                :summary (display-text (format nil "~A has a question" name) 60)
                :body (if (eq (side2-agent-state agent) :working)
                          "Still working. Open the terminal to reply."
                          "Open the terminal to reply.")
                :urgency :normal :timeout-ms 12000
                :action-fn (lambda ()
                             (when (%live-question-p term)
                               (%focus-terminal-in-mission-control term :force-pty t))))))))))

(defun side2-notify-agent-blocked (agent)
  "Emit a desktop notification for a :BLOCKED agent with no open MCP prompt.
Clicking the notification jumps straight to AGENT's terminal in PTY mode.
Uses :CRITICAL urgency and \"~A asks\" summary for screen:question / Question details."
  (when (and (typep agent 'side2-agent)
             (eq (side2-agent-state agent) :blocked)
             (side2-daemon-live-p (side2-object-daemon agent))
             (eq agent (side2-find-agent (side2-object-daemon agent) (side2-object-id agent)))
             (not (open-session-prompt agent)))
    (let* ((question-p (side2-agent-question-p agent))
           (name (side2-agent-name agent))
           (detail (or (side2-agent-detail agent) ""))
           (term (side2-agent-terminal agent))
           (summary (display-text
                     (format nil (if question-p "~A asks" "~A is blocked") name)
                     40))
           (body (display-text
                  (if (plusp (length detail)) detail "Waiting for you")
                  90))
           (action (if term
                       (lambda () (%focus-terminal-in-mission-control term :force-pty t))
                       #'open-mission-control)))
      (push-notification
       :app-name "side2"
       :summary summary
       :body body
       :urgency (if question-p :critical :normal)
       :timeout-ms (if question-p 12000 9000)
       :action-fn action))))

(defun side2-has-unviewed-question-p (app)
  "True when any live :BLOCKED question agent (screen:question / Question detail)
is waiting and APP is not already viewing its terminal in PTY mode."
  (let* ((tv (and app (widget app :terminal-view)))
         (viewed-term (and (terminal-shown-p app)
                           (eq (term-view-mode app) :pty)
                           tv (term-terminal tv))))
    (some (lambda (a)
            (and (eq (side2-agent-state a) :blocked)
                 (side2-agent-question-p a)
                 (not (eq viewed-term (side2-agent-terminal a)))))
          (side2-all-agents))))

(defun side2-blocked-agents-for-card ()
  "Include inline questions in the waiting-agent card without forcing it open."
  (let ((blocked (remove-if-not (lambda (a) (or (eq (side2-agent-state a) :blocked)
                                                (side2-agent-question-pending-p a)))
                                (side2-all-agents))))
    (when blocked
      (stable-sort blocked
                   (lambda (a b)
                     (and (side2-agent-question-p a)
                          (not (side2-agent-question-p b))))))))

(defun side2-build-blocked-agent-card-widgets (app blocked)
  "Build retained card widgets for inline questions and non-MCP blocked agents
with a Jump to Terminal button that focuses the agent's live PTY."
  (loop for agent in blocked
        for idx from 0
        for term = (side2-agent-terminal agent)
        for q-p = (side2-agent-question-p agent)
        for detail = (or (side2-agent-detail agent) "")
        for name = (if term
                       (or (side2-terminal-display-name term) (side2-agent-name agent))
                       (side2-agent-name agent))
        append
        (let ((target-term term))
          (list
           (apply #'ui-row
                  (loop for obj in (list agent target-term)
                        when obj
                          collect (make-instance 'ui-presentation-chip :object obj
                                                 :ptype (present-object obj))))
           (ui-lbl (format nil (if q-p "~A asks:" "~A is waiting:") name))
           (make-instance 'ui-wrapped-label
                          :text (if (plusp (length detail))
                                    detail
                                    "Waiting for input in terminal."))
           (ui-btn "Jump to Terminal"
                   (lambda ()
                     (when target-term
                       (%focus-terminal-in-app app target-term :force-pty t)))
                   :id (list :jump-blocked (side2-object-id agent))
                   :enabled-p (not (null target-term))
                   :primary (zerop idx))))))

(defun side2-notify-agent-finished (terminal)
  "Emit a desktop notification when TERMINAL's agent finished working while not viewed."
  (when (and *side2-notify-on-idle-p*
             (typep terminal 'side2-terminal)
             (side2-object-current-p terminal)
             (side2-terminal-done-unread-p terminal)
             (not (open-session-prompt terminal))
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
  "Acknowledge visible completions and cache spinner activity once per model change.
Turn tracking runs in the client independently of how many views poll or render."
  (let ((gen (side2-model-generation)))
    (unless (= gen *status-dot-generation*)
      (setf *status-dot-generation* gen)
      (maphash (lambda (term id)
                 (declare (ignore id))
                 (unless (%live-question-p term) (%dismiss-question-notice term)))
               *question-notices*)
      (let ((any-working nil))
        (dolist (daemon (side2-daemons))
          (let ((live (side2-daemon-live-p daemon)))
            (dolist (terminal (side2-daemon-terminals daemon))
              (unless (and live (or (side2-terminal-unread-p terminal)
                                    (side2-terminal-attention-p terminal)))
                (remhash terminal *terminal-unread-cleared*))
              (when live
                (when (eq (side2-session-display-state terminal) :working)
                  (setf any-working t))
                (cond ((%terminal-currently-viewed-p terminal)
                       (side2-mark-terminal-viewed terminal))
                      ((open-session-prompt terminal)
                       (side2-acknowledge-completion terminal)))))))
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
  (not (null (side2-session-prompt terminal))))

(defun side2-node-status-dot (object)
  "Return the status dot keyword for OBJECT (:BLOCKED, :WORKING, :DONE-UNREAD, :IDLE, or NIL).
Rolls up across panes -> tabs -> spaces by priority:
  :BLOCKED (red) > :WORKING (blue) > :DONE-UNREAD (green) > :IDLE (grey) > NIL.
Allocates 0 B on steady frames."
  (side2-update-agent-unread-state)
  (typecase object
    (side2-terminal
     (let ((astate (side2-session-display-state object)))
       (cond
         ((eq astate :blocked) :blocked)
         ((eq astate :working) :working)
         ((side2-terminal-done-unread-p object) :done-unread)
         ((and (eq astate :unknown) (nanocoder-terminal-p object)) nil)
         ((or (side2-terminal-alive-p object) (eq astate :idle) (eq astate :exited)) :idle)
         (t nil))))
    (side2-agent
     (let ((term (side2-agent-terminal object)))
       (if term
           (side2-node-status-dot term)
           (case (side2-session-display-state object)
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
    (side2-unread-section :done-unread)
    (side2-unread-entry :done-unread)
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

(defun %string-prefix-ci-p (prefix str)
  "Case-insensitive prefix check with 0 B allocation."
  (declare (type string prefix str))
  (let ((plen (length prefix))
        (slen (length str)))
    (and (>= slen plen)
         (string-equal prefix str :end2 plen))))

(defun %normalize-harness-kind (harness)
  "Normalize raw HARNESS string into :CLAUDE, :CODEX, :AGY, :NANOCODER, :OTHER, or NIL for plain shells (0 B)."
  (when (and (stringp harness) (plusp (length harness)))
    (cond
      ((string-equal harness "shell") nil)
      ((or (string-equal harness "claude")
           (%string-prefix-ci-p "claude-" harness)
           (%string-prefix-ci-p "claude " harness))
       :claude)
      ((or (string-equal harness "codex")
           (%string-prefix-ci-p "codex-" harness)
           (%string-prefix-ci-p "openai-codex" harness))
       :codex)
      ((or (string-equal harness "agy")
           (string-equal harness "antigravity")
           (%string-prefix-ci-p "agy-" harness)
           (%string-prefix-ci-p "antigravity-" harness))
       :agy)
      ((string-equal harness "nanocoder") :nanocoder)
      (t :other))))

(defun side2-node-harness-kind (object)
  "Return the normalized agent harness keyword (:CLAUDE, :CODEX, :AGY, :NANOCODER, :OTHER, or NIL) for OBJECT.
Resolves agent rows (SIDE2-PANE, SIDE2-UNREAD-ENTRY, SIDE2-TERMINAL, SIDE2-AGENT) with 0 B allocation;
plain shells and container rows (hosts, spaces, tabs) return NIL."
  (typecase object
    (side2-agent
     (%normalize-harness-kind (side2-agent-harness object)))
    (side2-terminal
     (let ((agent (side2-terminal-agent object)))
       (when agent (%normalize-harness-kind (side2-agent-harness agent)))))
    (side2-pane
     (let* ((term (side2-pane-terminal object))
            (agent (and term (side2-terminal-agent term)))
            (from-agent (and agent (%normalize-harness-kind (side2-agent-harness agent)))))
       (or from-agent (%normalize-harness-kind (side2-pane-harness object)))))
    (side2-unread-entry
     (let* ((term (unread-entry-terminal object))
            (pane (unread-entry-pane object)))
       (or (and term (side2-node-harness-kind term))
           (and pane (side2-node-harness-kind pane)))))
    (t nil)))

(defun side2-harness-sigil (kind &key ascii-p)
  "Return the compact Unicode (or ASCII when ASCII-P is true) sigil string for harness KIND.
Maps :CLAUDE -> \"✳\"/\"*\", :CODEX -> \">_\", :AGY -> \"✦\"/\"+\", :NANOCODER -> \"N\", :OTHER -> \"◇\"/\"?\". Allocates 0 B."
  (case kind
    (:claude (if ascii-p "*" "✳"))
    (:codex  ">_")
    (:agy    (if ascii-p "+" "✦"))
    (:nanocoder "N")
    (:other  (if ascii-p "?" "◇"))
    (otherwise nil)))

(defun %harness-emblem-radius ()
  "Logical pixel radius for sidebar harness emblems scaled to the active tree font size (0 B)."
  (max 4 (floor (* (side2-tree-font-size) 38) 100)))

(defun %harness-emblem-column-advance ()
  "Horizontal logical pixel advance reserved for the sidebar harness emblem column (0 B)."
  (+ (* 2 (%harness-emblem-radius)) 6))

(defun %harness-emblem-color (kind theme selected-p)
  "Resolve surface-aware WCAG-contrasting RGBA color for harness KIND on THEME (0 B)."
  (let ((surface (if selected-p :active :well)))
    (case kind
      (:claude (theme-semantic-fg theme :warn :surface surface))
      (:codex  (theme-semantic-fg theme :ok :surface surface))
      (:agy    (theme-semantic-fg theme :accent :surface surface))
      (:nanocoder (theme-semantic-fg theme :fg :surface surface))
      (otherwise (theme-semantic-fg theme :muted :surface surface)))))

(declaim (inline %emblem-blend-pixel %emblem-seg-dist-sq))

(defun %emblem-blend-pixel (sap off sr sg sb sa)
  "Source-over blend non-premultiplied SR,SG,SB,SA (0..255) onto BGRA pixel at SAP+OFF (0 B)."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum off)
           (type (unsigned-byte 8) sr sg sb sa)
           (optimize (speed 3) (safety 0)))
  (when (> sa 0)
    (if (>= sa 255)
        (setf (sb-sys:sap-ref-32 sap off)
              (logior #xFF000000 (ash sr 16) (ash sg 8) sb))
        (let* ((dst (sb-sys:sap-ref-32 sap off))
               (da (ldb (byte 8 24) dst))
               (dr (ldb (byte 8 16) dst))
               (dg (ldb (byte 8 8) dst))
               (db (ldb (byte 8 0) dst))
               (inv (- 255 sa))
               (nr (ash (+ (* sr sa) (* dr inv) 128) -8))
               (ng (ash (+ (* sg sa) (* dg inv) 128) -8))
               (nb (ash (+ (* sb sa) (* db inv) 128) -8))
               (na (min 255 (+ sa (ash (+ (* da inv) 128) -8)))))
          (declare (type (unsigned-byte 32) dst)
                   (type (unsigned-byte 8) da dr dg db inv nr ng nb na))
          (setf (sb-sys:sap-ref-32 sap off)
                (logior (ash na 24) (ash nr 16) (ash ng 8) nb))))))

(defun %emblem-seg-dist-sq (px py ax ay bx by)
  "Squared distance from point (PX,PY) to segment (AX,AY)-(BX,BY) in unboxed single-floats (0 B)."
  (declare (type single-float px py ax ay bx by)
           (optimize (speed 3) (safety 0)))
  (let* ((abx (- bx ax))
         (aby (- by ay))
         (len2 (+ (* abx abx) (* aby aby))))
    (if (<= len2 1.0f-6)
        (let ((dx (- px ax)) (dy (- py ay)))
          (+ (* dx dx) (* dy dy)))
        (let* ((t0 (/ (+ (* (- px ax) abx) (* (- py ay) aby)) len2))
               (tc (max 0.0f0 (min 1.0f0 t0)))
               (cx (+ ax (* tc abx)))
               (cy (+ ay (* tc aby)))
               (dx (- px cx))
               (dy (- py cy)))
          (+ (* dx dx) (* dy dy))))))

(defstruct (side2-emblem-cache-entry (:conc-name sece-))
  (kind nil)
  (r-log 0 :type fixnum)
  (sfp 0 :type (unsigned-byte 32))
  (rgba 0 :type (unsigned-byte 32))
  (canvas nil))

(defvar *side2-emblem-gpu-cache* (make-array 64 :initial-element nil)
  "Small flat cache of pre-rasterized transparent RGBA-CANVAS agent emblems for GPU-UI (0 B steady-state).")
(defvar *side2-emblem-gpu-cache-count* 0)

(defun %paint-side2-harness-emblem-raw (canvas cx-log cy-log r-log kind rgba)
  "Rasterize a HiDPI-native vector harness emblem directly into CANVAS's CPU SAP (0 B)."
  (declare (type fixnum cx-log cy-log r-log)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (when (or (null kind) (< r-log 3))
    (return-from %paint-side2-harness-emblem-raw nil))
  (let* ((sfp (the fixnum (generix.canvas:canvas-scale-fp canvas)))
         (hi-p (> sfp generix.canvas:+canvas-scale-fp-one+))
         (scale (if hi-p
                    (/ (float sfp 1.0f0) (float generix.canvas:+canvas-scale-fp-one+ 1.0f0))
                    1.0f0))
         (cx (+ (* (float cx-log 1.0f0) scale) (* 0.5f0 scale)))
         (cy (+ (* (float cy-log 1.0f0) scale) (* 0.5f0 scale)))
         (sym-r (* (float r-log 1.0f0) scale))
         (sym-half-w (max (* 0.75f0 scale) (* sym-r 0.17f0)))
         (glyph-kind (case kind
                       (:claude 1)
                       (:codex  2)
                       (:agy    3)
                       (:nanocoder 4)
                       (otherwise 5)))
         (sr (ldb (byte 8 24) rgba))
         (sg (ldb (byte 8 16) rgba))
         (sb (ldb (byte 8 8) rgba))
         (sa-base (ldb (byte 8 0) rgba))
         (sap (generix.canvas:canvas-sap canvas))
         (pw (the fixnum (generix.canvas:canvas-pixel-width canvas)))
         (ph (the fixnum (generix.canvas:canvas-pixel-height canvas)))
         (r-bound (+ sym-r sym-half-w 1.5f0))
         (c60 (* sym-r 0.5f0))
         (s60 (* sym-r 0.8660254f0))
         (sym-w2 (* sym-half-w sym-half-w))
         (sym-aa-hi (+ sym-half-w 1.0f0))
         (sym-aa-hi2 (* sym-aa-hi sym-aa-hi)))
    (declare (type single-float scale cx cy sym-r sym-half-w r-bound c60 s60 sym-w2 sym-aa-hi sym-aa-hi2)
             (type fixnum glyph-kind sr sg sb sa-base pw ph))
    (multiple-value-bind (cl ct cr cb)
        (if hi-p
            (generix.canvas::%physical-clip-bounds canvas)
            (generix.canvas::%clip-bounds canvas))
      (declare (type fixnum cl ct cr cb))
      (let ((x0 (max 0 cl (the fixnum (floor (- cx r-bound)))))
            (y0 (max 0 ct (the fixnum (floor (- cy r-bound)))))
            (x1 (min pw cr (the fixnum (ceiling (+ cx r-bound)))))
            (y1 (min ph cb (the fixnum (ceiling (+ cy r-bound))))))
        (declare (type fixnum x0 y0 x1 y1))
        (loop for py fixnum from y0 below y1
              for dy single-float = (- (+ (float py 1.0f0) 0.5f0) cy)
              for row-off fixnum = (* py pw 4)
              do (loop for px fixnum from x0 below x1
                       for dx single-float = (- (+ (float px 1.0f0) 0.5f0) cx)
                       do (let ((cov 0.0f0))
                            (declare (type single-float cov))
                            (case glyph-kind
                              ;; Claude: 6-ray Anthropic starburst (0, 60, 120 deg)
                              (1
                               (let* ((d1 (%emblem-seg-dist-sq dx dy (- sym-r) 0.0f0 sym-r 0.0f0))
                                      (d2 (%emblem-seg-dist-sq dx dy (- c60) (- s60) c60 s60))
                                      (d3 (%emblem-seg-dist-sq dx dy c60 (- s60) (- c60) s60))
                                      (md2 (min d1 (min d2 d3))))
                                 (declare (type single-float d1 d2 d3 md2))
                                 (when (< md2 sym-aa-hi2)
                                   (setf cov (if (<= md2 sym-w2)
                                                 1.0f0
                                                 (max 0.0f0 (min 1.0f0 (- sym-aa-hi (sqrt (the (single-float 0.0f0) (max 0.0f0 md2)))))))))))
                              ;; Codex: crisp >_ terminal prompt mark
                              (2
                               (let* ((gx0 (* sym-r -0.82f0))
                                      (gx1 (* sym-r -0.04f0))
                                      (gy  (* sym-r 0.58f0))
                                      (ux0 (* sym-r 0.14f0))
                                      (ux1 (* sym-r 0.88f0))
                                      (uy  (* sym-r 0.56f0))
                                      (d1 (%emblem-seg-dist-sq dx dy gx0 (- gy) gx1 0.0f0))
                                      (d2 (%emblem-seg-dist-sq dx dy gx1 0.0f0 gx0 gy))
                                      (d3 (%emblem-seg-dist-sq dx dy ux0 uy ux1 uy))
                                      (md2 (min d1 (min d2 d3))))
                                 (declare (type single-float gx0 gx1 gy ux0 ux1 uy d1 d2 d3 md2))
                                 (when (< md2 sym-aa-hi2)
                                   (setf cov (if (<= md2 sym-w2)
                                                 1.0f0
                                                 (max 0.0f0 (min 1.0f0 (- sym-aa-hi (sqrt (the (single-float 0.0f0) (max 0.0f0 md2)))))))))))
                              ;; Antigravity / Gemini: 4-point concave diamond star
                              (3
                               (let* ((ax (max 0.0f0 (/ (abs dx) (max 0.5f0 (* sym-r 1.12f0)))))
                                      (ay (max 0.0f0 (/ (abs dy) (max 0.5f0 (* sym-r 1.12f0)))))
                                      (val (+ (sqrt (the (single-float 0.0f0) ax))
                                              (sqrt (the (single-float 0.0f0) ay))))
                                      (edge (* (- 1.08f0 val) (* sym-r 1.25f0))))
                                 (declare (type single-float ax ay val edge))
                                 (when (> edge 0.0f0)
                                   (setf cov (min 1.0f0 edge)))))
                              ;; Nanocoder: two uprights and a diagonal.
                              (4
                               (let* ((w (* sym-r 0.68f0))
                                      (h (* sym-r 0.85f0))
                                      (rail (%emblem-seg-dist-sq (abs dx) dy w (- h) w h))
                                      (diag (%emblem-seg-dist-sq dx dy (- w) (- h) w h))
                                      (d2 (min rail diag)))
                                 (declare (type single-float w h rail diag d2))
                                 (when (< d2 sym-aa-hi2)
                                   (setf cov (if (<= d2 sym-w2) 1.0f0
                                                 (max 0.0f0 (- sym-aa-hi (sqrt (max 0.0f0 d2)))))))))
                              ;; Other non-shell harness: crisp hollow diamond
                              (otherwise
                               (let* ((man (+ (abs dx) (abs dy)))
                                      (d (abs (- man (* sym-r 0.78f0)))))
                                 (declare (type single-float man d))
                                 (when (< d sym-aa-hi)
                                   (setf cov (if (<= d sym-half-w)
                                                 1.0f0
                                                 (max 0.0f0 (min 1.0f0 (- sym-aa-hi d)))))))))
                            (when (> cov 0.0f0)
                              (let ((alpha (the fixnum (truncate (+ (* (float sa-base 1.0f0) cov) 0.5f0)))))
                                (declare (type fixnum alpha))
                                (%emblem-blend-pixel sap (+ row-off (the fixnum (* px 4)))
                                                     sr sg sb alpha)))))))))
  nil)

(defun %lookup-or-build-side2-emblem-canvas (kind r-log sfp rgba)
  "Return a cached transparent RGBA-CANVAS containing the rasterized emblem (0 B steady-state)."
  (declare (type fixnum r-log)
           (type (unsigned-byte 32) sfp rgba))
  (let ((cache *side2-emblem-gpu-cache*)
        (n *side2-emblem-gpu-cache-count*))
    (dotimes (i n)
      (let ((e (svref cache i)))
        (when (and e
                   (eq (sece-kind e) kind)
                   (= (sece-r-log e) r-log)
                   (= (sece-sfp e) sfp)
                   (= (sece-rgba e) rgba))
          (return-from %lookup-or-build-side2-emblem-canvas (sece-canvas e)))))
    (let* ((pad (+ r-log 3))
           (box (* 2 pad))
           (off (generix.canvas:make-rgba-canvas box box :scale-fp sfp)))
      (generix.canvas:canvas-clear off #x00000000)
      (%paint-side2-harness-emblem-raw off pad pad r-log kind rgba)
      (if (< n (length cache))
          (progn
            (setf (svref cache n)
                  (make-side2-emblem-cache-entry :kind kind :r-log r-log :sfp sfp
                                                 :rgba rgba :canvas off))
            (incf *side2-emblem-gpu-cache-count*))
          (let ((old (svref cache 0)))
            (when (and old (sece-canvas old))
              (ignore-errors (generix.canvas:destroy-rgba-canvas (sece-canvas old))))
            (replace cache cache :start1 0 :start2 1)
            (setf (svref cache (1- (length cache)))
                  (make-side2-emblem-cache-entry :kind kind :r-log r-log :sfp sfp
                                                 :rgba rgba :canvas off))))
      off)))

(defun paint-side2-harness-emblem (canvas cx-log cy-log r-log kind rgba)
  "Render a crisp HiDPI-native vector harness emblem (:CLAUDE starburst, :CODEX >_, :AGY 4-point star,
:NANOCODER letter N, or :OTHER diamond) centered at (CX-LOG, CY-LOG) with logical radius R-LOG and RGBA ink.
Supports both CPU canvases and GPU-UI display lists (packed into the unified GPU icon atlas, 0 B steady-state)."
  (declare (type fixnum cx-log cy-log r-log)
           (type (unsigned-byte 32) rgba))
  (when (or (null kind) (< r-log 3))
    (return-from paint-side2-harness-emblem nil))
  (let ((dl (generix.canvas::%canvas-gpu-dl canvas)))
    (if dl
        (let* ((pad (+ r-log 3))
               (box (* 2 pad))
               (bx0 (- cx-log pad))
               (by0 (- cy-log pad))
               (sfp (generix.canvas:canvas-scale-fp canvas))
               (off (%lookup-or-build-side2-emblem-canvas kind r-log sfp rgba)))
          (if generix.icons::*gpu-ui-icon-hook*
              (let* ((hi-p (> sfp generix.canvas:+canvas-scale-fp-one+))
                     (dx (if hi-p (generix.canvas:canvas-scale-px bx0 sfp) bx0))
                     (dy (if hi-p (generix.canvas:canvas-scale-px by0 sfp) by0))
                     (dw (if hi-p (max 1 (- (generix.canvas:canvas-scale-px (+ bx0 box) sfp) dx)) box))
                     (dh (if hi-p (max 1 (- (generix.canvas:canvas-scale-px (+ by0 box) sfp) dy)) box)))
                (multiple-value-bind (left top right bottom)
                    (if hi-p
                        (generix.canvas::%physical-clip-bounds canvas)
                        (generix.canvas::%clip-bounds canvas))
                  (funcall (the function generix.icons::*gpu-ui-icon-hook*)
                           dl off dx dy dw dh left top right bottom 255)))
              (generix.canvas:canvas-blit-bgra-canvas canvas off bx0 by0 box box))
          nil)
        (%paint-side2-harness-emblem-raw canvas cx-log cy-log r-log kind rgba))))

(defun side2-tick-status-spinner (app &optional now)
  "Advance the Braille spinner for :WORKING agents when *STATUS-SPINNER-INTERVAL-MS* elapses
and invalidate APP's nav tree (and Moshi chat header if visible) so it repaints smoothly.
Allocates 0 B on steady ticks."
  (side2-update-agent-unread-state)
  (when (and *any-agent-working-p* (%status-spinner-enabled-p))
    (let ((tree (widget app :tree))
          (tnow (or now (get-internal-real-time))))
      ;; Share the clock, but let each window repaint once per tick. The first
      ;; poll must not consume the other detached or embedded views' frames.
      (when (>= (the fixnum tnow) *status-spinner-next-tick*)
        (let ((n (length *status-spinner-frames*))
              (step (max 1 (truncate (* *status-spinner-interval-ms*
                                        internal-time-units-per-second)
                                     1000))))
          (when (plusp n)
            (setf *status-spinner-frame* (mod (1+ *status-spinner-frame*) n)))
          (setf *status-spinner-next-tick* (+ (the fixnum tnow) step))))
      (when (and tree (/= (tree-spinner-tick tree) *status-spinner-next-tick*))
        (setf (tree-spinner-tick tree) *status-spinner-next-tick*)
        (let ((nav (and (tree-spinner-visible-p tree) (ui-visible-p tree)
                        (nav-open-p app) (not (term-focused-p app))))
              (hdr (and (eq (term-view-mode app) :chat) (terminal-shown-p app)
                        (eq :working (side2-session-display-state
                                      (term-terminal (widget app :terminal-view))))
                        (widget app :chat-header))))
          (when nav (ui-invalidate tree))
          (when (and hdr (ui-visible-p hdr)) (ui-invalidate hdr))
          (or nav (and hdr (ui-visible-p hdr))))))))

;;; Larger, easily readable Side2 left-hand sidebar tree font & row height (0 B idle)

(defvar *side2-tree-font-size* nil
  "Explicit pixel size (11..24) for side2-nav-tree rows, or NIL for auto (max 14 (+ *ui-font-size* 1)).")
(declaim (type fixnum *side2-tree-font-cache-px* *side2-tree-font-cell-h*
               *side2-tree-glyph-cell-h* *side2-tree-age-cell-h*))
(defvar *side2-tree-font-cache-px* -1
  "Pixel size at which cached tree font specs and metrics were computed.")
(defvar *side2-tree-font-normal* (cons :ui 14)
  "0-B reused font spec for normal side2-nav-tree rows (tabs, panes, agents).")
(defvar *side2-tree-font-bold* (cons :ui-bold 14)
  "0-B reused font spec for structural side2-nav-tree header rows (hosts, daemons, spaces).")
(defvar *side2-tree-glyph-font* (cons :mono 13)
  "0-B reused font spec for scaled Unicode status glyphs in side2-nav-tree.")
(defvar *side2-tree-age-font* (cons :mono-small 11)
  "0-B reused font spec for compact right-aligned age badges in side2-nav-tree.")
(defvar *side2-tree-font-cell-h* 17
  "Cached pixel line height of *SIDE2-TREE-FONT-NORMAL*.")
(defvar *side2-tree-glyph-cell-h* 16
  "Cached pixel line height of *SIDE2-TREE-GLYPH-FONT*.")
(defvar *side2-tree-age-cell-h* 13
  "Cached pixel line height of *SIDE2-TREE-AGE-FONT*.")

(defvar *side2-tree-font-ascent* 11
  "Cached pixel ascent of *SIDE2-TREE-FONT-NORMAL* for optical emblem alignment.")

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
            (cdr *side2-tree-age-font*) (max 10 (- px 3))
            *side2-tree-font-cache-px* px)
      (multiple-value-bind (_cw ch asc)
          (generix.canvas:font-metrics :font *side2-tree-font-normal*)
        (declare (ignore _cw))
        (setf *side2-tree-font-cell-h* (max px ch)
              *side2-tree-font-ascent* (max 8 (if (and (integerp asc) (plusp asc)) asc (floor ch 2)))))
      (multiple-value-bind (_gw gh _gasc)
          (generix.canvas:font-metrics :font *side2-tree-glyph-font*)
        (declare (ignore _gw _gasc))
        (setf *side2-tree-glyph-cell-h* (max 12 gh)))
      (multiple-value-bind (_aw ah _aasc)
          (generix.canvas:font-metrics :font *side2-tree-age-font*)
        (declare (ignore _aw _aasc))
        (setf *side2-tree-age-cell-h* (max 10 ah)))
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
  "Render Unicode status GLYPH via the scaled tree glyph font stack (0 B allocation).
Falls back to pre-allocated crisp ASCII markers when the active font backend lacks Unicode."
  (%ensure-side2-tree-font-cache)
  (let ((draw-glyph (if (generix.canvas::%unicode-font-available-p)
                        glyph
                        (cond ((eq glyph *status-glyph-blocked*) "!")
                              ((eq glyph *status-glyph-done-unread*) "+")
                              ((eq glyph *status-glyph-idle*) "o")
                              (t "*")))))
    (when selected-p
      ;; Subtle 1px drop shadow keeps colored glyphs crisp on highlighted selection bevels.
      (canvas-draw-text canvas draw-glyph (1+ x) (1+ y) (theme-well-base theme)
                        :font *side2-tree-glyph-font*))
    (canvas-draw-text canvas draw-glyph x y color :font *side2-tree-glyph-font*)))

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
                  (glyph-adv (%status-glyph-column-advance))
                  (emblem-adv (%harness-emblem-column-advance)))
              (dolist (row (ui-children n))
                (let* ((obj (ui-object row))
                       (font (if (typep obj '(or side2-daemon side2-endpoint side2-space side2-unread-section))
                                 *side2-tree-font-bold*
                                 *side2-tree-font-normal*))
                       (cell (first (generix.ui::row-cells row)))
                       (txt (if (stringp cell) cell (princ-to-string cell))))
                  (setf best (max best (+ (* 14 (generix.ui::row-depth row))
                                          24 glyph-adv
                                          (if (side2-node-harness-kind obj) emblem-adv 0)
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
    (setf (tree-spinner-visible-p n) nil)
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
                 (header-p (typep obj '(or side2-daemon side2-endpoint side2-space side2-unread-section)))
                 (active-shell-p
                   (and (typep obj 'side2-pane)
                        (side2-pane-active-p obj)
                        (let* ((tb (side2-pane-tab obj))
                               (sp (and tb (side2-tab-space tb))))
                          (and tb (or (null sp)
                                      (eql (side2-object-id tb) (side2-space-active-tab-id sp)))))))
                 (font (if (or header-p active-shell-p) *side2-tree-font-bold* *side2-tree-font-normal*))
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
                 (harness-kind (side2-node-harness-kind obj))
                 (lead-x (+ x (if branch 18 8)))
                 (text-y (+ y (max 1 (floor (- rh *side2-tree-font-cell-h*) 2))))
                 (glyph-y (+ y (max 1 (floor (- rh *side2-tree-glyph-cell-h*) 2))))
                 (emblem-x (if glyph (+ lead-x (%status-glyph-column-advance)) lead-x))
                 (text-x (if harness-kind (+ emblem-x (%harness-emblem-column-advance)) emblem-x))
                 (clip-w (max 0 (- (+ rx rw) text-x 4))))
            (when (eq dot :working) (setf (tree-spinner-visible-p table) t))
            (canvas-fill-rect c rx y rw rh bg)
            (if litho
                (cond (selected
                       (canvas-fill-rect c rx y (min 3 rw) rh (theme-signal-accent theme)))
                      (active-shell-p
                       (canvas-fill-rect c rx (+ y 4) (min 2 rw) (max 1 (- rh 8)) (theme-signal-accent theme)))
                      ((and header-p (> rh 1))
                       (canvas-fill-rect c rx (+ y rh -1) rw 1 (theme-rule-muted theme))))
                (cond (selected
                       (paint-bevel c rx y rw rh
                                    (bevel-ramp-base ar) (bevel-ramp-hi ar)
                                    (bevel-ramp-lo ar) :bevel 1))
                      (active-shell-p
                       (canvas-fill-rect c rx (+ y 4) (min 2 rw) (max 1 (- rh 8)) (bevel-ramp-base ar)))))
            (when branch
              (canvas-draw-triangle c (+ x 8) (+ y (floor rh 2)) 4
                                    (if (generix.ui::tree-expanded-p table obj)
                                        :down :right)
                                    branch-fg))
            (when glyph
              (%paint-status-glyph c lead-x glyph-y glyph (%dot-color dot theme dot-selected-p)
                                   (and selected (not litho)) theme))
            (when harness-kind
              (let ((er (%harness-emblem-radius)))
                (when (< (+ emblem-x (* 2 er)) (+ rx rw -4))
                  (let ((emblem-cy (+ text-y (floor (* *side2-tree-font-ascent* 55) 100)))
                        (emblem-fg (%harness-emblem-color harness-kind theme dot-selected-p)))
                    (when (and selected (not litho))
                      (paint-side2-harness-emblem c (+ emblem-x er 1) (1+ emblem-cy) er
                                                  harness-kind (theme-well-base theme)))
                    (paint-side2-harness-emblem c (+ emblem-x er) emblem-cy er
                                                harness-kind emblem-fg)))))
            (multiple-value-bind (age-text age-w age-stale-p)
                (if (fboundp 'side2-cached-row-age-badge)
                    (funcall 'side2-cached-row-age-badge obj)
                    (values nil 0 nil))
              (let* ((show-age (and age-text (plusp age-w)
                                    (> (- (+ rx rw) text-x) (+ age-w 24))))
                     (label-clip-w (if show-age
                                       (max 0 (- (+ rx rw) text-x age-w 12))
                                       clip-w)))
                (with-widget-clip (c text-x y label-clip-w rh)
                  (let ((cell (first cells)))
                    (canvas-draw-text c (if (stringp cell) cell (princ-to-string cell))
                                      text-x text-y fg
                                      :font font)))
                (when show-age
                  (let* ((badge-x (- (+ rx rw) age-w 6))
                         (badge-y (+ y (max 1 (floor (- rh *side2-tree-age-cell-h*) 2))))
                         (badge-surface (if dot-selected-p :active :well))
                         (badge-fg (if age-stale-p
                                       (theme-semantic-fg theme :muted :surface badge-surface)
                                       (if selected fg (theme-well-fg theme)))))
                    (with-widget-clip (c badge-x y (+ age-w 4) rh)
                      (canvas-draw-text c age-text badge-x badge-y badge-fg
                                        :font *side2-tree-age-font*))))))))
        (call-next-method))))

;;; Cached 0-B steady-state hover tooltips for Side2 navigation tree rows

(defvar *side2-tree-tooltip-cache* (make-hash-table :test #'eq)
  "Generation-keyed cache mapping side2-nav-tree row objects to stable tooltip plists (0 B hover).")
(defvar *side2-tree-tooltip-gen* -1
  "SIDE2-MODEL-GENERATION for which *SIDE2-TREE-TOOLTIP-CACHE* is valid.")

(defun %build-side2-tree-row-tooltip (obj)
  "Build a Toolkit Tooltip plist for a side2-nav-tree row object OBJ, or NIL."
  (cond
    ((typep obj '(or side2-pane side2-terminal side2-agent side2-unread-entry))
     (let* ((term (cond ((typep obj 'side2-terminal) obj)
                        ((typep obj 'side2-pane) (side2-pane-terminal obj))
                        ((typep obj 'side2-agent) (side2-agent-terminal obj))
                        ((typep obj 'side2-unread-entry) (unread-entry-terminal obj))))
            (pane (cond ((typep obj 'side2-pane) obj)
                        ((typep obj 'side2-unread-entry) (unread-entry-pane obj))
                        (term (side2-terminal-pane term))))
            (tab (and pane (side2-pane-tab pane)))
            (space (and tab (side2-tab-space tab)))
            (daemon (and (typep (or term obj) 'side2-object)
                         (side2-object-daemon (or term obj))))
            (ep (and daemon (side2-daemon-endpoint daemon)))
            (name (or (and term (side2-terminal-display-name term))
                      (and (typep obj 'side2-agent) (side2-agent-name obj))
                      (and pane (side2-pane-name pane))
                      "shell"))
            (agent (and term (side2-terminal-agent term)))
            (status (cond ((and agent (side2-agent-question-pending-p agent)) "prompt waiting")
                          (agent (string-downcase (symbol-name (side2-agent-state agent))))
                          ((and term (side2-terminal-alive-p term)) "shell")
                          (term "exited")
                          (t nil)))
            (cwd (or (and pane (side2-pane-cwd pane))
                     (and space (side2-space-cwd space))))
            (loc (remove nil (list (and ep (endpoint-label ep))
                                   (and space (side2-space-name space))
                                   (and tab (not (equal (side2-tab-title tab) name))
                                        (side2-tab-title tab)))))
            (parts (remove nil (list (when loc (format nil "~{~A~^ / ~}" loc))
                                     status
                                     (when (and cwd (plusp (length cwd))) cwd)))))
       (list :title name
             :body (if parts (format nil "~{~A~^ · ~}" parts) "")
             :shortcut "Right-click: rename / delete · F2: rename")))
    ((typep obj 'side2-space)
     (let* ((daemon (side2-object-daemon obj))
            (ep (and daemon (side2-daemon-endpoint daemon)))
            (tabs (length (side2-space-tabs obj)))
            (cwd (side2-space-cwd obj))
            (parts (remove nil (list (and ep (endpoint-label ep))
                                     (format nil "~D tab~:P" tabs)
                                     (when (and cwd (plusp (length cwd))) cwd)))))
       (list :title (side2-space-name obj)
             :body (format nil "~{~A~^ · ~}" parts)
             :shortcut "Right-click: rename / delete · F2: rename")))
    ((typep obj 'side2-tab)
     (let* ((space (side2-tab-space obj))
            (daemon (side2-object-daemon obj))
            (ep (and daemon (side2-daemon-endpoint daemon)))
            (shells (length (side2-tab-panes obj)))
            (parts (remove nil (list (and ep (endpoint-label ep))
                                     (and space (side2-space-name space))
                                     (format nil "~D shell~:P" shells)))))
       (list :title (side2-tab-title obj)
             :body (format nil "~{~A~^ · ~}" parts)
             :shortcut "Right-click: rename / delete · F2: rename")))
    ((typep obj '(or side2-daemon side2-endpoint))
     (let* ((ep (if (typep obj 'side2-endpoint) obj (side2-daemon-endpoint obj)))
            (daemon (if (typep obj 'side2-daemon) obj (endpoint-daemon obj)))
            (title (if ep (endpoint-label ep) "Host"))
            (body (if daemon
                      (format nil "~D space~:P · ~D shell~:P"
                              (length (side2-daemon-spaces daemon))
                              (length (side2-daemon-terminals daemon)))
                      (if ep (link-text ep) ""))))
       (list :title title :body body)))
    (t nil)))

(defun side2-tree-row-tooltip (obj)
  "Return the cached Toolkit Tooltip plist for Side2 tree row object OBJ (0 B steady-state)."
  (when obj
    (let ((gen (side2-model-generation)))
      (unless (eql gen *side2-tree-tooltip-gen*)
        (clrhash *side2-tree-tooltip-cache*)
        (setf *side2-tree-tooltip-gen* gen))
      (multiple-value-bind (cached found) (gethash obj *side2-tree-tooltip-cache*)
        (if found
            cached
            (setf (gethash obj *side2-tree-tooltip-cache*)
                  (%build-side2-tree-row-tooltip obj)))))))

(defmethod ui-tooltip ((row generix.ui::data-row))
  (if (typep (generix.ui::row-owner row) 'side2-nav-tree)
      (side2-tree-row-tooltip (ui-object row))
      (call-next-method)))

;;; Right-click context menu on side2-nav-tree rows (Rename, Delete/Close, Detach, Copy CWD)

(defun %tree-row-menu-context (obj)
  "Resolve OBJ from a side2-nav-tree row into a plist describing rename/delete/detach/cwd targets, or NIL."
  (cond
    ((typep obj 'side2-unread-entry)
     (%tree-row-menu-context (or (unread-entry-pane obj) (unread-entry-terminal obj))))
    ((typep obj '(or side2-pane side2-terminal side2-agent))
     (let* ((term (cond ((typep obj 'side2-terminal) obj)
                        ((typep obj 'side2-pane) (side2-pane-terminal obj))
                        ((typep obj 'side2-agent) (side2-agent-terminal obj))))
            (pane (cond ((typep obj 'side2-pane) obj)
                        (term (side2-terminal-pane term))))
            (tab (and pane (side2-pane-tab pane)))
            (space (and tab (side2-tab-space tab)))
            (daemon (and (typep (or term obj) 'side2-object)
                         (side2-object-daemon (or term obj))))
            (ep (and daemon (side2-daemon-endpoint daemon)))
            (name (or (and term (side2-terminal-display-name term))
                      (and (typep obj 'side2-agent) (side2-agent-name obj))
                      (and pane (side2-pane-name pane))
                      "shell"))
            (cwd (or (and pane (side2-pane-cwd pane))
                     (and space (side2-space-cwd space)))))
       (when (or term pane)
         (list :kind :terminal
               :header (format nil "SHELL  ~A" (display-text name 32))
               :label name
               :rename-target (or term pane)
               :delete-kind :terminal
               :host ep :space space :tab tab :pane pane :terminal term
               :detach-fn (when (and term (fboundp 'detach-side2-terminal))
                            (lambda () (funcall 'detach-side2-terminal term)))
               :cwd cwd))))
    ((typep obj 'side2-tab)
     (let* ((space (side2-tab-space obj))
            (daemon (side2-object-daemon obj))
            (ep (and daemon (side2-daemon-endpoint daemon)))
            (name (or (side2-tab-title obj) "tab"))
            (cwd (and space (side2-space-cwd space))))
       (list :kind :tab
             :header (format nil "TAB  ~A" (display-text name 32))
             :label name
             :rename-target obj
             :delete-kind :tab
             :host ep :space space :tab obj
             :detach-fn (when (fboundp 'detach-side2-tab)
                          (lambda () (funcall 'detach-side2-tab obj)))
             :cwd cwd)))
    ((typep obj 'side2-space)
     (let* ((daemon (side2-object-daemon obj))
            (ep (and daemon (side2-daemon-endpoint daemon)))
            (name (or (side2-space-name obj) "space"))
            (cwd (side2-space-cwd obj)))
       (list :kind :space
             :header (format nil "SPACE  ~A" (display-text name 32))
             :label name
             :rename-target obj
             :delete-kind :space
             :host ep :space obj
             :detach-fn (when (fboundp 'detach-side2-space)
                          (lambda () (funcall 'detach-side2-space obj)))
             :cwd cwd)))
    (t nil)))

(defun side2-open-tree-row-menu (target object sx sy)
  "Open the compositor context menu for Side2 navigation tree OBJECT at screen (SX, SY),
providing Rename, Delete/Close, Detach, and Copy CWD actions."
  (let* ((app (%resolve-mc-app target))
         (ctx (%tree-row-menu-context object))
         (session (and (boundp 'generix.session:*active-session*)
                       generix.session:*active-session*)))
    (when (and app ctx session)
      (let* ((items nil)
             (rename-target (getf ctx :rename-target))
             (del-kind (getf ctx :delete-kind))
             (detach-fn (getf ctx :detach-fn))
             (cwd (getf ctx :cwd))
             (delete-label (case del-kind
                             (:space "Delete Space...")
                             (:tab "Close Tab...")
                             (otherwise "Close / Delete Shell..."))))
        (flet ((add (id kind label &key shortcut action (enabled-p t))
                 (push (make-instance 'generix.presentation-menu:presentation-menu-item
                                      :id id :kind kind :label label
                                      :shortcut shortcut :action action
                                      :enabled-p enabled-p)
                       items)))
          (add :side2-tree-header :header (getf ctx :header) :enabled-p nil)
          (when rename-target
            (add :side2-rename :command "Rename" :shortcut "F2"
                 :action (lambda () (side2-begin-rename-target app rename-target))))
          (when (and del-kind (fboundp 'side2-open-delete-dialog))
            (add :side2-delete :command delete-label :shortcut "Del"
                 :action (lambda ()
                           (funcall 'side2-open-delete-dialog
                                    app
                                    :kind del-kind
                                    :host (getf ctx :host)
                                    :space (getf ctx :space)
                                    :tab (getf ctx :tab)
                                    :pane (getf ctx :pane)
                                    :terminal (getf ctx :terminal)))))
          (when (or detach-fn (and (stringp cwd) (plusp (length cwd))))
            (add :side2-sep :separator "" :enabled-p nil))
          (when detach-fn
            (add :side2-detach :universal "Detach into Window"
                 :action detach-fn))
          (when (and (stringp cwd) (plusp (length cwd)))
            (add :side2-copy-cwd :universal "Copy CWD"
                 :action (lambda ()
                           (let* ((s (and (boundp 'generix.session:*active-session*)
                                          generix.session:*active-session*))
                                  (eng (and s (generix.session:session-engine s)))
                                  (be (and eng (generix.tier1:engine-backend eng))))
                             (when be
                               (generix.hal:backend-clipboard-set be cwd)))))))
        (generix.session:open-presentation-menu
         session sx sy (or rename-target object) (nth-value 0 (present-object object))
         :label (getf ctx :label)
         :actions (nreverse items))
        t))))

(defmethod ui-pointer-action ((row generix.ui::data-row) (button (eql 273)))
  (let ((table (generix.ui::row-owner row)))
    (if (and (typep table 'side2-nav-tree) (%tree-row-menu-context (ui-object row)))
        (values :context-menu "Rename / Delete / Detach")
        (call-next-method))))

(defmethod ui-handle-pointer :around ((row generix.ui::data-row) phase x y button mods)
  (let ((table (generix.ui::row-owner row)))
    (when (and (eq phase :press)
               (= button 273)
               (zerop (logand mods #x40))
               (typep table 'side2-nav-tree))
      (let* ((obj (ui-object row))
             (app (tree-owner-app table))
             (root (ui-root-of table))
             (win (and root (generix.ui::root-window root)))
             (entry (and win (generix.windows:window-entry win))))
        (when (and app (%tree-row-menu-context obj))
          (setf (ui-value table) obj)
          (ui-invalidate table)
          (let ((sx (if (and entry root)
                        (+ (generix.tier1:surface-entry-x entry)
                           (generix.ui::root-origin-x root) x)
                        x))
                (sy (if (and entry root)
                        (+ (generix.tier1:surface-entry-y entry)
                           (generix.ui::root-origin-y root) y)
                        y)))
            (when (side2-open-tree-row-menu app obj sx sy)
              (return-from ui-handle-pointer t)))))))
  (call-next-method))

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
          (when (and (= state 2)
                     (or (not (fboundp 'side2-app-may-claim-terminal-p))
                         (funcall 'side2-app-may-claim-terminal-p app terminal)))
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
      (setf *side2-tree-tooltip-gen* -1)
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
  ((target-terminal :initform nil :accessor rename-bar-target)
   (revision :initform nil :accessor rename-bar-revision)))

(defun current-rename-target (app bar)
  (let ((obj (rename-bar-target bar)))
    (if (and (ui-visible-p bar) (side2-object-current-p obj)
             (eql (rename-bar-revision bar)
                  (side2-daemon-workspace-rev (side2-object-daemon obj))))
        obj
        (progn (setf (layout-note app) "Workspace changed. Reopen Rename to verify the target.")
               nil))))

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
      (let ((term (current-rename-target app bar)))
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
                    (rename-bar-revision bar) (side2-daemon-workspace-rev (side2-object-daemon term))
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
                  ((eq result :committed)
                   (when bar (setf (ui-visible-p bar) nil))
                   (setf (layout-note app) problem)
                   (refresh app))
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

;;; ===========================================================================
;;; 6. "UNREAD" Section in Side2 Left-Hand Sidebar Column (0 B idle)
;;; ===========================================================================

(defmethod present-object ((obj side2-unread-section))
  (declare (ignore obj))
  (values 'side2-unread-section "Unread agents"))

(defmethod present-object ((obj side2-unread-entry))
  (let ((term (unread-entry-terminal obj)))
    (values 'side2-unread-entry
            (if term (format nil "Unread: ~A" (terminal-name term)) "Unread"))))

(defun %terminal-space-and-pane (terminal)
  "Return (VALUES pane tab space space-name) for TERMINAL."
  (let* ((pane (and terminal (side2-terminal-pane terminal)))
         (tab (and pane (side2-pane-tab pane)))
         (space (and tab (side2-tab-space tab)))
         (sp-name (if (and space (stringp (side2-space-name space)))
                      (side2-space-name space)
                      "")))
    (values pane tab space sp-name)))

(defun %intern-unread-entry (terminal)
  (multiple-value-bind (pane _tab _space sp-name) (%terminal-space-and-pane terminal)
    (declare (ignore _tab _space))
    (let ((entry (gethash terminal *unread-entry-cache*)))
      (if entry
          (progn
            (setf (unread-entry-pane entry) pane
                  (unread-entry-space-name entry) sp-name)
            entry)
          (setf (gethash terminal *unread-entry-cache*)
                (make-instance 'side2-unread-entry
                               :terminal terminal :pane pane :space-name sp-name))))))

(defun side2-unread-terminals ()
  "Return all live SIDE2-TERMINAL objects across live daemons whose status dot is :DONE-UNREAD."
  (side2-update-agent-unread-state)
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon)
          append (loop for term in (side2-daemon-terminals daemon)
                       when (eq :done-unread (side2-node-status-dot term))
                         collect term)))

(defun side2-unread-tree-rows ()
  "Return a 1-element list containing the top-level Unread branch row when any terminal is
:DONE-UNREAD, or NIL when all terminals are read."
  (let ((unread (side2-unread-terminals)))
    (when unread
      (let ((entries (mapcar #'%intern-unread-entry unread)))
        (list
         (list* *side2-unread-section*
                (format nil "Unread (~D)" (length unread))
                (loop for entry in entries
                      for term = (unread-entry-terminal entry)
                      for sp = (unread-entry-space-name entry)
                      collect (list entry
                                    (display-text
                                     (if (plusp (length sp))
                                         (format nil "~A  [~A]" (terminal-name term) sp)
                                         (terminal-name term))
                                     48)))))))))

(defun side2-refresh-tree-rows (app)
  "Rebuild APP's left tree rows immediately (e.g. right after viewing an unread terminal)."
  (let ((tree (and app (widget app :tree))))
    (when tree
      (let ((rows (tree-rows (compact-chrome-p app) (layout-bar-open-p app) (detach-scope app))))
        (expand-new-branches app tree rows)
        (unless (equal rows (ui-rows tree))
          (setf (ui-rows tree) rows))
        (ui-invalidate tree :layout t)))))

(defun side2-handle-unread-tree-pick (app object)
  "Handle clicking a SIDE2-UNREAD-SECTION or SIDE2-UNREAD-ENTRY row in the left tree.
Updates TERM-CHOICE, LAYOUT-TARGET (to the terminal/pane, never the unread wrapper),
and SELECTED-HOST, and returns T so PICK-TREE-ROW does not corrupt SCOPE-TARGET."
  (typecase object
    (side2-unread-section t)
    (side2-unread-entry
     (let ((term (unread-entry-terminal object)))
       (when term
         (let* ((pane (let ((p (side2-terminal-pane term)))
                        (and p (side2-object-current-p p) p)))
                (daemon (side2-object-daemon term))
                (ep (and daemon (side2-daemon-endpoint daemon))))
           (setf (term-choice app) term
                 (layout-target app) (or pane term)
                 (layout-note app) "")
           (when (and ep (member ep (known-hosts)))
             (setf (selected-host app) ep (host-note app) "")))
         (let ((tabs (widget app :tabs))
               (want-view (if (eq (term-view-mode app) :chat) :chat :terminal)))
           (setf (active-view app) want-view)
           (when (and tabs (not (eql (ui-selected-index tabs) *terminal-tab*)))
             (setf (ui-selected-index tabs) *terminal-tab*
                   (last-tab app) *terminal-tab*)))
         (show-terminal app term)
         (refresh-view-selector app)
         (refresh-terminal app)
         (refresh app)
         (if (eq (term-view-mode app) :chat)
             (focus-chat-input app)
             (focus-terminal app))))
     t)
    (t nil)))

;;; ===========================================================================
;;; 7. Fuzzy Finder Candidate Collection & Ranking
;;; ===========================================================================

(defun %finder-status-priority (dot)
  "Empty-query priority: :BLOCKED > :DONE-UNREAD > :WORKING > :IDLE > NIL."
  (case dot
    (:blocked 4)
    (:done-unread 3)
    (:working 2)
    (:idle 1)
    (otherwise 0)))

(defun %finder-status-word (dot)
  (case dot
    (:blocked "blocked")
    (:done-unread "unread")
    (:working "working")
    (:idle "idle")
    (otherwise "idle")))

(defun %finder-boundary-char-p (ch)
  (or (char= ch #\Space) (char= ch #\/) (char= ch #\-)
      (char= ch #\_) (char= ch #\#) (char= ch #\.) (char= ch #\:)))

(defun %fuzzy-score (query target)
  "Case-insensitive subsequence fuzzy score of QUERY against TARGET.
Returns an integer score or NIL if QUERY is not a subsequence of TARGET."
  (let* ((q (string-downcase (%trim-ws (or query ""))))
         (qlen (length q)))
    (when (zerop qlen)
      (return-from %fuzzy-score 0))
    (let* ((tstr (string-downcase (or target "")))
           (tlen (length tstr)))
      (when (> qlen tlen)
        (return-from %fuzzy-score nil))
      ;; Fast exact / prefix / substring bonuses
      (let ((sub-pos (search q tstr)))
        (when sub-pos
          (return-from %fuzzy-score
            (+ (if (zerop sub-pos) 1000 450)
               (if (and (plusp sub-pos) (%finder-boundary-char-p (char tstr (1- sub-pos)))) 120 0)
               (if (= qlen tlen) 250 0)
               (- (* sub-pos 3))
               (- (min 80 (- tlen qlen)))))))
      ;; General subsequence fuzzy match
      (let ((qi 0)
            (score 100)
            (prev-idx -2))
        (loop for ti from 0 below tlen
              while (< qi qlen) do
                (when (char= (char q qi) (char tstr ti))
                  (incf score 15)
                  (when (= ti (1+ prev-idx))
                    (incf score 25))
                  (when (or (zerop ti) (%finder-boundary-char-p (char tstr (1- ti))))
                    (incf score 40))
                  (when (>= prev-idx 0)
                    (decf score (min 20 (- ti prev-idx 1))))
                  (setf prev-idx ti)
                  (incf qi)))
        (when (= qi qlen)
          (- score (min 60 (- tlen qlen))))))))

(defun %finder-parse-query (raw-query explicit-filter)
  "Extract optional prefix filter (@ agent, $ shell, # tab, / space, : host) from RAW-QUERY.
Returns (VALUES EFFECTIVE-FILTER CLEAN-QUERY)."
  (let* ((trimmed (%trim-ws (or raw-query "")))
         (len (length trimmed)))
    (if (and (or (null explicit-filter) (eq explicit-filter :all))
             (plusp len))
        (let ((ch (char trimmed 0)))
          (case ch
            (#\@ (values :agent (%trim-ws (subseq trimmed 1))))
            (#\$ (values :shell (%trim-ws (subseq trimmed 1))))
            (#\# (values :tab   (%trim-ws (subseq trimmed 1))))
            (#\/ (values :space (%trim-ws (subseq trimmed 1))))
            (#\: (values :host  (%trim-ws (subseq trimmed 1))))
            (otherwise (values :all trimmed))))
        (values (or explicit-filter :all) trimmed))))

(defun %finder-split-tokens (q)
  "Split trimmed query Q into non-empty whitespace-delimited tokens."
  (let ((tokens nil)
        (start nil)
        (len (length q)))
    (dotimes (i len)
      (let ((ws (member (char q i) '(#\Space #\Tab))))
        (cond ((and (not ws) (null start)) (setf start i))
              ((and ws start)
               (push (subseq q start i) tokens)
               (setf start nil)))))
    (when start
      (push (subseq q start len) tokens))
    (nreverse tokens)))

(defun %finder-score-tokens (tokens weighted-fields combined)
  "Score all query TOKENS against WEIGHTED-FIELDS ((num-weight . target-string) ...)
and COMBINED fallback string. Every token must match; returns summed integer score or NIL."
  (let ((total 0))
    (dolist (tok tokens total)
      (let ((best nil))
        (dolist (wf weighted-fields)
          (let ((s (%fuzzy-score tok (cdr wf))))
            (when s
              (let ((weighted (floor (* s (car wf)) 2)))
                (when (or (null best) (> weighted best))
                  (setf best weighted))))))
        (unless best
          (let ((sc (%fuzzy-score tok combined)))
            (when sc (setf best sc))))
        (unless best
          (return-from %finder-score-tokens nil))
        (incf total best)))))

(defun %finder-kind-priority (kind)
  (case kind
    (:agent 5)
    (:shell 4)
    (:tab   3)
    (:space 2)
    (:host  1)
    (otherwise 0)))

(defun %finder-plural (n singular)
  (if (= n 1)
      (format nil "1 ~A" singular)
      (format nil "~D ~As" n singular)))

(defun side2-finder-candidates (&optional (query "") (filter :all))
  "Return ranked candidate plists for live Side2 agents, shells, tabs, spaces, and hosts matching QUERY.
Supports optional FILTER (:ALL :AGENT :SHELL :TAB :SPACE :HOST), query prefix shortcuts
(@ agents, $ shells, # tabs, / spaces, : hosts), and multi-token fuzzy search.
Empty QUERY ranks live terminals (:BLOCKED > :DONE-UNREAD > :WORKING > :IDLE) first,
followed by tabs, spaces, and fleet hosts."
  (side2-update-agent-unread-state)
  (multiple-value-bind (eff-filter q) (%finder-parse-query query filter)
    (let ((tokens (%finder-split-tokens q))
          (items nil)
          (ord 0))
      (labels ((want-kind-p (kind)
                 (or (eq eff-filter :all) (eq eff-filter kind)))
               (add-item (item)
                 (push item items)
                 (incf ord)))
        (dolist (daemon (side2-daemons))
          (when (side2-daemon-live-p daemon)
            (let* ((ep (side2-daemon-endpoint daemon))
                   (host (if ep (or (endpoint-name ep) (endpoint-label ep) "") ""))
                   (host-label (if (plusp (length host)) host "local"))
                   (d-spaces (side2-daemon-spaces daemon))
                   (d-terms (side2-daemon-terminals daemon)))
              ;; 1. Live terminals (Agents & Shells)
              (when (or (want-kind-p :agent) (want-kind-p :shell))
                (dolist (term d-terms)
                  (let* ((agent (side2-terminal-agent term))
                         (is-agent-p (not (null agent)))
                         (kind (if is-agent-p :agent :shell)))
                    (when (want-kind-p kind)
                      (multiple-value-bind (pane tab space space-name) (%terminal-space-and-pane term)
                        (declare (ignore pane))
                        (let* ((tab-title (if (and tab (stringp (side2-tab-title tab)))
                                              (side2-tab-title tab)
                                              ""))
                               (harness (if (and agent (stringp (side2-agent-harness agent))
                                                 (plusp (length (side2-agent-harness agent))))
                                            (side2-agent-harness agent)
                                            "shell"))
                               (badge (if is-agent-p
                                          (display-text (string-upcase harness) 7)
                                          "SHELL"))
                               (default-id (format nil "~A #~D" harness (side2-object-id term)))
                               (disp-name (terminal-name term))
                               (cwd (let ((pane (side2-terminal-pane term)))
                                      (if pane (side2-pane-cwd pane) "")))
                               (dot (side2-node-status-dot term))
                               (prio (%finder-status-priority dot))
                               (st-word (%finder-status-word dot))
                               (kind-words (if is-agent-p
                                               (format nil "agent ~A" harness)
                                               "shell terminal pty"))
                               (loc (cond ((and (plusp (length space-name)) (plusp (length tab-title)))
                                           (format nil "~A / ~A" space-name tab-title))
                                          ((plusp (length space-name)) space-name)
                                          ((plusp (length tab-title)) tab-title)
                                          (t host-label)))
                               (subtitle (display-text
                                          (format nil "~@[~A · ~]~A · ~A"
                                                  (when (plusp (length loc)) loc)
                                                  default-id
                                                  (string-upcase st-word))
                                          84))
                               (score
                                 (if (null tokens)
                                     (+ 10000 (* prio 1000))
                                     (%finder-score-tokens
                                      tokens
                                      (list (cons 6 disp-name)
                                            (cons 4 st-word)
                                            (cons 4 default-id)
                                            (cons 4 kind-words)
                                            (cons 3 space-name)
                                            (cons 3 tab-title)
                                            (cons 2 host-label)
                                            (cons 2 cwd))
                                      (format nil "~A ~A ~A ~A ~A ~A ~A ~A"
                                              disp-name default-id kind-words space-name
                                              tab-title host-label cwd st-word)))))
                          (when score
                            (add-item (list :kind kind
                                            :object term
                                            :terminal term
                                            :badge badge
                                            :name disp-name
                                            :subtitle subtitle
                                            :status dot
                                            :status-word st-word
                                            :priority prio
                                            :score score
                                            :order ord
                                            :space-name space-name
                                            :tab-title tab-title
                                            :harness harness
                                            :host-name host-label)))))))))
              ;; 2. Tabs & 3. Spaces
              (when (or (want-kind-p :tab) (want-kind-p :space))
                (dolist (space d-spaces)
                  (let* ((sname-raw (side2-space-name space))
                         (space-name (if (and (stringp sname-raw) (plusp (length sname-raw)))
                                         sname-raw
                                         (format nil "space #~D" (side2-object-id space))))
                         (s-tabs (side2-space-tabs space))
                         (s-terms (space-terminals space)))
                    (when (want-kind-p :tab)
                      (dolist (tab s-tabs)
                        (let* ((tname-raw (side2-tab-title tab))
                               (tab-title (if (and (stringp tname-raw) (plusp (length tname-raw)))
                                              tname-raw
                                              (format nil "tab #~D" (side2-object-id tab))))
                               (t-terms (tab-terminals tab))
                               (target-term (or (find-if #'side2-terminal-alive-p t-terms)
                                                (first t-terms)))
                               (dot (side2-node-status-dot tab))
                               (prio (%finder-status-priority dot))
                               (st-word (%finder-status-word dot))
                               (subtitle (display-text
                                          (format nil "~A · ~A · ~A"
                                                  space-name host-label
                                                  (%finder-plural (length t-terms) "shell"))
                                          84))
                               (score
                                 (if (null tokens)
                                     (+ 5000 (* prio 100))
                                     (%finder-score-tokens
                                      tokens
                                      (list (cons 6 tab-title)
                                            (cons 4 "tab")
                                            (cons 3 space-name)
                                            (cons 2 host-label)
                                            (cons 2 st-word))
                                      (format nil "tab ~A ~A ~A ~A"
                                              tab-title space-name host-label st-word)))))
                          (when score
                            (add-item (list :kind :tab
                                            :object tab
                                            :terminal target-term
                                            :tab tab
                                            :space space
                                            :badge "TAB"
                                            :name tab-title
                                            :subtitle subtitle
                                            :status dot
                                            :status-word st-word
                                            :priority prio
                                            :score score
                                            :order ord
                                            :space-name space-name
                                            :tab-title tab-title
                                            :host-name host-label))))))
                    (when (want-kind-p :space)
                      (let* ((target-term (or (find-if #'side2-terminal-alive-p s-terms)
                                              (first s-terms)))
                             (dot (side2-node-status-dot space))
                             (prio (%finder-status-priority dot))
                             (st-word (%finder-status-word dot))
                             (subtitle (display-text
                                        (format nil "~A · ~A · ~A"
                                                host-label
                                                (%finder-plural (length s-tabs) "tab")
                                                (%finder-plural (length s-terms) "session"))
                                        84))
                             (score
                               (if (null tokens)
                                   (+ 3000 (* prio 100))
                                   (%finder-score-tokens
                                    tokens
                                    (list (cons 6 space-name)
                                          (cons 4 "space")
                                          (cons 3 host-label)
                                          (cons 2 st-word))
                                    (format nil "space ~A ~A ~A"
                                            space-name host-label st-word)))))
                        (when score
                          (add-item (list :kind :space
                                          :object space
                                          :terminal target-term
                                          :space space
                                          :badge "SPACE"
                                          :name space-name
                                          :subtitle subtitle
                                          :status dot
                                          :status-word st-word
                                          :priority prio
                                          :score score
                                          :order ord
                                          :space-name space-name
                                          :host-name host-label))))))))
              ;; 4. Hosts / Fleet Daemons
              (when (want-kind-p :host)
                (let* ((target-term (or (find-if #'side2-terminal-alive-p d-terms)
                                        (first d-terms)))
                       (dot (side2-node-status-dot daemon))
                       (prio (%finder-status-priority dot))
                       (st-word (%finder-status-word dot))
                       (subtitle (display-text
                                  (format nil "Fleet host · ~A · ~A"
                                          (%finder-plural (length d-spaces) "space")
                                          (%finder-plural (length d-terms) "session"))
                                  84))
                       (score
                         (if (null tokens)
                             (+ 1000 (* prio 100))
                             (%finder-score-tokens
                              tokens
                              (list (cons 6 host-label)
                                    (cons 4 "host fleet daemon")
                                    (cons 2 st-word))
                              (format nil "host fleet ~A ~A" host-label st-word)))))
                  (when score
                    (add-item (list :kind :host
                                    :object daemon
                                    :terminal target-term
                                    :daemon daemon
                                    :badge "HOST"
                                    :name host-label
                                    :subtitle subtitle
                                    :status dot
                                    :status-word st-word
                                    :priority prio
                                    :score score
                                    :order ord
                                    :host-name host-label)))))))))
      (sort items
            (lambda (a b)
              (let ((sa (getf a :score)) (sb (getf b :score)))
                (cond ((/= sa sb) (> sa sb))
                      ((/= (getf a :priority) (getf b :priority))
                       (> (getf a :priority) (getf b :priority)))
                      ((/= (%finder-kind-priority (getf a :kind))
                           (%finder-kind-priority (getf b :kind)))
                       (> (%finder-kind-priority (getf a :kind))
                          (%finder-kind-priority (getf b :kind))))
                      (t (< (getf a :order) (getf b :order))))))))))

;;; ===========================================================================
;;; 8. Workbench Embedded Lifecycle & Ctrl+K Finder Shortcut
;;; ===========================================================================

(defmethod ui-handle-key ((view workbench-mission-control) kc ks mods state)
  (declare (ignore kc))
  (cond
    ((and (= state 1) (= (logand mods #x4d) 4) (member ks '(#x6b #x4b))
          (fboundp 'toggle-side2-finder))
     (funcall 'toggle-side2-finder (embedded-control view))
     t)
    ((and (= state 1) (= (logand mods #x4d) 5) (member ks '(#x51 #x71)))
     (toggle-prompt-sheet (embedded-control view))
     t)
    ((and (= state 1) (= (logand mods #x4d) 5) (member ks '(#x41 #x61))
          (fboundp 'toggle-side2-activity-overlay))
     (funcall 'toggle-side2-activity-overlay (embedded-control view))
     t)
    ((and (fboundp 'side2-handle-dialog-shortcut)
          (funcall 'side2-handle-dialog-shortcut (embedded-control view) ks mods state))
     t)))

(defmethod ui-layout :after ((view workbench-mission-control) x y w h)
  (when (and (ui-root-of view) (not (member view *mounted-controls*)))
    (let ((app (embedded-control view)))
      (unless *mounted-controls*
        (generix.session:register-session-poller :side2-view-cleanup 'prune-controls))
      (push view *mounted-controls*)
      (setf (closed-p app) nil (seen-generation app) -1))))

(defun retire-control (view)
  (let ((app (embedded-control view)))
    (close-reviewer app)
    (close-terminal app))
  (setf *mounted-controls* (delete view *mounted-controls*))
  (unless *mounted-controls*
    (generix.session:unregister-session-poller :side2-view-cleanup)))

(defun prune-controls (session)
  (dolist (view *mounted-controls*)
    (let* ((root (ui-root-of view)) (win (and root (generix.ui::root-window root)))
           (app (embedded-control view)) (until (term-switch-until app)))
      (cond ((or (null root) (and win (not (native-window-live-p win))))
             (retire-control view))
            ((and session until)
             ;; The normal wait includes the SIDE2 sockets. Cap the wait even
             ;; if an endpoint goes silent or disappears before the next poll.
             (let ((remaining (- until (cl-side2:monotonic-ms))))
               (when (<= remaining 0) (setf (term-switch-until app) nil))
               (generix.session:limit-session-wait session (max 0 remaining))))))))

(defun defer-workbench-terminal-paint-p (win)
  "Keep WIN dirty until its next useful terminal frame or the switch deadline."
  (dolist (view *mounted-controls*)
    (let ((app (embedded-control view)))
      (when (and (term-switch-until app)
                 (eq (ui-root-of view) (ui-app-root (native-window-app win)))
                 (generix.ui::eligible-p view (ui-root-of view))
                 (terminal-switch-pending-p app (cl-side2:monotonic-ms)))
        (return t)))))

(defmethod app-window-closing :before ((app ui-window-app) win)
  (declare (ignore win))
  (dolist (view *mounted-controls*)
    (when (eq (ui-root-of view) (ui-app-root app)) (retire-control view))))

(defun side2-workbench-poll ()
  "After the session drains Side2 events, synchronize the mounted Mission Control bodies."
  (when (fboundp 'side2-update-agent-unread-state)
    (funcall 'side2-update-agent-unread-state))
  (prune-controls nil)
  (dolist (view *mounted-controls*) (mission-control-sync (embedded-control view))))

(defun make-side2-workbench-view (&key on-pop-out (auto-claim-p t) (auto-connect-p t))
  "Return a mountable Mission Control body. ON-POP-OUT is a nullary callback.
When AUTO-CONNECT-P is true (default), ensures a default side2d connection first."
  (when auto-connect-p
    (ensure-side2-connection))
  (let ((app (make-instance 'mission-control-app :embedded t :on-pop-out on-pop-out
                                                 :auto-claim-p auto-claim-p)))
    (make-instance 'workbench-mission-control :app app :children (list (widget app :body)))))

;;; ===========================================================================
;;; 9. Lightweight Read-Only Marginalia Context API (0 B GC signature check)
;;; ===========================================================================

(declaim (inline %marginalia-mix-fixnum))
(defun %marginalia-mix-fixnum (acc val)
  (declare (type fixnum acc val))
  (logand most-positive-fixnum
          (logxor (the fixnum (logand most-positive-fixnum (* acc 31)))
                  (the fixnum (logand most-positive-fixnum val)))))

(defun %marginalia-obj-key (obj)
  "Cheap fixnum key for OBJ with 0 B allocation."
  (cond
    ((null obj) 0)
    ((typep obj 'side2-object)
     (let ((id (side2-object-id obj)))
       (if (typep id 'fixnum) id (sxhash id))))
    ((typep obj 'side2-daemon)
     (let ((id (side2-daemon-id obj)))
       (if (typep id 'fixnum) id (sxhash id))))
    (t (sxhash obj))))

(declaim (inline %marginalia-status-code))
(defun %marginalia-status-code (status)
  (case status
    (:working 1)
    (:blocked 2)
    (:idle 3)
    (:exited 4)
    (:alive 5)
    (:pty 6)
    (:connected 7)
    (:disconnected 8)
    (otherwise 0)))

(defun %marginalia-find-agent-0b (daemon session-id)
  "Locate the SIDE2-AGENT for SESSION-ID on DAEMON with 0 B allocation."
  (when daemon
    (dolist (ag (side2-daemon-agents daemon) nil)
      (when (eql (side2-object-id ag) session-id)
        (return ag)))))

(defun %marginalia-active-daemon-0b (sel-term lt sc sh)
  "Resolve the active SIDE2-DAEMON with 0 B allocation (never calls SIDE2-DAEMONS)."
  (or (and sel-term (side2-object-daemon sel-term))
      (and (typep lt 'side2-daemon) lt)
      (and (typep lt 'side2-object) (side2-object-daemon lt))
      (and (typep lt 'side2-endpoint) (endpoint-daemon lt))
      (and (typep sc 'side2-daemon) sc)
      (and (typep sc 'side2-object) (side2-object-daemon sc))
      (and (typep sc 'side2-endpoint) (endpoint-daemon sc))
      (and sh (endpoint-daemon sh))
      (dolist (ep generix.side2::*endpoints* nil)
        (let ((d (endpoint-daemon ep)))
          (when d (return d))))))

(defun %marginalia-mix-u64 (acc val)
  (declare (type fixnum acc))
  (%marginalia-mix-fixnum acc (if (integerp val) (logand most-positive-fixnum val) 0)))

(defun side2-marginalia-signature (app)
  "Return a fixnum signature for APP's current Side2 selection and structural state.
Strictly 0 B allocation and immune to PTY output churn (never hashes *MODEL-GENERATION*)."
  (if (not (typep app 'mission-control-app))
      0
      (let* ((tc (term-choice app))
             (tv (widget app :terminal-view))
             (tt (and tv (term-terminal tv)))
             (lt (layout-target app))
             (sc (scope-target app))
             (sp (selected-prompt app))
             (sh (selected-host app))
             (sel-term (or tc tt
                           (typecase lt
                             (side2-terminal lt)
                             (side2-pane (side2-pane-terminal lt)))))
             (daemon (%marginalia-active-daemon-0b sel-term lt sc sh))
             (sel-agent (cond
                          ((and (typep lt 'side2-agent)
                                (or (null sel-term)
                                    (eql (side2-object-id lt) (side2-object-id sel-term))))
                           lt)
                          ((and sel-term daemon)
                           (%marginalia-find-agent-0b daemon (side2-object-id sel-term)))
                          (t nil)))
             (sel-status-code (%marginalia-status-code (side2-session-display-state sel-agent)))
             (flags (+ (if (eq (term-view-mode app) :chat) 1 0)
                       (if (term-focused-p app) 2 0)
                       (if (and sel-term (side2-terminal-alive-p sel-term)) 4 0)
                       (if (and sel-term (side2-terminal-attention-p sel-term)) 8 0)
                       (if (and sel-term (side2-terminal-unread-p sel-term)) 16 0)
                       (if (and daemon (side2-daemon-live-p daemon)) 32 0)))
             (view-tag (case (active-view app)
                         (:agents 1) (:status 2) (:prompts 3)
                         (:reviewer 4) (:terminal 5) (:chat 6)
                         (otherwise 0)))
             (h 17))
        (declare (type fixnum sel-status-code flags view-tag h))
        (setf h (%marginalia-mix-fixnum h (%marginalia-obj-key tc)))
        (setf h (%marginalia-mix-fixnum h (%marginalia-obj-key tt)))
        (setf h (%marginalia-mix-fixnum h (%marginalia-obj-key lt)))
        (setf h (%marginalia-mix-fixnum h (%marginalia-obj-key sc)))
        (setf h (%marginalia-mix-fixnum h (%marginalia-obj-key sp)))
        (setf h (%marginalia-mix-fixnum h (%marginalia-obj-key sh)))
        (setf h (%marginalia-mix-fixnum h (%marginalia-obj-key daemon)))
        (setf h (%marginalia-mix-fixnum h (+ (ash view-tag 10) (ash sel-status-code 6) flags)))
        (when daemon
          (setf h (%marginalia-mix-u64 h (side2-daemon-workspace-rev daemon)))
          (setf h (%marginalia-mix-u64 h (side2-daemon-active-space-id daemon)))
          (let ((tcount 0) (acount 0))
            (declare (type fixnum tcount acount))
            (dolist (tm (side2-daemon-terminals daemon))
              (incf tcount)
              (let ((tb (+ (if (side2-terminal-alive-p tm) 1 0)
                           (if (side2-terminal-attention-p tm) 2 0)
                           (if (side2-terminal-unread-p tm) 4 0))))
                (declare (type fixnum tb))
                (setf h (%marginalia-mix-fixnum h (%marginalia-obj-key tm)))
                (setf h (%marginalia-mix-fixnum h tb))))
            (dolist (ag (side2-daemon-agents daemon))
              (incf acount)
              (setf h (%marginalia-mix-fixnum h (%marginalia-obj-key ag)))
              (setf h (%marginalia-mix-fixnum h (%marginalia-status-code (side2-session-display-state ag)))))
            (setf h (%marginalia-mix-fixnum h (+ (ash tcount 8) acount)))))
        h)))

(defun %side2-effective-status-kw (agent terminal &optional daemon)
  "Resolve a crisp status keyword for Marginalia (never :UNKNOWN or NIL)."
  (let ((astate (side2-session-display-state (or agent terminal))))
    (cond
      ((and astate (not (eq astate :unknown))) astate)
      ((and terminal (side2-terminal-alive-p terminal))
       (if agent :alive :pty))
      (terminal :exited)
      ((and daemon (side2-daemon-live-p daemon)) :connected)
      (daemon :disconnected)
      (t :idle))))

(defun %side2-terminal-status-kw (terminal)
  (%side2-effective-status-kw (and terminal (side2-terminal-agent terminal)) terminal))

(defun %side2-terminal-label-str (terminal)
  (or (and (fboundp 'side2-terminal-display-name)
           (funcall 'side2-terminal-display-name terminal))
      (terminal-name terminal)))

(defun side2-current-marginalia-context (app)
  "Return a compact read-only plist describing APP's selected Side2 session, or NIL.
Only call when (SIDE2-MARGINALIA-SIGNATURE APP) has changed."
  (when (typep app 'mission-control-app)
    (let* ((tv (widget app :terminal-view))
           (lt (layout-target app))
           (sc (scope-target app))
           (term (or (term-choice app)
                     (and tv (term-terminal tv))
                     (typecase lt
                       (side2-terminal lt)
                       (side2-agent (side2-agent-terminal lt))
                       (side2-pane (side2-pane-terminal lt)))))
           (agent (or (and term (side2-terminal-agent term))
                      (and (typep lt 'side2-agent) lt)))
           (pane (or (and term (side2-terminal-pane term))
                     (and (typep lt 'side2-pane) lt)))
           (tab (or (and pane (side2-pane-tab pane))
                    (and (typep lt 'side2-tab) lt)
                    (and (typep sc 'side2-tab) sc)))
           (space (or (and tab (side2-tab-space tab))
                      (and (typep lt 'side2-space) lt)
                      (and (typep sc 'side2-space) sc)))
           (daemon (or (and term (side2-object-daemon term))
                       (and space (side2-object-daemon space))
                       (and tab (side2-object-daemon tab))
                       (and agent (side2-object-daemon agent))
                       (and (typep lt 'side2-daemon) lt)
                       (and (typep sc 'side2-daemon) sc)
                       (and (typep lt 'side2-endpoint) (endpoint-daemon lt))
                       (and (typep sc 'side2-endpoint) (endpoint-daemon sc))
                       (let ((ep (selected-host app)))
                         (and ep (endpoint-daemon ep)))
                       (first (side2-daemons)))))
      (when (and (null space) daemon)
        (setf space (or (side2-daemon-active-space daemon)
                        (first (side2-daemon-spaces daemon)))))
      (when (and (null tab) space)
        (setf tab (or (side2-space-active-tab space)
                      (first (side2-space-tabs space)))))
      (when (and (null term) tab)
        (let ((ap (or (side2-tab-active-pane tab) (first (side2-tab-panes tab)))))
          (when ap
            (setf pane (or pane ap)
                  term (side2-pane-terminal ap)
                  agent (or agent (and term (side2-terminal-agent term)))))))
      (let* ((ep (or (and daemon (side2-daemon-endpoint daemon))
                     (selected-host app)))
             (host (if ep (or (endpoint-name ep) (endpoint-label ep) "") ""))
             (agent-name (cond
                           (term (%side2-terminal-label-str term))
                           (agent (or (side2-agent-name agent) ""))
                           (pane (or (side2-pane-label pane) ""))
                           (t "")))
             (space-name (if space (or (side2-space-name space) "") ""))
             (tab-name (if tab (or (side2-tab-title tab) "") ""))
             (cwd (cond
                    ((and pane (stringp (side2-pane-cwd pane))
                          (plusp (length (side2-pane-cwd pane))))
                     (side2-pane-cwd pane))
                    ((and space (stringp (side2-space-cwd space))
                          (plusp (length (side2-space-cwd space))))
                     (side2-space-cwd space))
                    (t "")))
             (status (%side2-effective-status-kw agent term daemon))
             (raw-siblings (or (and space (space-terminals space))
                               (and daemon (side2-daemon-terminals daemon))))
             (siblings (loop for st in raw-siblings
                             unless (eq st term)
                               collect (list (%side2-terminal-label-str st)
                                             (side2-object-id st)
                                             (%side2-terminal-status-kw st)))))
        (list :signature (side2-marginalia-signature app)
              :agent-name agent-name
              :space-name space-name
              :cwd cwd
              :status status
              :tab-name tab-name
              :host host
              :siblings siblings
              :terminal term
              :agent agent
              :space space
              :view-mode (term-view-mode app))))))

(defun side2-focus-terminal-by-id (app terminal-id)
  "Focus the Side2 terminal with TERMINAL-ID inside APP (switching to Terminal/Chat view)."
  (when (typep app 'mission-control-app)
    (let ((target (block found
                    (dolist (daemon (side2-daemons))
                      (dolist (tm (side2-daemon-terminals daemon))
                        (when (equal (side2-object-id tm) terminal-id)
                          (return-from found tm)))))))
      (when target
        (setf (term-choice app) target)
        (let ((tabs (widget app :tabs))
              (want-view (if (eq (term-view-mode app) :chat) :chat :terminal)))
          (setf (active-view app) want-view)
          (when (and tabs (not (eql (ui-selected-index tabs) *terminal-tab*)))
            (setf (ui-selected-index tabs) *terminal-tab*
                  (last-tab app) *terminal-tab*)))
        (refresh-view-selector app)
        (refresh-terminal app)
        (if (eq (term-view-mode app) :chat)
            (focus-chat-input app)
            (focus-terminal app))
        t))))

;;; ===========================================================================
;;; 10. Unified Space, Tab & Terminal Rename UI
;;; ===========================================================================

(defun side2-rename-object (object new-name &key continuation)
  "Rename OBJECT (SIDE2-SPACE via SpaceUpdate, SIDE2-TAB via TabUpdate :title,
SIDE2-PANE or SIDE2-TERMINAL via TerminalRename / local fallback).
Returns true if a rename was applied/queued, else NIL and a reason."
  (let ((trimmed (%trim-ws (or new-name ""))))
    (typecase object
      (side2-space
       (if (zerop (length trimmed))
           (values nil "Space name cannot be empty")
           (side2-rename-space object trimmed continuation)))
      (side2-tab
       (cond ((zerop (length trimmed))
              (values nil "Tab title cannot be empty"))
             ((not (side2-tab-editable-p object))
              (values nil "Tab layout cannot be edited"))
             (t (side2-update-tab-layout object (side2-tab-layout object)
                                         :title trimmed :continuation continuation))))
      (side2-pane
       (let ((term (side2-pane-terminal object)))
         (if term
             (side2-rename-terminal term new-name :continuation continuation)
             (let ((tab (side2-pane-tab object)))
               (if tab
                   (side2-rename-object tab new-name :continuation continuation)
                   (values nil "Pane has no terminal or tab to rename"))))))
      (side2-terminal
       (side2-rename-terminal object new-name :continuation continuation)
       t)
      (t (values nil "Select a Space, Tab, or Terminal to rename")))))

(defun %live-terminal-p (term)
  "True when TERM is a SIDE2-TERMINAL still tracked by its live daemon."
  (and (typep term 'side2-terminal)
       (let ((d (side2-object-daemon term)))
         (and d (side2-daemon-live-p d)
              (not (null (member term (side2-daemon-terminals d) :test #'eq)))))))

(defun %viewed-terminal-context-for-app (app)
  "Resolve (VALUES endpoint daemon space tab pane terminal) for the terminal
currently displayed on screen in APP (`term-terminal` / `term-choice`),
even when selected via Unread (N) or when `layout-target` points elsewhere."
  (when app
    (let* ((tv (widget app :terminal-view))
           (tv-term (and tv (term-terminal tv)))
           (choice (term-choice app))
           (term (cond ((%live-terminal-p tv-term) tv-term)
                       ((%live-terminal-p choice) choice)
                       (t nil))))
      (when term
        (let* ((daemon (side2-object-daemon term))
               (ep (and daemon (side2-daemon-endpoint daemon)))
               (pane (let ((p (side2-terminal-pane term)))
                       (and p (side2-object-current-p p) p)))
               (tab (let ((tb (and pane (side2-pane-tab pane))))
                      (and tb (side2-object-current-p tb) tb)))
               (space (let ((sp (and tab (side2-tab-space tab))))
                        (and sp (side2-object-current-p sp) sp))))
          (values ep daemon space tab pane term))))))

(defun %resolve-rename-target (app &optional explicit)
  "Resolve the rename target for F2 quick-rename:
EXPLICIT if provided, else the currently viewed shell/agent (`term-terminal` / `term-choice`),
falling back to `layout-target` only when no live terminal is currently viewed."
  (or (and (typep explicit '(or side2-space side2-tab side2-pane side2-terminal)) explicit)
      (nth-value 5 (%viewed-terminal-context-for-app app))
      (let ((lt (layout-target app)))
        (when (and (typep lt '(or side2-space side2-tab side2-pane side2-terminal))
                   (side2-object-current-p lt))
          lt))))

(defun %rename-target-kind-label (object)
  (typecase object
    (side2-space "RENAME SPACE:")
    (side2-tab "RENAME TAB:")
    (side2-pane (if (side2-pane-terminal object) "RENAME SHELL:" "RENAME TAB:"))
    (side2-terminal "RENAME SHELL:")
    (t "RENAME:")))

(defun %rename-target-breadcrumb (object)
  "Return a concise ASCII `<host> / <space> / <tab>` breadcrumb for OBJECT."
  (let* ((daemon (and (typep object 'side2-object) (side2-object-daemon object)))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (host (if ep
                   (or (and (stringp (endpoint-name ep)) (plusp (length (endpoint-name ep)))
                            (endpoint-name ep))
                       (endpoint-label ep)
                       "local")
                   "local")))
    (typecase object
      (side2-space host)
      (side2-tab
       (let ((sp (side2-tab-space object)))
         (if sp (format nil "~A / ~A" host (side2-space-name sp)) host)))
      (side2-pane
       (let* ((tb (side2-pane-tab object))
              (sp (and tb (side2-tab-space tb))))
         (cond ((and sp tb) (format nil "~A / ~A / ~A" host (side2-space-name sp) (side2-tab-title tb)))
               (tb (format nil "~A / ~A" host (side2-tab-title tb)))
               (t host))))
      (side2-terminal
       (let* ((p (side2-terminal-pane object))
              (tb (and p (side2-pane-tab p)))
              (sp (and tb (side2-tab-space tb))))
         (cond ((and sp tb) (format nil "~A / ~A / ~A" host (side2-space-name sp) (side2-tab-title tb)))
               (tb (format nil "~A / ~A" host (side2-tab-title tb)))
               (t host))))
      (t host))))

(defun %rename-target-current-name (object)
  (typecase object
    (side2-space (or (side2-space-name object) ""))
    (side2-tab (or (side2-tab-title object) ""))
    (side2-pane
     (let ((term (side2-pane-terminal object)))
       (if term
           (or (side2-terminal-custom-name term) (terminal-name term) "")
           (let ((tab (side2-pane-tab object)))
             (if tab (or (side2-tab-title tab) "") "")))))
    (side2-terminal (or (side2-terminal-custom-name object) (terminal-name object) ""))
    (t "")))

(defun side2-cancel-rename-target (target &key (focus t))
  "Hide the unified Space/Tab/Terminal inline rename bar without saving."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((bar (widget app :target-rename-bar)))
        (when (and bar (ui-visible-p bar))
          (setf (rename-bar-target bar) nil
                (ui-visible-p bar) nil)
          (let* ((body (widget app :body))
                 (root (or (and body (ui-root-of body)) (ui-app-root app))))
            (when root
              (ui-repair-root root)
              (ui-invalidate root :layout t)))
          (when focus (%refocus-after-rename app))
          t)))))

(defun side2-commit-rename-target (target)
  "Commit the unified inline rename bar to its target Space, Tab, or Terminal."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((bar (widget app :target-rename-bar))
            (input (widget app :target-rename-input)))
        (when (and bar input)
          (let ((obj (current-rename-target app bar))
                (new-val (ui-value input)))
            (setf (rename-bar-target bar) nil
                  (ui-visible-p bar) nil)
            (when obj
              (multiple-value-bind (ok problem)
                  (side2-rename-object
                   obj new-val
                   :continuation
                   (lambda (result err)
                     (declare (ignore result))
                     (unless (closed-p app)
                       (when (and (stringp err) (plusp (length err)))
                         (setf (layout-note app) (format nil "RENAME: ~A" err)))
                       (refresh app))))
                (unless ok
                  (when (and (stringp problem) (plusp (length problem)))
                    (setf (layout-note app) (format nil "RENAME: ~A" problem))))))
            (refresh app)
            (let* ((body (widget app :body))
                   (root (or (and body (ui-root-of body)) (ui-app-root app))))
              (when root
                (ui-repair-root root)
                (ui-invalidate root :layout t)))
            (%refocus-after-rename app)
            obj))))))

(defun build-target-rename-bar (app)
  "Build the hidden inline F2 quick-rename bar mounted in :MAIN-COL with breadcrumb context."
  (let* ((lbl (control app 'ui-label :target-rename-label :text "RENAME SHELL:" :font :ui-bold))
         (crumb (control app 'ui-badge :target-rename-breadcrumb :text ""))
         (input (control app 'side2-rename-input :target-rename-input :weight 1
                         :action (lambda (node) (declare (ignore node))
                                   (side2-commit-rename-target app))
                         :on-cancel (lambda () (side2-cancel-rename-target app :focus t))))
         (save-btn (control app 'ui-button :target-rename-save :label "SAVE" :primary t
                            :action (lambda (node) (declare (ignore node))
                                      (side2-commit-rename-target app))))
         (cancel-btn (control app 'ui-button :target-rename-cancel :label "CANCEL"
                              :action (lambda (node) (declare (ignore node))
                                        (side2-cancel-rename-target app :focus t)))))
    (control app 'side2-rename-bar :target-rename-bar :visible-p nil :padding 3 :gap 4
             :children (list lbl crumb input save-btn cancel-btn))))

(defun %ensure-target-rename-bar (app)
  (or (widget app :target-rename-bar)
      (let ((main-col (widget app :main-col)))
        (when main-col
          (let* ((bar (build-target-rename-bar app))
                 (kids (ui-children main-col))
                 (tabs-pos (position :tabs kids :key #'ui-id)))
            (ui-rebuild-children
             main-col
             (if tabs-pos
                 (append (subseq kids 0 tabs-pos) (list bar) (nthcdr tabs-pos kids))
                 (cons bar kids)))
            bar)))))

(defun side2-begin-rename-target (target &optional object)
  "Open the lightweight F2 inline rename bar for OBJECT, or TARGET's currently viewed
shell/agent (resolved from screen display, not stale layout-target), falling back
to layout-target when no terminal is viewed. Displays a `<host> / <space> / <tab>` breadcrumb."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((obj (%resolve-rename-target app object)))
        (when obj
          (when (fboundp '%close-other-side2-overlays)
            (funcall '%close-other-side2-overlays app :except :rename))
          (let* ((bar (%ensure-target-rename-bar app))
                 (lbl (widget app :target-rename-label))
                 (crumb (widget app :target-rename-breadcrumb))
                 (input (widget app :target-rename-input))
                 (initial (%rename-target-current-name obj)))
            (when (and bar input)
              (when lbl (set-text lbl (%rename-target-kind-label obj)))
              (when crumb (set-text crumb (display-text (%rename-target-breadcrumb obj) 48)))
              (setf (rename-bar-target bar) obj
                    (rename-bar-revision bar) (side2-daemon-workspace-rev (side2-object-daemon obj))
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
              obj)))))))

;;; ===========================================================================
;;; 11. FleetMesh-Preferred Hosts Bar (delegated from side2-ui.lisp)
;;; ===========================================================================

(defun %host-state-ext (endpoint)
  "Values: concise state word (including MESH / RTT when known) and LED color."
  (let ((link (endpoint-state endpoint))
        (rtt (endpoint-rtt-ms endpoint)))
    (if (typep endpoint 'side2-fleet-endpoint)
        (let ((pstate (endpoint-fleet-peer-state endpoint)))
          (cond ((eq link :closed) (values "OFF" *led-off*))
                ((eq link :connected)
                 (if (endpoint-synced-p endpoint)
                     (values (if (plusp rtt) (format nil "MESH ~Dms" rtt) "MESH") *led-on*)
                     (values "SYNCING" *led-busy*)))
                ((eq link :version-mismatch) (values "MISMATCH" *led-fault*))
                ((eq link :unavailable) (values "UNAVAILABLE" *led-fault*))
                ((or (eq link :connecting) (member pstate '(:connecting :reconnecting)))
                 (values "MESH CONN" *led-busy*))
                (t (values "MESH DOWN" *led-fault*))))
        (let ((tunnel (and (managed-host-p endpoint) (endpoint-tunnel-state endpoint))))
          (cond ((eq link :closed) (values "OFF" *led-off*))
                ((eq tunnel :failed) (values "NO TUNNEL" *led-fault*))
                ((eq link :connected)
                 (if (endpoint-synced-p endpoint)
                     (values (if (plusp rtt) (format nil "LIVE ~Dms" rtt) "LIVE") *led-on*)
                     (values "SYNCING" *led-busy*)))
                ((eq link :version-mismatch) (values "MISMATCH" *led-fault*))
                ((eq link :unavailable) (values "UNAVAILABLE" *led-fault*))
                ((eq tunnel :starting) (values "DIALLING" *led-busy*))
                ((eq link :connecting) (values "CONNECTING" *led-busy*))
                (t (values "DOWN" *led-fault*)))))))

(defun %host-detail-ext (endpoint)
  "One line on ENDPOINT for the Hosts bar's status field, including FleetMesh & RTT."
  (let ((rtt (endpoint-rtt-ms endpoint)))
    (if (typep endpoint 'side2-fleet-endpoint)
        (display-text
         (format nil "~A: ~A  mesh ~(~A~)~@[  ~Dms~]~@[  ~A~]"
                 (endpoint-label endpoint) (link-text endpoint)
                 (endpoint-fleet-peer-state endpoint)
                 (and (plusp rtt) rtt)
                 (cond ((plusp (length (endpoint-fleet-peer-error endpoint)))
                        (endpoint-fleet-peer-error endpoint))
                       ((plusp (length (endpoint-message endpoint)))
                        (endpoint-message endpoint))))
         110)
        (display-text
         (format nil "~A: ~A~@[  ~A~]~@[  ~Dms~]~@[  ~A~]"
                 (endpoint-label endpoint) (link-text endpoint)
                 (and (managed-host-p endpoint)
                      (format nil "tunnel ~(~A~)" (endpoint-tunnel-state endpoint)))
                 (and (plusp rtt) rtt)
                 (cond ((and (managed-host-p endpoint)
                             (plusp (length (endpoint-tunnel-message endpoint))))
                        (endpoint-tunnel-message endpoint))
                       ((plusp (length (endpoint-message endpoint)))
                        (endpoint-message endpoint))))
         110))))

(defun %fleet-peer-id-from-host (host)
  "Extract a clean FleetMesh peer id from HOST (e.g. \"dev@chungus2\" -> \"chungus2\")."
  (let ((at (position #\@ host)))
    (if (and at (< (1+ at) (length host)))
        (subseq host (1+ at))
        host)))

(defun %add-host-ext (app)
  "Add a remote host: prefers local side2d's daemon-owned FleetMesh (FleetPeerUpsert)
whenever WireCapFleetMesh is advertised, falling back to legacy ssh -L tunnels otherwise."
  (let* ((input (widget app :host-name))
         (name (string-trim '(#\Space #\Tab) (ui-value input))))
    (cond
      ((zerop (length name))
       (setf (host-note app) "Type a host name ssh knows, then press + ADD HOST."))
      ((not (valid-ssh-host-p name))
       (setf (host-note app) (format nil "~A: that is not a host name ssh accepts" name)))
      (t
       (let ((primary (side2-primary-fleet-endpoint)))
         (if primary
             (let ((peer-id (%fleet-peer-id-from-host name)))
               (setf (ui-value input) ""
                     (host-note app) (format nil "Adding FleetMesh peer ~A..." name))
               (ui-invalidate input)
               (side2-upsert-fleet-peer
                peer-id name :label name :auto-connect t :endpoint primary
                :continuation
                (lambda (ev)
                  (unless (closed-p app)
                    (if (eq (getf ev :kind) :ack)
                        (let ((ep (side2-find-endpoint name)))
                          (when ep (setf (selected-host app) ep))
                          (setf (host-note app) ""))
                        (setf (host-note app)
                              (format nil "~A: ~A" name
                                      (or (getf ev :message) "FleetPeerUpsert failed"))))
                    (refresh app)))))
             (multiple-value-bind (endpoint problem) (side2-connect-remote-host name)
               (cond (endpoint
                      (setf (selected-host app) endpoint (host-note app) "" (ui-value input) "")
                      (ui-invalidate input))
                     (t (setf (host-note app) (format nil "~A: ~A" name problem)))))))))
    (refresh app)))

(defun %reconnect-host-ext (app)
  (let ((host (selected-host app)))
    (when host
      (setf (host-note app) "")
      (cond ((typep host 'side2-fleet-endpoint)
             (invoke-command 'reconnect-side2-host host))
            ((managed-host-p host) (invoke-command 'reconnect-side2-host host))
            ((eq (endpoint-state host) :closed) (side2-connect :endpoint host))
            (t (invoke-command 'side2-reconnect host)))
      (refresh app))))

(defun %disconnect-host-ext (app)
  (let ((host (selected-host app)))
    (when host
      (setf (host-note app) "")
      (cond ((typep host 'side2-fleet-endpoint)
             (invoke-command 'disconnect-side2-host host))
            ((not (typep host 'side2-forwarded-endpoint)) (side2-disconnect host))
            ((and (managed-host-p host) (eq (endpoint-state host) :closed))
             (side2-forget-remote-host host))
            (t (invoke-command 'disconnect-side2-host host)))
      (refresh app))))
