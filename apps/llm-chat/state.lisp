;;;; Generix LLM Studio — <think> & fenced code-block parsers, atomic persistent
;;;; conversation store (~/.local/share/generix/chats/), branching/forking,
;;;; SilverBullet Markdown clipping, and cross-app Generix splicing hooks.

(in-package #:generix.llm-chat)

;;; ---------------------------------------------------------------------------
;;; 1. Pure-Lisp <think>...</think> Splitter & Fenced Code-Block Parser
;;; ---------------------------------------------------------------------------

(defun split-thinking-text (text)
  "Split RAW TEXT containing optional <think>...</think> blocks into
(VALUES VISIBLE-CONTENT THINKING-TEXT)."
  (let ((s (or text "")))
    (unless (search "<think>" s)
      (return-from split-thinking-text (values s "")))
    (let ((visible (make-string-output-stream))
          (thinking (make-string-output-stream))
          (len (length s))
          (pos 0))
      (loop while (< pos len) do
        (let ((open (search "<think>" s :start2 pos)))
          (if (null open)
              (progn
                (write-string s visible :start pos :end len)
                (setf pos len))
              (progn
                (when (> open pos)
                  (write-string s visible :start pos :end open))
                (let* ((t-start (+ open 7))
                       (close (search "</think>" s :start2 t-start)))
                  (if close
                      (progn
                        (when (> (length (get-output-stream-string (make-string-output-stream))) 0) nil)
                        (write-string s thinking :start t-start :end close)
                        (write-char #\Newline thinking)
                        (setf pos (+ close 8)))
                      (progn
                        (write-string s thinking :start t-start :end len)
                        (setf pos len))))))))
      (values (string-trim '(#\Newline #\Return) (get-output-stream-string visible))
              (string-trim '(#\Newline #\Return #\Space #\Tab) (get-output-stream-string thinking))))))

(defun parse-code-blocks (text)
  "Parse Markdown fenced code blocks (```lang ... ```) from TEXT.
Returns a list of (LANG CODE) two-element lists in source order."
  (let ((s (or text ""))
        (blocks nil)
        (in-fence nil)
        (fence-lang "")
        (buf nil))
    (dolist (raw-line (uiop:split-string s :separator '(#\Newline)))
      (let* ((line (string-right-trim '(#\Return) raw-line))
             (trimmed (string-left-trim '(#\Space #\Tab) line)))
        (cond
          ((and (not in-fence)
                (>= (length trimmed) 3)
                (string= "```" trimmed :end2 3))
           (setf in-fence t
                 fence-lang (string-trim '(#\Space #\Tab) (subseq trimmed 3))
                 buf (make-string-output-stream)))
          ((and in-fence
                (>= (length trimmed) 3)
                (string= "```" trimmed :end2 3))
           (let ((code (string-right-trim '(#\Newline) (get-output-stream-string buf))))
             (push (list fence-lang code) blocks))
           (setf in-fence nil fence-lang "" buf nil))
          (in-fence
           (write-string line buf)
           (write-char #\Newline buf)))))
    (when (and in-fence buf)
      (let ((code (string-right-trim '(#\Newline) (get-output-stream-string buf))))
        (push (list fence-lang code) blocks)))
    (nreverse blocks)))

(defun extract-message-code-blocks (message)
  "Return a list of LLM-CODE-BLOCK presentation instances for MESSAGE."
  (let ((pairs (or (message-code-blocks message)
                   (parse-code-blocks (message-content message)))))
    (loop for pair in pairs
          when (and (consp pair) (stringp (second pair)))
            collect (make-llm-code-block
                     :lang (or (first pair) "")
                     :code (second pair)
                     :message-id (message-id message)))))

;;; ---------------------------------------------------------------------------
;;; 2. Atomic Persistent Conversation Store (~/.local/share/generix/chats/)
;;; ---------------------------------------------------------------------------

(defvar *llm-chats-directory* nil
  "Optional override directory for persistent LLM Studio conversations.
Defaults to ~/.local/share/generix/chats/.")

(defun resolve-llm-chats-directory ()
  "Return the directory pathname for saved LLM Studio conversations."
  (uiop:ensure-directory-pathname
   (or *llm-chats-directory*
       (merge-pathnames ".local/share/generix/chats/" (user-homedir-pathname)))))

(defun %safe-chat-filename (id)
  "Sanitize conversation ID into a safe basename containing only [A-Za-z0-9_-]."
  (let ((raw (if (stringp id) id (princ-to-string (or id "chat")))))
    (let ((clean (with-output-to-string (out)
                   (loop for ch across raw do
                     (if (or (and (char<= #\a ch) (char<= ch #\z))
                             (and (char<= #\A ch) (char<= ch #\Z))
                             (and (char<= #\0 ch) (char<= ch #\9))
                             (member ch '(#\- #\_)))
                         (write-char ch out)
                         (write-char #\_ out))))))
      (if (plusp (length clean)) clean "chat"))))

(defun %chat-file-path (id &optional (dir (resolve-llm-chats-directory)))
  (merge-pathnames (format nil "~A.sexp" (%safe-chat-filename id))
                   (uiop:ensure-directory-pathname dir)))

(defun %chat-index-path (&optional (dir (resolve-llm-chats-directory)))
  (merge-pathnames "index.sexp" (uiop:ensure-directory-pathname dir)))

(defun %atomic-write-sexp (path form)
  (let ((target (pathname path)))
    (ensure-directories-exist target)
    (uiop:with-temporary-file (:stream out :pathname tmp
                               :directory (uiop:pathname-directory-pathname target)
                               :direction :output :prefix ".llm-chat-"
                               :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-pretty* t)
              (*print-readably* nil)
              (*print-escape* t)
              (*package* (find-package '#:generix.llm-chat)))
          (write form :stream out)
          (terpri out)))
      (finish-output out)
      (close out)
      (uiop:rename-file-overwriting-target tmp target))
    target))

(defun %safe-read-sexp (path)
  (when (and path (probe-file path))
    (ignore-errors
      (with-open-file (in path :external-format :utf-8)
        (with-standard-io-syntax
          (let ((*read-eval* nil)
                (*package* (find-package '#:generix.llm-chat)))
            (read in nil nil)))))))

;;; Store only named prompt overrides. DEFCHAT-PRESET remains the authority for
;;; sampling parameters, descriptions, order and the Reset text.
(defun %prompt-overrides-path ()
  (merge-pathnames "presets.sexp" (resolve-llm-chats-directory)))

(defun %read-prompt-overrides ()
  (let* ((path (%prompt-overrides-path))
         (form (%safe-read-sexp path)))
    (when (probe-file path)
      (unless (ignore-errors
                (and (list-length form) (eql 1 (getf form :version))
                     (list-length (getf form :prompts))
                     (every (lambda (entry)
                              (and (consp entry) (stringp (car entry)) (stringp (cdr entry))))
                            (getf form :prompts))))
        (error "Cannot read presets.sexp. Check the file before saving."))
      (getf form :prompts))))

(defun %load-prompt-overrides ()
  (let ((entries (%read-prompt-overrides)))
    (dolist (preset *llm-presets*)
      (setf (preset-system-prompt preset)
            (or (cdr (assoc (preset-name preset) entries :test #'string-equal))
                (preset-registered-prompt preset))))))

(defun %save-prompt-override (preset text)
  ;; Merge with disk on every edit, retaining overrides for temporarily absent
  ;; REPL-defined presets. Never publish an edit before the atomic rename.
  (let* ((name (preset-name preset))
         (entries (remove name (%read-prompt-overrides) :key #'car :test #'string-equal)))
    (unless (string= text (preset-registered-prompt preset))
      (push (cons name text) entries))
    (%atomic-write-sexp (%prompt-overrides-path) (list :version 1 :prompts entries))
    (setf (preset-system-prompt preset) text)))

(defun %message-to-plist (m)
  (list :id (message-id m)
        :role (message-role m)
        :content (message-content m)
        :thinking (message-thinking m)
        :attachments (message-attachments m)
        :code-blocks (message-code-blocks m)
        :model (message-model m)
        :endpoint-id (message-endpoint-id m)
        :timestamp-ut (message-timestamp-ut m)
        :tok-per-sec (message-tok-per-sec m)
        :prompt-tokens (message-prompt-tokens m)
        :completion-tokens (message-completion-tokens m)))

(defun %plist-to-message (pl)
  (when (listp pl)
    (let* ((content (or (getf pl :content) ""))
           (blocks (or (getf pl :code-blocks) (parse-code-blocks content))))
      (make-llm-message
       :id (getf pl :id)
       :role (or (getf pl :role) :user)
       :content content
       :thinking (or (getf pl :thinking) "")
       :attachments (getf pl :attachments)
       :code-blocks blocks
       :model (getf pl :model)
       :endpoint-id (getf pl :endpoint-id)
       :timestamp-ut (getf pl :timestamp-ut)
       :tok-per-sec (getf pl :tok-per-sec)
       :prompt-tokens (getf pl :prompt-tokens)
       :completion-tokens (getf pl :completion-tokens)))))

(defun %conversation-to-index-entry (conv)
  (list :id (conversation-id conv)
        :title (conversation-title conv)
        :endpoint-id (conversation-endpoint-id conv)
        :model (conversation-model conv)
        :preset-name (conversation-preset-name conv)
        :message-count (length (conversation-messages conv))
        :created-ut (conversation-created-ut conv)
        :updated-ut (conversation-updated-ut conv)
        :parent-id (conversation-parent-id conv)))

(defun load-conversation-index (&optional (dir (resolve-llm-chats-directory)))
  "Load the saved conversation index list from index.sexp safely (*read-eval* nil)."
  (let ((form (%safe-read-sexp (%chat-index-path dir))))
    (if (and (listp form) (integerp (getf form :version)) (listp (getf form :entries)))
        (copy-list (getf form :entries))
        nil)))

(defun %save-conversation-index (entries &optional (dir (resolve-llm-chats-directory)))
  (let ((sorted (sort (copy-list entries) #'>
                      :key (lambda (e) (or (getf e :updated-ut) 0)))))
    (%atomic-write-sexp (%chat-index-path dir)
                        (list :version 1 :entries sorted))))

(defun save-conversation (conv &optional (dir (resolve-llm-chats-directory)))
  "Atomically save LLM-CONVERSATION to <dir>/<id>.sexp and update <dir>/index.sexp."
  (when conv
    (let* ((d (uiop:ensure-directory-pathname dir))
           (path (%chat-file-path (conversation-id conv) d))
           (form (list :version 1
                       :id (conversation-id conv)
                       :title (conversation-title conv)
                       :endpoint-id (conversation-endpoint-id conv)
                       :model (conversation-model conv)
                       :system-prompt (conversation-system-prompt conv)
                       :preset-name (conversation-preset-name conv)
                       :created-ut (conversation-created-ut conv)
                       :updated-ut (conversation-updated-ut conv)
                       :parent-id (conversation-parent-id conv)
                       :messages (mapcar #'%message-to-plist (conversation-messages conv)))))
      (%atomic-write-sexp path form)
      (let* ((entries (remove (conversation-id conv) (load-conversation-index d)
                              :key (lambda (e) (getf e :id)) :test #'equal))
             (updated (cons (%conversation-to-index-entry conv) entries)))
        (%save-conversation-index updated d))
      path)))

(defun load-conversation (id &optional (dir (resolve-llm-chats-directory)))
  "Load LLM-CONVERSATION with ID from <dir>/<id>.sexp safely (*read-eval* nil)."
  (let ((form (%safe-read-sexp (%chat-file-path id dir))))
    (when (and (listp form) (integerp (getf form :version)))
      (make-llm-conversation
       :id (or (getf form :id) id)
       :title (or (getf form :title) "Untitled Chat")
       :endpoint-id (or (getf form :endpoint-id) :avalon)
       :model (getf form :model)
       :system-prompt (or (getf form :system-prompt) "")
       :preset-name (or (getf form :preset-name) "Default Assistant")
       :created-ut (getf form :created-ut)
       :updated-ut (getf form :updated-ut)
       :parent-id (getf form :parent-id)
       :messages (remove nil (mapcar #'%plist-to-message (getf form :messages)))))))

(defun %apply-conversation-preset (conv preset)
  "Update an existing disk snapshot without committing a draft or stopped turn."
  (let ((name (preset-name preset))
        (text (preset-system-prompt preset))
        (saved (load-conversation (conversation-id conv))))
    (when saved
      (setf (conversation-preset-name saved) name
            (conversation-system-prompt saved) text)
      (save-conversation saved))
    (setf (conversation-preset-name conv) name
          (conversation-system-prompt conv) text)))

(defun list-saved-conversations (&optional (dir (resolve-llm-chats-directory)))
  "Return loaded LLM-CONVERSATION objects sorted newest-first."
  (let* ((d (uiop:ensure-directory-pathname dir))
         (entries (load-conversation-index d))
         (convs nil))
    (dolist (e entries)
      (let* ((id (getf e :id))
             (c (and id (load-conversation id d))))
        (when c (push c convs))))
    (sort convs #'> :key (lambda (c) (or (conversation-updated-ut c) 0)))))

(defun delete-conversation (id &optional (dir (resolve-llm-chats-directory)))
  "Delete conversation ID from <dir> and remove it from index.sexp."
  (let* ((d (uiop:ensure-directory-pathname dir))
         (path (%chat-file-path id d)))
    (when (probe-file path)
      (ignore-errors (delete-file path)))
    (let ((remaining (remove id (load-conversation-index d)
                             :key (lambda (e) (getf e :id)) :test #'equal)))
      (%save-conversation-index remaining d))
    t))

;;; ---------------------------------------------------------------------------
;;; 3. Conversation Branching / Forking
;;; ---------------------------------------------------------------------------

(defun %clone-message (m)
  (make-llm-message
   :role (message-role m)
   :content (message-content m)
   :thinking (message-thinking m)
   :attachments (copy-tree (message-attachments m))
   :code-blocks (copy-tree (message-code-blocks m))
   :model (message-model m)
   :endpoint-id (message-endpoint-id m)
   :timestamp-ut (message-timestamp-ut m)
   :tok-per-sec (message-tok-per-sec m)
   :prompt-tokens (message-prompt-tokens m)
   :completion-tokens (message-completion-tokens m)))

(defun fork-conversation (conv &optional message-index)
  "Branch CONV from MESSAGE-INDEX (inclusive; defaults to the last message).
Returns a fresh LLM-CONVERSATION whose CONVERSATION-PARENT-ID links back to CONV."
  (when conv
    (let* ((msgs (conversation-messages conv))
           (n (length msgs))
           (cut (if (and (integerp message-index) (<= 0 message-index))
                    (min n (1+ message-index))
                    n))
           (cloned (mapcar #'%clone-message (subseq msgs 0 cut)))
           (base-title (conversation-title conv))
           (new-title (if (uiop:string-prefix-p "Branch: " base-title)
                          base-title
                          (format nil "Branch: ~A" base-title)))
           (now (get-universal-time)))
      (make-llm-conversation
       :title new-title
       :endpoint-id (conversation-endpoint-id conv)
       :model (conversation-model conv)
       :system-prompt (conversation-system-prompt conv)
       :preset-name (conversation-preset-name conv)
       :messages cloned
       :created-ut now
       :updated-ut now
       :parent-id (conversation-id conv)))))

;;; ---------------------------------------------------------------------------
;;; 4. SilverBullet Markdown Note Clipping (Lua-Delimiter Safe)
;;; ---------------------------------------------------------------------------

(defvar *llm-notes-directory* nil
  "Optional override directory for LLM Studio SilverBullet clippings.")

(defvar *llm-open-note-fn* nil
  "Optional hook (PATH CONVERSATION) invoked after clipping a conversation to Notes.")

(defun resolve-llm-notes-directory ()
  (let* ((wb-pkg (find-package :generix.workbench))
         (wb-sym (and wb-pkg (find-symbol "*NOTES-DIR*" wb-pkg)))
         (wb-dir (and wb-sym (boundp wb-sym) (symbol-value wb-sym)))
         (base (or *llm-notes-directory*
                   (and wb-dir (merge-pathnames "Clippings/Chats/"
                                                (uiop:ensure-directory-pathname wb-dir)))
                   (merge-pathnames "Documents/SilverBulletAiMemory/Clippings/Chats/"
                                    (user-homedir-pathname)))))
    (uiop:ensure-directory-pathname base)))

(defun %sanitize-silverbullet (text)
  "Escape literal SilverBullet live-Lua delimiters so clipped notes render safely."
  (let ((s (or text ""))
        (needle (concatenate 'string "$" "{")))
    (if (not (search needle s))
        s
        (with-output-to-string (out)
          (loop with start = 0
                for hit = (search needle s :start2 start)
                while hit do
                  (write-string s out :start start :end hit)
                  (write-string "$ {" out)
                  (setf start (+ hit 2))
                finally (write-string s out :start start))))))

(defun %slugify-chat-title (title &optional (max-len 42))
  (let ((raw (with-output-to-string (out)
               (loop with prev-dash = t
                     for ch across (string-downcase (or title "chat")) do
                       (cond
                         ((or (and (char<= #\a ch) (char<= ch #\z))
                              (and (char<= #\0 ch) (char<= ch #\9)))
                          (write-char ch out)
                          (setf prev-dash nil))
                         ((not prev-dash)
                          (write-char #\- out)
                          (setf prev-dash t)))))))
    (let* ((trimmed (string-trim "-" raw))
           (clipped (subseq trimmed 0 (min max-len (length trimmed)))))
      (if (plusp (length clipped)) clipped "chat"))))

(defun format-conversation-markdown (conv)
  "Format LLM-CONVERSATION as valid SilverBullet Markdown with YAML frontmatter."
  (let ((title (%sanitize-silverbullet (conversation-title conv)))
        (iso-date (llm-format-iso-date (conversation-updated-ut conv))))
    (with-output-to-string (out)
      (format out "---~%")
      (format out "tags: [clipping, llm-chat]~%")
      (format out "chat_id: ~A~%" (conversation-id conv))
      (format out "date: ~A~%" iso-date)
      (format out "endpoint: ~A~%" (string-downcase (symbol-name (conversation-endpoint-id conv))))
      (format out "model: ~A~%" (or (conversation-model conv) "default"))
      (format out "preset: ~S~%" (conversation-preset-name conv))
      (when (conversation-parent-id conv)
        (format out "parent_id: ~A~%" (conversation-parent-id conv)))
      (format out "---~%")
      (format out "# ~A~%~%" title)
      (when (plusp (length (conversation-system-prompt conv)))
        (format out "> **System Prompt:** ~A~%~%"
                (%sanitize-silverbullet (conversation-system-prompt conv))))
      (dolist (m (conversation-messages conv))
        (let ((role-lbl (string-capitalize (symbol-name (message-role m)))))
          (format out "## ~A~@[ (`~A`)~]~@[ · ~,1F tok/s~]~%~%"
                  role-lbl (message-model m) (message-tok-per-sec m))
          (when (message-attachments m)
            (dolist (att (message-attachments m))
              (format out "- *Attachment (~A):* `~A`~%"
                      (string-downcase (symbol-name (first att)))
                      (%sanitize-silverbullet (second att))))
            (terpri out))
          (when (plusp (length (message-thinking m)))
            (format out "<details><summary>Thinking</summary>~%~%~A~%~%</details>~%~%"
                    (%sanitize-silverbullet (message-thinking m))))
          (format out "~A~%~%" (%sanitize-silverbullet (message-content m))))))))

(defun clip-conversation-to-notes (conv &key (directory (resolve-llm-notes-directory)))
  "Atomically write CONV to SilverBullet Markdown Notes and return (VALUES PATHNAME MARKDOWN)."
  (let* ((dir (uiop:ensure-directory-pathname directory))
         (fname (format nil "~A-~A.md" (%safe-chat-filename (conversation-id conv))
                        (%slugify-chat-title (conversation-title conv))))
         (path (merge-pathnames fname dir))
         (md (format-conversation-markdown conv)))
    (ensure-directories-exist path)
    (uiop:with-temporary-file (:stream out :pathname tmp
                               :directory dir :direction :output :prefix ".llm-note-"
                               :external-format :utf-8)
      (write-string md out)
      (finish-output out)
      (close out)
      (uiop:rename-file-overwriting-target tmp path))
    (when *llm-open-note-fn*
      (funcall *llm-open-note-fn* path conv))
    (values path md)))

;;; ---------------------------------------------------------------------------
;;; 5. Cross-App Generix Hooks (Workbench, Files/Vision, Live Lisp, Diffusion)
;;; ---------------------------------------------------------------------------

(defvar *llm-open-workbench-fn* nil
  "Optional test override (LANG CODE) invoked by LLM-OPEN-CODE-BLOCK-IN-WORKBENCH.")

(defvar *llm-illustrate-fn* nil
  "Optional receiver taking PROMPT. Return true only after accepting it.")

(defun %resolve-active-workbench ()
  (let ((wb-pkg (find-package :generix.workbench)))
    (when wb-pkg
      (or (let* ((sess (and (boundp 'session:*active-session*) session:*active-session*))
                 (fn (find-symbol "SESSION-WORKBENCH-WIN" :generix.session))
                 (w (and sess fn (fboundp fn) (funcall fn sess))))
            (and w (win:native-window-live-p w) (win:native-window-app w)))
          (let ((live (find-symbol "*LIVE-WORKBENCHES*" wb-pkg)))
            (and live (boundp live) (first (symbol-value live))))))))

(defun llm-attach-active-buffer (&optional wb-app)
  "Read the currently active Super-Workbench Editor buffer if open.
Returns a (:buffer NAME TEXT) attachment triple or NIL."
  (let* ((wb (or wb-app (%resolve-active-workbench)))
         (wb-pkg (find-package :generix.workbench))
         (ed-pkg (find-package :generix.editor)))
    (when (and wb wb-pkg ed-pkg)
      (let* ((code-fn (find-symbol "WORKBENCH-CODE" wb-pkg))
             (buf-fn (find-symbol "CODE-BUFFER" wb-pkg))
             (name-fn (find-symbol "BUFFER-NAME" ed-pkg))
             (text-fn (find-symbol "BUFFER-TEXT" ed-pkg))
             (view (and code-fn (fboundp code-fn) (ignore-errors (funcall code-fn wb))))
             (buf (and view buf-fn (fboundp buf-fn) (ignore-errors (funcall buf-fn view)))))
        (when (and buf name-fn text-fn)
          (let ((name (or (ignore-errors (funcall name-fn buf)) "untitled.lisp"))
                (txt (or (ignore-errors (funcall text-fn buf)) "")))
            (list :buffer name txt)))))))

(defun %image-path-p (path)
  (let ((ext (string-downcase (or (pathname-type (pathname path)) ""))))
    (not (null (member ext '("png" "jpg" "jpeg" "webp" "gif") :test #'string=)))))

(defun llm-attach-file (path)
  "Attach a local file PATH as either (:image LABEL NATIVE-PATH) or (:text LABEL TEXT)."
  (when (and path (probe-file path))
    (let* ((p (truename path))
           (label (or (file-namestring p) (namestring p)))
           (native (sb-ext:native-namestring p)))
      (if (%image-path-p p)
          (list :image label native)
          (let ((text (uiop:read-file-string p :external-format :utf-8)))
            (list :text label (subseq text 0 (min 131072 (length text)))))))))

(defun llm-attach-latest-screenshot (&optional shot-or-path)
  "Attach SHOT-OR-PATH (a GENERIX-SCREENSHOT object, image pathname, or newest file in
~/Pictures/Screenshots/) as an (:image LABEL NATIVE-PATH) attachment, or NIL."
  (cond
    ((and shot-or-path (or (stringp shot-or-path) (pathnamep shot-or-path)))
     (when (probe-file shot-or-path)
       (llm-attach-file shot-or-path)))
    ((and shot-or-path
          (let ((pkg (find-package :generix.image-studio)))
            (and pkg (typep shot-or-path (find-symbol "GENERIX-SCREENSHOT" pkg)))))
     (let* ((pkg (find-package :generix.image-studio))
            (saved-fn (find-symbol "SCREENSHOT-SAVED-PATH" pkg))
            (save-fn (find-symbol "SAVE-SCREENSHOT-PNG" pkg))
            (path (or (and saved-fn (fboundp saved-fn) (funcall saved-fn shot-or-path))
                      (and save-fn (fboundp save-fn) (funcall save-fn shot-or-path)))))
       (when (and path (probe-file path))
         (llm-attach-file path))))
    (t
     (let* ((pkg (find-package :generix.image-studio))
            (dir-fn (and pkg (find-symbol "DEFAULT-SCREENSHOTS-DIR" pkg)))
            (dir (or (and dir-fn (fboundp dir-fn) (ignore-errors (funcall dir-fn)))
                     (merge-pathnames #P"Pictures/Screenshots/" (user-homedir-pathname)))))
       (when (probe-file dir)
         (let* ((pngs (remove-if-not #'%image-path-p (uiop:directory-files dir)))
                (newest (first (sort (copy-list pngs) #'>
                                     :key (lambda (p) (or (ignore-errors (file-write-date p)) 0))))))
           (when newest
             (llm-attach-file newest))))))))

(defun llm-eval-code-block-in-sandbox (code-or-block)
  "Evaluate trusted CODE-OR-BLOCK in the desktop process, returning OK-P and result text.
The legacy name refers to time and printing limits. Side effects persist."
  (let ((code (if (typep code-or-block 'llm-code-block)
                  (code-block-code code-or-block)
                  (or code-or-block ""))))
    (handler-case
        (generix.isolation:with-bounded-interactive-evaluation
          (let* ((stdout-str (make-string-output-stream))
                 (last-vals nil))
            (let ((*standard-output* stdout-str)
                  (*error-output* stdout-str)
                  (*read-eval* nil)
                  (*package* (find-package :cl-user)))
              (with-input-from-string (in code)
                (loop for form = (read in nil :eof)
                      until (eq form :eof)
                      do (setf last-vals (multiple-value-list (eval form))))))
            (let* ((printed (string-trim '(#\Newline #\Return) (get-output-stream-string stdout-str)))
                   (val-str (format nil "~{~S~^, ~}" last-vals))
                   (summary (if (plusp (length printed))
                                (format nil "~A~%=> ~A" printed val-str)
                                (format nil "=> ~A" val-str))))
              (values t summary))))
      (serious-condition (c)
        (values nil (format nil "Error: ~A" c))))))

(defvar *llm-scratch-counter* 0)

(defun %lang-extension (lang)
  (let ((l (string-downcase (string-trim '(#\Space #\Tab) (or lang "")))))
    (cond
      ((member l '("lisp" "common-lisp" "cl" "elisp") :test #'string=) "lisp")
      ((member l '("c" "c11") :test #'string=) "c")
      ((member l '("py" "python") :test #'string=) "py")
      ((member l '("sh" "bash" "shell") :test #'string=) "sh")
      ((member l '("md" "markdown") :test #'string=) "md")
      ((plusp (length l)) l)
      (t "txt"))))

(defun llm-open-code-block-in-workbench (code-or-block)
  "Open CODE-OR-BLOCK in a fresh scratch Super-Workbench Editor buffer."
  (let ((lang (if (typep code-or-block 'llm-code-block) (code-block-lang code-or-block) "lisp"))
        (code (if (typep code-or-block 'llm-code-block) (code-block-code code-or-block) (or code-or-block ""))))
    (when *llm-open-workbench-fn*
      (return-from llm-open-code-block-in-workbench
        (funcall *llm-open-workbench-fn* lang code)))
    (let* ((wb-pkg (find-package :generix.workbench))
           (ed-pkg (find-package :generix.editor))
           (wb (%resolve-active-workbench)))
      (unless wb
        (when (and session:*active-session* (find-command 'open-workbench))
          (ignore-errors (invoke-command 'open-workbench nil))
          (setf wb (%resolve-active-workbench))))
      (when (and wb wb-pkg ed-pkg)
        (let ((mk-buf (find-symbol "MAKE-EDITOR-BUFFER" ed-pkg))
              (sel-buf (find-symbol "SELECT-BUFFER" wb-pkg)))
          (when (and mk-buf (fboundp mk-buf) sel-buf (fboundp sel-buf))
            (let* ((name (format nil "llm-snippet-~D.~A" (incf *llm-scratch-counter*) (%lang-extension lang)))
                   (buf (funcall mk-buf :name name :text code)))
              (funcall sel-buf wb buf)
              (return-from llm-open-code-block-in-workbench (values t name))))))
      (values nil "Workbench unavailable"))))

(defun llm-illustrate-turn (message-or-text)
  "Offer up to 360 characters to an open Diffusion Studio for review.
Return delivery status, prompt and display message. Never launch or submit."
  (let* ((raw (if (typep message-or-text 'llm-message)
                  (message-content message-or-text)
                  (or message-or-text "")))
         (trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) raw))
         (prompt (subseq trimmed 0 (min 360 (length trimmed))))
         (pkg (find-package :generix.diffusion-studio))
         (setter (and pkg (find-symbol "DIFFUSION-SET-PROMPT" pkg)))
         (receiver (or *llm-illustrate-fn* (and setter (fboundp setter) setter))))
    (cond
      ((zerop (length prompt)) (values nil prompt "Empty message. No prompt sent."))
      ((null receiver) (values nil prompt "Diffusion Studio unavailable. No prompt sent."))
      (t
       (handler-case
           (if (funcall receiver prompt)
               (values t prompt "Diffusion Studio prompt updated. Review before rendering.")
               (values nil prompt "Open one Diffusion Studio window and retry. No prompt sent."))
         (error () (values nil prompt "Prompt handoff failed. Check Diffusion Studio.")))))))
