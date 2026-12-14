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
          side2-load-terminal-names))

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

(defun %parse-agy-jsonl-entry (obj base-dir)
  "Parse one Antigravity (agy) JSONL object.
Returns (VALUES chat-messages handled-p)."
  (let ((type (generix.json:json-field obj "type")))
    (cond
      ((equal type "USER_INPUT")
       (let ((inner (%strip-tag-wrapper (generix.json:json-field obj "content")
                                        "<USER_REQUEST>" "</USER_REQUEST>")))
         (values (when (plusp (length inner))
                   (list (make-chat-message :role :user :text inner
                                            :file-refs (extract-file-refs inner base-dir))))
                 t)))
      ((equal type "PLANNER_RESPONSE")
       (let ((messages nil)
             (content (%trim-ws (generix.json:json-field obj "content")))
             (calls (generix.json:json-field obj "tool_calls")))
         (when (plusp (length content))
           (push (make-chat-message :role :assistant :text content
                                    :file-refs (extract-file-refs content base-dir))
                 messages))
         (flet ((emit-call (call)
                  (when (hash-table-p call)
                    (let* ((name (or (generix.json:json-field call "name") "tool"))
                           (detail (display-text
                                    (%agy-tool-args-detail (generix.json:json-field call "args"))
                                    80)))
                      (push (make-chat-message :role :tool
                                               :tool-name (if (stringp name) name (princ-to-string name))
                                               :tool-detail detail
                                               :file-refs (extract-file-refs detail base-dir))
                            messages)))))
           (cond ((vectorp calls) (loop for c across calls do (emit-call c)))
                 ((listp calls) (dolist (c calls) (emit-call c)))))
         (values (nreverse messages) t)))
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
                 t)))
      ((equal type "CHECKPOINT")
       (values (list (make-chat-message :role :system :text "Context compacted")) t))
      ((or (member type *agy-ignored-types* :test #'equal)
           (equal (generix.json:json-field obj "source") "MODEL"))
       (let ((status (generix.json:json-field obj "status"))
             (err (%trim-ws (generix.json:json-field obj "error"))))
         (if (and (equal status "ERROR") (plusp (length err)))
             (let ((msg (display-text (if (and (>= (length err) 6)
                                               (string-equal "Error:" err :end2 6))
                                          err
                                          (concatenate 'string "Error: " err))
                                      240)))
               (values (list (make-chat-message :role :system :text msg
                                                :file-refs (extract-file-refs err base-dir)))
                       t))
             (values nil t))))
      (t (values nil nil)))))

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

(defun side2-update-agent-unread-state ()
  "Scan live agents whenever the Side2 model generation advances, tracking
:WORKING -> :IDLE transitions on non-visible terminals as :DONE-UNREAD and caching
whether any live agent is currently :WORKING.
Allocates 0 B when the model generation is unchanged."
  (let ((gen (side2-model-generation)))
    (unless (= gen *status-dot-generation*)
      (setf *status-dot-generation* gen)
      (let ((any-working nil))
        (dolist (daemon (side2-daemons))
          (when (side2-daemon-live-p daemon)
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
                       (setf (gethash terminal *terminal-done-unread*) t))
                      ((eq cur :working)
                       (remhash terminal *terminal-done-unread*)))
                    (setf (gethash terminal *terminal-last-agent-state*) cur)))
                (when viewed
                  (side2-mark-terminal-viewed terminal))))))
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
and invalidate APP's nav tree so it repaints smoothly. Allocates 0 B on steady ticks."
  (side2-update-agent-unread-state)
  (when (and *any-agent-working-p* (%status-spinner-enabled-p))
    (let* ((tree (widget app :tree))
           (tnow (or now (get-internal-real-time))))
      (when (and tree (ui-visible-p tree)
                 (>= (the fixnum tnow) *status-spinner-next-tick*))
        (let ((n (length *status-spinner-frames*))
              (step (max 1 (truncate (* *status-spinner-interval-ms*
                                        internal-time-units-per-second)
                                     1000))))
          (when (plusp n)
            (setf *status-spinner-frame* (mod (1+ *status-spinner-frame*) n)))
          (setf *status-spinner-next-tick* (+ (the fixnum tnow) step))
          (ui-invalidate tree)
          t)))))

(defun %status-glyph-column-advance ()
  "Cached horizontal pixel advance for the Unicode status glyph column (0 B steady-state)."
  (let ((sz (if (boundp 'generix.canvas:*ui-font-size*)
                (the fixnum generix.canvas:*ui-font-size*)
                13)))
    (unless (= sz *status-glyph-advance-font-size*)
      (let ((w (max (measure-text *status-glyph-blocked* :font :mono-small)
                    (measure-text *status-glyph-done-unread* :font :mono-small)
                    (measure-text *status-glyph-idle* :font :mono-small)
                    (measure-text (side2-status-glyph :working 0) :font :mono-small))))
        (setf *status-glyph-advance-px* (max 13 (+ w 5))
              *status-glyph-advance-font-size* sz)))
    *status-glyph-advance-px*))

(defun %paint-status-glyph (canvas x y glyph color selected-p theme)
  "Render Unicode status GLYPH via the active :MONO-SMALL font stack (0 B allocation)."
  (when selected-p
    ;; Subtle 1px drop shadow keeps colored glyphs crisp on highlighted selection bevels.
    (canvas-draw-text canvas glyph (1+ x) (1+ y) (theme-well-base theme) :font :mono-small))
  (canvas-draw-text canvas glyph x y color :font :mono-small))

(defmethod ui-render :around ((row generix.ui::data-row) c theme root)
  (let ((table (generix.ui::row-owner row)))
    (if (typep table 'side2-nav-tree)
        (let ((dot (side2-node-status-dot (ui-object row))))
          (if (null dot)
              (call-next-method)
              (let* ((indent (* 12 (generix.ui::row-depth row)))
                     (x (+ (ui-draw-x row root) indent))
                     (y (ui-draw-y row root))
                     (rh (ui-h row))
                     (selected (eql (ui-value table) (ui-object row)))
                     (hovered (eq row (ui-hovered-node root)))
                     (cells (generix.ui::row-cells row))
                     (branch (generix.ui::row-branch row))
                     (ar (theme-active-ramp theme))
                     (bg (cond (selected (bevel-ramp-base ar))
                               (hovered (theme-cur-line-bg theme))
                               ((evenp (generix.ui::row-index row)) (theme-well-base theme))
                               (t (theme-gutter-bg theme))))
                     (fg (if selected (bevel-ramp-fg ar) (theme-well-fg theme)))
                     (glyph (side2-status-glyph dot))
                     (glyph-x (+ x (if branch 16 6)))
                     (text-y (+ y (max 1 (floor (- rh 15) 2))))
                     (text-x (+ glyph-x (%status-glyph-column-advance)))
                     (clip-w (max 0 (- (+ (ui-draw-x row root) (ui-w row)) text-x 2))))
                (canvas-fill-rect c (ui-draw-x row root) y (ui-w row) rh bg)
                (when selected
                  (paint-bevel c (ui-draw-x row root) y (ui-w row) rh
                               (bevel-ramp-base ar) (bevel-ramp-hi ar)
                               (bevel-ramp-lo ar) :bevel 1))
                (when branch
                  (canvas-draw-triangle c (+ x 7) (+ y (floor rh 2)) 4
                                        (if (generix.ui::tree-expanded-p table (ui-object row))
                                            :down :right)
                                        (if selected (bevel-ramp-fg ar) (theme-syn-kw theme))))
                (when glyph
                  (%paint-status-glyph c glyph-x text-y glyph (%dot-color dot theme selected) selected theme))
                (with-widget-clip (c text-x y clip-w rh)
                  (let ((cell (first cells)))
                    (canvas-draw-text c (if (stringp cell) cell (princ-to-string cell))
                                      text-x text-y fg
                                      :font :mono-small))))))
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

(defun side2-terminal-custom-name (terminal)
  "Return the custom name assigned to TERMINAL, or NIL if unnamed."
  (when (typep terminal 'side2-terminal)
    (%ensure-names-loaded)
    (when (plusp (hash-table-count *side2-names-table*))
      (let* ((host (%terminal-host-key terminal))
             (by-sid (gethash (cons host (side2-object-id terminal)) *side2-names-table*)))
        (or by-sid
            (let ((ext (%terminal-ext-id terminal)))
              (when ext
                (gethash (list host :ext ext) *side2-names-table*))))))))

(defun side2-terminal-display-name (terminal)
  "Return TERMINAL's custom name if set, otherwise its default agent/terminal name."
  (when (typep terminal 'side2-terminal)
    (terminal-name terminal)))

(defun side2-rename-terminal (terminal new-name &key (sync-tab t))
  "Assign a custom display name to TERMINAL (or clear it when NEW-NAME is blank).
Persists when *SIDE2-NAMES-PERSIST-P* is true. When SYNC-TAB is true and TERMINAL's
pane is the sole pane of an editable tab on a live daemon, updates the tab's title
via SIDE2-UPDATE-TAB-LAYOUT without modifying the layout or pane_name."
  (when (typep terminal 'side2-terminal)
    (%ensure-names-loaded)
    (let* ((trimmed (%trim-ws new-name))
           (host (%terminal-host-key terminal))
           (sid-key (cons host (side2-object-id terminal)))
           (ext (%terminal-ext-id terminal))
           (ext-key (when ext (list host :ext ext))))
      (cond
        ((zerop (length trimmed))
         (remhash sid-key *side2-names-table*)
         (when ext-key (remhash ext-key *side2-names-table*)))
        (t
         (setf (gethash sid-key *side2-names-table*) trimmed)
         (when ext-key (setf (gethash ext-key *side2-names-table*) trimmed))))
      (when *side2-names-persist-p*
        (ignore-errors (side2-save-terminal-names)))
      (when (and sync-tab (plusp (length trimmed)))
        (let* ((pane (side2-terminal-pane terminal))
               (tab (and pane (side2-pane-tab pane)))
               (daemon (side2-object-daemon terminal)))
          (when (and tab
                     (= 1 (length (side2-tab-panes tab)))
                     (side2-tab-editable-p tab)
                     daemon
                     (side2-daemon-live-p daemon)
                     (side2-layout-available-p))
            (side2-update-tab-layout tab (side2-tab-layout tab) :title trimmed))))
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
