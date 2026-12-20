;;;; Standalone headless Merge Master (worktree scanner, overlap detector,
;;;; flock-protected merge-trains.sexp queue, CLI, and optional stdio MCP).
;;;; Zero Wayland/GUI dependencies; shares ~/.local/share/generix/merge-trains.sexp
;;;; with Generix Super-Workbench's Ctrl+9 Merge Train UI.
(in-package #:generix.merge-train)

(defvar *merge-train-store-path* nil
  "Optional override path for merge-trains.sexp (default ~/.local/share/generix/merge-trains.sexp).")

(defparameter *train-statuses* '(:queued :active :rebasing :testing :ready :merged :blocked :held)
  "Valid status keywords for merge train entries.")

(defun %nonempty (s)
  (and (stringp s) (plusp (length s)) (not (find (code-char 0) s)) s))

(defun %choice (value allowed)
  (or (and (typep value '(or symbol string)) value
           (find (string value) allowed :test #'string-equal :key #'symbol-name))
      (error "Expected one of ~{~(~A~)~^, ~}" allowed)))

(defun %directory-key (path)
  (let* ((name (if (pathnamep path) (sb-ext:native-namestring path) path))
         (real (or (ignore-errors (sb-ext:native-namestring
                                   (truename (uiop:ensure-directory-pathname
                                              (uiop:parse-native-namestring name)))))
                   name)))
    (unless (%nonempty name) (error "Expected a nonempty directory path"))
    (if (equal real "/") real (string-right-trim "/" real))))

(defun %read-prefix (path limit)
  (unless (ignore-errors (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:lstat path))))
    (return-from %read-prefix nil))
  (with-open-file (stream (uiop:parse-native-namestring path) :element-type '(unsigned-byte 8)
                          :if-does-not-exist nil)
    (when stream
      (let ((bytes (make-array limit :element-type '(unsigned-byte 8))))
        (sb-ext:octets-to-string bytes :end (read-sequence bytes stream)
                                       :external-format '(:utf-8 :replacement #\Replacement_Character))))))

(defun %git-location (cwd)
  (labels ((line (file)
             (let ((s (%read-prefix file 4096)))
               (when s (string-right-trim '(#\Return #\Newline) s))))
           (relative (base path)
             (%directory-key (if (uiop:string-prefix-p "/" path) path (format nil "~A/~A" base path)))))
    (loop with root = (%directory-key cwd) repeat 64
          for dot = (format nil "~A/.git" root)
          for info = (ignore-errors (sb-posix:stat dot))
          when info do
            (let* ((folder (if (sb-posix:s-isdir (sb-posix:stat-mode info)) dot
                               (let ((link (line dot)))
                                 (unless (uiop:string-prefix-p "gitdir: " link) (return))
                                 (relative root (subseq link 8)))))
                   (common (line (format nil "~A/commondir" folder)))
                   (head (line (format nil "~A/HEAD" folder)))
                   (repo (if common (relative (relative folder common) "..") root)))
              (return (values repo root (when (and head (uiop:string-prefix-p "ref: refs/heads/" head))
                                          (subseq head 16)))))
          do (let ((slash (position #\/ root :from-end t)))
               (unless (and slash (plusp slash)) (return))
               (setf root (subseq root 0 slash))))))

(defun %repo-key (path)
  (let ((key (%directory-key path)))
    (or (ignore-errors (%git-location key)) key)))

(defun %git-command (dir &rest args)
  (multiple-value-bind (out err code)
      (uiop:run-program
       (list* "env" "GIT_TERMINAL_PROMPT=0" "GIT_EDITOR=true" "LC_ALL=C"
              "git" "--no-optional-locks" "-C" dir args)
       :output :string :error-output :string :ignore-error-status t)
    (if (zerop code)
        (values out nil)
        (values nil (format nil "git ~A exited ~D~%~A~A" (first args) code err out)))))

(defun %git! (dir &rest args)
  (multiple-value-bind (out problem) (apply #'%git-command dir args)
    (if problem (error "~A" problem) (string-right-trim '(#\Return #\Newline) out))))

(defun %nul-fields (text)
  (remove "" (uiop:split-string text :separator (list (code-char 0))) :test #'equal))

(defun %dirty-files (dir)
  (mapcar (lambda (line) (subseq line 3))
          (%nul-fields (%git! dir "status" "--porcelain=v1" "-z" "--no-renames" "--untracked-files=all"))))

(defun %checkout-records (repo)
  (let ((rows nil) (current nil))
    (dolist (field (%nul-fields (%git! repo "worktree" "list" "--porcelain" "-z")) (nreverse rows))
      (cond ((uiop:string-prefix-p "worktree " field)
             (setf current (list :repo repo :path (subseq field 9) :branch "(detached)"
                                 :head-sha nil :main-p nil :ahead 0 :behind 0
                                 :dirty-count 0 :touched-files nil))
             (push current rows))
            ((uiop:string-prefix-p "HEAD " field)
             (setf (getf current :head-sha) (subseq field 5)))
            ((uiop:string-prefix-p "branch refs/heads/" field)
             (let ((br (subseq field 18)))
               (setf (getf current :branch) br
                     (getf current :main-p) (equal "main" br))))
            ((or (equal field "bare") (uiop:string-prefix-p "prunable" field))
             (pop rows))))))

(defun %measure-tree (w base)
  (let* ((path (getf w :path))
         (dirty (%dirty-files path))
         (range (when (and base (not (getf w :main-p))) (concatenate 'string base "...HEAD")))
         (committed (when range (%nul-fields (%git! path "diff" "--no-renames" "--name-only" "-z" range "--")))))
    (when range
      (let ((counts (%git! path "rev-list" "--left-right" "--count" range)))
        (multiple-value-bind (behind pos) (parse-integer counts :junk-allowed t)
          (setf (getf w :behind) behind
                (getf w :ahead) (parse-integer counts :start pos)))))
    (setf (getf w :dirty-count) (length dirty)
          (getf w :touched-files) (sort (remove-duplicates (append committed dirty) :test #'equal) #'string<))
    w))

(defun scan-repo-worktrees (repo-path)
  "List non-bare worktree plists for REPO-PATH with ahead/behind counts, dirty count, and touched files."
  (let* ((repo (%repo-key repo-path))
         (trees (%checkout-records repo))
         (base (or (%git-command repo "rev-parse" "--verify" "refs/heads/main")
                   (and trees (getf (first trees) :head-sha)))))
    (when base (setf base (string-right-trim '(#\Newline #\Return) base)))
    (loop for w in trees
          when (uiop:directory-exists-p (uiop:parse-native-namestring (getf w :path)))
            collect (%measure-tree w (unless (and base (every (lambda (c) (char= c #\0)) base)) base)))))

(defun compute-worktree-overlaps (worktrees)
  "Compute files touched by more than one worktree in WORKTREES."
  (let ((owners (make-hash-table :test 'equal)))
    (dolist (tree worktrees)
      (let ((label (if (equal "(detached)" (getf tree :branch)) (getf tree :path) (getf tree :branch))))
        (dolist (file (getf tree :touched-files))
          (pushnew label (gethash file owners) :test #'equal))))
    (sort (loop for file being the hash-keys of owners using (hash-value names)
                when (rest names)
                  collect (list :file file :worktrees (sort names #'string<)))
          #'string< :key (lambda (o) (getf o :file)))))

;;; ---------------------------------------------------------------------------
;;; Persistent Flock-Protected Queue (~/.local/share/generix/merge-trains.sexp)
;;; ---------------------------------------------------------------------------

(defun %store-file ()
  (namestring (or *merge-train-store-path*
                  (let ((env (uiop:getenv "GENERIX_MERGE_TRAIN_STORE")))
                    (when (%nonempty env) env))
                  (merge-pathnames ".local/share/generix/merge-trains.sexp" (user-homedir-pathname)))))

(defun %read-queue (path)
  (if (probe-file path)
      (with-open-file (in path :external-format :utf-8)
        (with-standard-io-syntax
          (let ((*read-eval* nil))
            (or (read in nil nil) nil))))
      nil))

(defun %write-queue (path queue)
  (multiple-value-bind (fd tmp) (sb-posix:mkstemp (concatenate 'string path ".XXXXXX"))
    (unwind-protect
         (with-open-stream (out (sb-sys:make-fd-stream fd :output t :auto-close t :external-format :utf-8))
           (with-standard-io-syntax (write queue :stream out))
           (terpri out)
           (finish-output out)
           (sb-posix:fsync fd)
           (sb-posix:rename tmp path))
      (ignore-errors (sb-posix:unlink tmp)))))

(defun %with-locked-queue (fn &key read-only-p)
  (let ((path (%store-file)))
    (ensure-directories-exist path)
    (let ((fd (sb-posix:open (concatenate 'string path ".lock")
                             (logior sb-posix:o-creat sb-posix:o-rdwr sb-posix:o-nofollow) #o600)))
      (unwind-protect
           (progn
             (sb-posix:lockf fd sb-posix:f-lock 0)
             (let* ((queue (%read-queue path))
                    (before (unless read-only-p (copy-tree queue))))
               (multiple-value-bind (result new-queue) (funcall fn queue)
                 (when (and (not read-only-p) (not (equal before new-queue)))
                   (%write-queue path new-queue))
                 result)))
        (sb-posix:close fd)))))

(defun %entries-for (queue repo)
  (if repo
      (remove-if-not (lambda (e) (equal (getf e :repo) repo)) queue)
      (copy-list queue)))

(defun %active-p (entry)
  (member (getf entry :status) '(:active :rebasing :testing)))

(defun %occupied-p (queue repo &optional except)
  (some (lambda (e) (and (not (eq e except)) (equal (getf e :repo) repo) (%active-p e))) queue))

(defun merge-queue-list (&optional repo-path)
  "Read all merge train entries or entries for REPO-PATH."
  (let ((repo (and repo-path (%repo-key repo-path))))
    (%with-locked-queue (lambda (q) (values (%entries-for q repo) q)) :read-only-p t)))

(defun merge-queue-enqueue (repo-path worktree-path branch &key agent-id gate-command note)
  "Enqueue a feature branch checkout onto the persistent merge train (idempotent unless merged)."
  (unless (and (%nonempty branch) (not (char= #\- (char branch 0))) (not (equal branch "main")))
    (error "Select a feature branch"))
  (let ((repo (%repo-key repo-path))
        (tree (%directory-key worktree-path)))
    (%with-locked-queue
     (lambda (q)
       (let ((existing (find-if (lambda (e)
                                  (and (equal tree (getf e :worktree))
                                       (equal branch (getf e :branch))
                                       (not (eq :merged (getf e :status)))))
                                (%entries-for q repo))))
         (if existing
             (values existing q)
             (let ((entry (list :id (format nil "~D-~D-~8,'0X" (get-universal-time) (sb-posix:getpid) (random #x100000000))
                                :repo repo :worktree tree :branch branch
                                :agent-id agent-id :status :queued
                                :ahead 0 :behind 0 :overlaps nil
                                :gate-command gate-command :note (or note "")
                                :enqueued-ut (get-universal-time))))
               (values entry (append q (list entry))))))))))

(defun merge-queue-claim-next (repo-path &key agent-id)
  "Claim the first queued entry for REPO-PATH if no merger currently owns it."
  (let ((repo (%repo-key repo-path)))
    (%with-locked-queue
     (lambda (q)
       (if (%occupied-p q repo)
           (values nil q)
           (let ((entry (find :queued (%entries-for q repo) :key (lambda (e) (getf e :status)))))
             (when entry
               (when agent-id (setf (getf entry :agent-id) agent-id))
               (setf (getf entry :status) :active))
             (values entry q)))))))

(defun merge-queue-release (entry-id &key (status :queued) note)
  "Transition ENTRY-ID to STATUS with an optional diagnostic NOTE."
  (unless (member status *train-statuses*) (error "Unknown train status ~S" status))
  (%with-locked-queue
   (lambda (q)
     (let ((entry (find entry-id q :key (lambda (e) (getf e :id)) :test #'equal)))
       (when (and entry
                  (not (and (member status '(:active :testing :rebasing))
                            (%occupied-p q (getf entry :repo) entry))))
         (setf (getf entry :status) status)
         (when note (setf (getf entry :note) note))
         (values entry q))))))

(defun %move-entry (entry-id delta)
  (%with-locked-queue
   (lambda (q)
     (let ((entry (find entry-id q :key (lambda (e) (getf e :id)) :test #'equal)))
       (if (null entry)
           (values nil q)
           (let* ((group (%entries-for q (getf entry :repo)))
                  (idx (+ delta (position entry group))))
             (if (< -1 idx (length group))
                 (progn
                   (rotatef (nth (position entry q) q)
                            (nth (position (nth idx group) q) q))
                   (values t q))
                 (values nil q))))))))

(defun merge-queue-promote (entry-id) "Promote ENTRY-ID one slot earlier in its repo train." (%move-entry entry-id -1))
(defun merge-queue-demote (entry-id) "Demote ENTRY-ID one slot later in its repo train." (%move-entry entry-id 1))

(defun merge-queue-toggle-hold (entry-id)
  "Toggle ENTRY-ID between :HELD and :QUEUED when not active or merged."
  (%with-locked-queue
   (lambda (q)
     (let ((e (find entry-id q :key (lambda (x) (getf x :id)) :test #'equal)))
       (when (and e (not (%active-p e)) (not (eq :merged (getf e :status))))
         (setf (getf e :status) (if (eq :held (getf e :status)) :queued :held))
         (values e q))))))

(defun merge-queue-remove (entry-id)
  "Remove a non-active ENTRY-ID from the merge train."
  (%with-locked-queue
   (lambda (q)
     (let ((e (find entry-id q :key (lambda (x) (getf x :id)) :test #'equal)))
       (if (and e (not (%active-p e)))
           (values t (remove e q :test #'eq))
           (values nil q))))))

;;; ---------------------------------------------------------------------------
;;; JSON Conversion & Optional Stdio MCP Server (7 merge_* Tools)
;;; ---------------------------------------------------------------------------

(defun %plist->json (plist)
  (when plist
    (let ((ht (j:json-object)))
      (loop for (k v) on plist by #'cddr
            for key = (substitute #\_ #\- (string-downcase (symbol-name k)))
            do (setf (gethash key ht)
                     (cond ((eq k :main-p) (j:json-bool v))
                           ((member k '(:worktrees :overlaps :touched-files)) (coerce v 'vector))
                           ((keywordp v) (string-downcase (symbol-name v)))
                           (t v))))
      ht)))

(defun %schema (&rest fields)
  (let ((props (j:json-object)) (req nil))
    (loop for (name type needed) in fields do
      (setf (gethash name props) (j:json-object "type" type))
      (when needed (push name req)))
    (j:json-object "type" "object" "properties" props
                   "required" (coerce (nreverse req) 'vector)
                   "additionalProperties" :false)))

(defparameter *merge-mcp-tools*
  (vector
   (j:json-object "name" "merge_scan_worktrees"
                  "description" "List checkout paths, branch divergence and changed files."
                  "inputSchema" (%schema '("repo" "string" t)))
   (j:json-object "name" "merge_overlaps"
                  "description" "Find paths touched by more than one checkout."
                  "inputSchema" (%schema '("repo" "string" t)))
   (j:json-object "name" "merge_queue_status"
                  "description" "Read all trains or one repository's train."
                  "inputSchema" (%schema '("repo" "string")))
   (j:json-object "name" "merge_queue_enqueue"
                  "description" "Queue a feature checkout. Gate text is stored without execution."
                  "inputSchema" (%schema '("repo" "string" t) '("worktree" "string" t) '("branch" "string" t)
                                         '("agent_id" "string") '("gate_command" "string") '("note" "string")))
   (j:json-object "name" "merge_queue_claim"
                  "description" "Claim the next queued branch if the repository is free."
                  "inputSchema" (%schema '("repo" "string" t) '("agent_id" "string")))
   (j:json-object "name" "merge_queue_release"
                  "description" "Release an entry with an optional status and note."
                  "inputSchema" (%schema '("entry_id" "string" t) '("status" "string") '("note" "string")))
   (j:json-object "name" "merge_queue_reorder"
                  "description" "Promote, demote, toggle hold or remove an entry."
                  "inputSchema" (%schema '("entry_id" "string" t) '("action" "string" t)))))

(defun %rpc-error (id code msg)
  (j:json-object "jsonrpc" "2.0" "id" id "error" (j:json-object "code" code "message" msg)))

(defun %tool-reply (payload &optional failed)
  (j:json-object "content" (vector (j:json-object "type" "text" "text" (j:encode-json payload)))
                 "structuredContent" payload "isError" (j:json-bool failed)))

(defun %validate-tool-args (name args)
  (let* ((desc (find name *merge-mcp-tools* :key (lambda (d) (gethash "name" d)) :test #'equal))
         (schema (and desc (gethash "inputSchema" desc))))
    (unless schema (error "Unknown tool ~A" name))
    (loop for key across (gethash "required" schema)
          unless (nth-value 1 (gethash key args)) do (error "Missing ~A" key))
    (let ((props (gethash "properties" schema)))
      (maphash (lambda (k v)
                 (let ((spec (gethash k props)))
                   (unless spec (error "Unknown argument ~A" k))
                   (when (and v (equal "string" (gethash "type" spec))
                              (not (and (stringp v) (not (find (code-char 0) v)))))
                     (error "Expected string for ~A" k))))
               args))))

(defun %call-merge-tool (name args)
  (cond
    ((equal name "merge_scan_worktrees")
     (j:json-object "worktrees" (map 'vector #'%plist->json (scan-repo-worktrees (gethash "repo" args)))))
    ((equal name "merge_overlaps")
     (j:json-object "overlaps" (map 'vector #'%plist->json
                                    (compute-worktree-overlaps (scan-repo-worktrees (gethash "repo" args))))))
    ((equal name "merge_queue_status")
     (j:json-object "queue" (map 'vector #'%plist->json (merge-queue-list (gethash "repo" args)))))
    ((equal name "merge_queue_enqueue")
     (%plist->json (merge-queue-enqueue (gethash "repo" args) (gethash "worktree" args) (gethash "branch" args)
                                        :agent-id (gethash "agent_id" args)
                                        :gate-command (gethash "gate_command" args)
                                        :note (gethash "note" args))))
    ((equal name "merge_queue_claim")
     (j:json-object "entry" (%plist->json (merge-queue-claim-next (gethash "repo" args)
                                                                  :agent-id (gethash "agent_id" args)))))
    ((equal name "merge_queue_release")
     (j:json-object "entry" (%plist->json (merge-queue-release (gethash "entry_id" args)
                                                               :status (%choice (gethash "status" args "queued") *train-statuses*)
                                                               :note (gethash "note" args)))))
    ((equal name "merge_queue_reorder")
     (let ((id (gethash "entry_id" args)))
       (j:json-object "changed"
                      (j:json-bool
                       (ecase (%choice (gethash "action" args) '(:promote :demote :hold :remove))
                         (:promote (merge-queue-promote id))
                         (:demote (merge-queue-demote id))
                         (:hold (merge-queue-toggle-hold id))
                         (:remove (merge-queue-remove id)))))))
    (t (error "Unknown tool ~A" name))))

(defun dispatch-merge-mcp-request (request)
  "Dispatch a parsed JSON-RPC 2.0 REQUEST hash-table against standalone Merge Master MCP."
  (unless (hash-table-p request)
    (return-from dispatch-merge-mcp-request (%rpc-error nil -32600 "Invalid request")))
  (multiple-value-bind (id has-id) (gethash "id" request)
    (let ((method (gethash "method" request))
          (params (or (gethash "params" request) (j:json-object))))
      (cond
        ((not (and (equal "2.0" (gethash "jsonrpc" request)) (stringp method)
                   (typep id '(or null integer string))))
         (%rpc-error nil -32600 "Invalid request"))
        ((not has-id) nil)
        ((equal method "initialize")
         (j:json-object "jsonrpc" "2.0" "id" id
                        "result" (j:json-object "protocolVersion" "2025-06-18"
                                                "capabilities" (j:json-object "tools" (j:json-object "listChanged" :false))
                                                "serverInfo" (j:json-object "name" "generix-merge-train" "version" "0.1.0"))))
        ((member method '("ping" "notifications/initialized") :test #'equal)
         (j:json-object "jsonrpc" "2.0" "id" id "result" (j:json-object)))
        ((equal method "tools/list")
         (j:json-object "jsonrpc" "2.0" "id" id "result" (j:json-object "tools" *merge-mcp-tools*)))
        ((equal method "tools/call")
         (let ((name (and (hash-table-p params) (gethash "name" params)))
               (args (and (hash-table-p params) (or (gethash "arguments" params) (j:json-object)))))
           (unless (and (stringp name) (hash-table-p args))
             (return-from dispatch-merge-mcp-request (%rpc-error id -32602 "Invalid tool call")))
           (handler-case (%validate-tool-args name args)
             (error (e) (return-from dispatch-merge-mcp-request (%rpc-error id -32602 (princ-to-string e)))))
           (j:json-object "jsonrpc" "2.0" "id" id
                          "result" (handler-case (%tool-reply (%call-merge-tool name args))
                                     (error (e) (%tool-reply (j:json-object "error" (princ-to-string e)) t))))))
        (t (%rpc-error id -32601 "Method not found"))))))

(defun handle-merge-mcp-json-line (line)
  "Parse and dispatch one newline-delimited JSON-RPC LINE for standalone Merge Master MCP."
  (let ((req (handler-case (j:parse-json line)
               (error () (return-from handle-merge-mcp-json-line
                           (j:encode-json (%rpc-error nil -32700 "Parse error")))))))
    (let ((reply (dispatch-merge-mcp-request req)))
      (when reply (j:encode-json reply)))))

(defun run-merge-train-mcp-stdio (&key (in-stream *standard-input*) (out-stream *standard-output*))
  "Run standalone headless Merge Master MCP server over stdio until EOF."
  (let ((*standard-output* *error-output*)
        (*trace-output* *error-output*))
    (loop for line = (read-line in-stream nil nil)
          while line
          when (plusp (length (string-trim '(#\Space #\Tab #\Return #\Newline) line)))
            do (let ((reply (handler-case (handle-merge-mcp-json-line line)
                              (error (e) (j:encode-json (%rpc-error nil -32603 (princ-to-string e)))))))
                 (when reply
                   (write-line reply out-stream)
                   (finish-output out-stream)))))
  0)

;;; ---------------------------------------------------------------------------
;;; Standalone CLI Entrypoint
;;; ---------------------------------------------------------------------------

(defun %flag-value (args flag &optional default)
  (let ((pos (position flag args :test #'string=)))
    (if (and pos (< (1+ pos) (length args)))
        (nth (1+ pos) args)
        default)))

(defun run-merge-train-cli (argv &key (out *standard-output*))
  "Execute Merge Master CLI commands (scan, overlaps, status, enqueue, claim, release, reorder) or --mcp."
  (when (or (null argv) (member "--help" argv :test #'string=) (member "-h" argv :test #'string=))
    (format out "Usage: generix-merge-train [--mcp | <command> ...]~%")
    (format out "Commands:~%")
    (format out "  scan <repo> [--json]~%")
    (format out "  overlaps <repo> [--json]~%")
    (format out "  status [repo] [--json]~%")
    (format out "  enqueue <repo> <worktree> <branch> [--agent ID] [--gate CMD] [--note TEXT] [--json]~%")
    (format out "  claim <repo> [--agent ID] [--json]~%")
    (format out "  release <entry-id> [--status STATUS] [--note TEXT] [--json]~%")
    (format out "  reorder <entry-id> <promote|demote|hold|remove> [--json]~%")
    (return-from run-merge-train-cli 0))
  (when (member "--mcp" argv :test #'string=)
    (return-from run-merge-train-cli (run-merge-train-mcp-stdio :out-stream out)))
  (let* ((cmd (first argv))
         (rest-args (rest argv))
         (json-p (not (null (member "--json" rest-args :test #'string=))))
         (pos-args (loop with skip = nil
                         with acc = nil
                         for a in rest-args
                         do (cond (skip (setf skip nil))
                                  ((member a '("--agent" "--gate" "--note" "--status" "--store") :test #'string=)
                                   (setf skip t))
                                  ((string= a "--json") nil)
                                  (t (push a acc)))
                         finally (return (nreverse acc))))
         (store (%flag-value rest-args "--store"))
         (*merge-train-store-path* (or store *merge-train-store-path*)))
    (cond
      ((string= cmd "scan")
       (let* ((repo (or (first pos-args) (namestring (uiop:getcwd))))
              (rows (scan-repo-worktrees repo)))
         (if json-p
             (write-line (j:encode-json (j:json-object "worktrees" (map 'vector #'%plist->json rows))) out)
             (dolist (w rows)
               (format out "~A  ~A  +~D/-~D  dirty=~D  (~D files)~%"
                       (getf w :branch) (getf w :path) (getf w :ahead) (getf w :behind)
                       (getf w :dirty-count) (length (getf w :touched-files)))))))
      ((string= cmd "overlaps")
       (let* ((repo (or (first pos-args) (namestring (uiop:getcwd))))
              (rows (compute-worktree-overlaps (scan-repo-worktrees repo))))
         (if json-p
             (write-line (j:encode-json (j:json-object "overlaps" (map 'vector #'%plist->json rows))) out)
             (if rows
                 (dolist (o rows)
                   (format out "~A  ->  ~{~A~^, ~}~%" (getf o :file) (getf o :worktrees)))
                 (format out "No file overlaps.~%")))))
      ((string= cmd "status")
       (let ((rows (merge-queue-list (first pos-args))))
         (if json-p
             (write-line (j:encode-json (j:json-object "queue" (map 'vector #'%plist->json rows))) out)
             (if rows
                 (dolist (e rows)
                   (format out "~A  [~(~A~)]  ~A  ~A~@[  (~A)~]~%"
                           (getf e :id) (getf e :status) (getf e :branch) (getf e :repo)
                           (when (%nonempty (getf e :note)) (getf e :note))))
                 (format out "Merge train empty.~%")))))
      ((string= cmd "enqueue")
       (unless (>= (length pos-args) 3) (error "Usage: enqueue <repo> <worktree> <branch>"))
       (let ((e (merge-queue-enqueue (first pos-args) (second pos-args) (third pos-args)
                                     :agent-id (%flag-value rest-args "--agent")
                                     :gate-command (%flag-value rest-args "--gate")
                                     :note (%flag-value rest-args "--note"))))
         (write-line (j:encode-json (%plist->json e)) out)))
      ((string= cmd "claim")
       (let* ((repo (or (first pos-args) (namestring (uiop:getcwd))))
              (e (merge-queue-claim-next repo :agent-id (%flag-value rest-args "--agent"))))
         (write-line (j:encode-json (j:json-object "entry" (%plist->json e))) out)))
      ((string= cmd "release")
       (unless (first pos-args) (error "Usage: release <entry-id> [--status STATUS] [--note TEXT]"))
       (let ((e (merge-queue-release (first pos-args)
                                     :status (%choice (%flag-value rest-args "--status" "queued") *train-statuses*)
                                     :note (%flag-value rest-args "--note"))))
         (write-line (j:encode-json (j:json-object "entry" (%plist->json e))) out)))
      ((string= cmd "reorder")
       (unless (>= (length pos-args) 2) (error "Usage: reorder <entry-id> <promote|demote|hold|remove>"))
       (let* ((id (first pos-args))
              (changed (ecase (%choice (second pos-args) '(:promote :demote :hold :remove))
                         (:promote (merge-queue-promote id))
                         (:demote (merge-queue-demote id))
                         (:hold (merge-queue-toggle-hold id))
                         (:remove (merge-queue-remove id)))))
         (write-line (j:encode-json (j:json-object "changed" (j:json-bool changed))) out)))
      (t (error "Unknown merge-train command ~S" cmd)))
    (finish-output out)
    0))
