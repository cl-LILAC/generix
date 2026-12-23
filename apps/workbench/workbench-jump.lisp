(in-package #:generix.workbench)

;;; ---------------------------------------------------------------------------
;;; Workbench Unified Command & File Palette (Ctrl+P / Ctrl+Shift+P),
;;; Workspace Root + File Index, Recent Files, Inline Waiting-Agent Attention
;;; Strip, and Session State Persistence
;;; ---------------------------------------------------------------------------

(defvar *workbench-state-path* nil
  "Optional override pathname for persisted Workbench UI state.
When NIL, uses XDG_CONFIG_HOME/generix/workbench-state.sexp.")

(defvar *workbench-workspace-root* nil
  "Optional override directory pathname for Workbench project file indexing.
When NIL, resolves lazily to the current working directory or Generix system root.")

(defvar *workbench-recent-files* nil
  "Most-recently-opened file namestrings in the Workbench (newest first, up to 24).")

(defparameter *workbench-recent-files-limit* 24
  "Maximum number of recent file paths retained in *WORKBENCH-RECENT-FILES*.")

(defparameter *workspace-file-index-limit* 1500
  "Maximum number of project files collected per workspace root scan.")

(defparameter *workspace-skip-dirs*
  '(".git" "build" ".cache" "node_modules" ".hg" ".svn" "__pycache__" ".tox" ".venv")
  "Directory basenames skipped during workspace file indexing.")

(defparameter *workspace-skip-exts*
  '("fasl" "o" "so" "a" "pyc" "pyo" "class" "dylib" "dll" "exe" "elc" "dx64fsl" "lx64fsl")
  "File extensions skipped during workspace file indexing.")

(defvar *workspace-file-index* nil
  "Cached list of (REL-PATH . FULL-NAMESTRING) for *WORKSPACE-FILE-INDEX-ROOT*.")

(defvar *workspace-file-index-root* :unindexed
  "Namestring of the workspace root currently cached in *WORKSPACE-FILE-INDEX*, or :UNINDEXED.")

;;; ---------------------------------------------------------------------------
;;; Workspace Root, Cached Project File Index & Recent Files
;;; ---------------------------------------------------------------------------

(defun workbench-workspace-root ()
  "Return the active Workbench workspace root as a directory pathname."
  (uiop:ensure-directory-pathname
   (or *workbench-workspace-root*
       (ignore-errors (uiop:getcwd))
       (ignore-errors (asdf:system-source-directory :generix))
       (user-homedir-pathname))))

(defun set-workbench-workspace-root (path &optional app)
  "Switch the Workbench workspace root to PATH (or NIL for default) and invalidate the file index."
  (setf *workbench-workspace-root*
        (when path
          (let ((dir (uiop:ensure-directory-pathname path)))
            (or (ignore-errors (truename dir)) dir)))
        *workspace-file-index* nil
        *workspace-file-index-root* :unindexed)
  (let ((root (workbench-workspace-root)))
    (when app
      (status app (format nil "Workspace root: ~A" (namestring root))))
    root))

(defun %workspace-skip-file-p (path)
  (let* ((name (or (file-namestring path) ""))
         (type (pathname-type path))
         (len (length name)))
    (or (zerop len)
        (and (>= len 2) (char= (char name 0) #\.) (char= (char name 1) #\#))
        (char= (char name (1- len)) #\~)
        (and (stringp type)
             (member type *workspace-skip-exts* :test #'string-equal)))))

(sb-alien:define-alien-routine ("fnmatch" %workspace-fnmatch) sb-alien:int
  (pattern sb-alien:c-string) (name sb-alien:c-string) (flags sb-alien:int))

(defun workspace-ignore-rules (dir inherited)
  "Read a bounded subset of .gitignore. Later and deeper rules take precedence."
  (let ((path (concatenate 'string dir ".gitignore")) (rules inherited))
    (ignore-errors
      (let ((stat (sb-posix:lstat path)))
        (when (and (sb-posix:s-isreg (sb-posix:stat-mode stat))
                   (<= (sb-posix:stat-size stat) 65536))
          (with-open-file (in (sb-ext:parse-native-namestring path) :external-format :utf-8)
            (loop repeat 256 for line = (read-line in nil) while line
                  for raw = (string-right-trim '(#\Return #\Space) line)
                  for keep = (uiop:string-prefix-p "!" raw)
                  for spec = (if keep (subseq raw 1) raw)
                  for glob = (string-right-trim "/" spec)
                  unless (or (zerop (length glob)) (uiop:string-prefix-p "#" raw))
                    do (push (list (string-left-trim "/" glob)
                                   (and (position #\/ glob) (length dir))
                                   (not (equal spec glob)) keep)
                             rules))))))
    rules))

(defun workspace-ignored-p (rules name full directory-p)
  (loop for (glob base dir-only keep) in rules
        when (and (or (not dir-only) directory-p)
                  ;; FNM_PATHNAME keeps '*' within a path component.
                  (zerop (%workspace-fnmatch glob (if base (subseq full base) name) 1)))
          return (not keep)))

(defun scan-workspace-files (root limit)
  "Build a private breadth-first index. Bound visits even on empty or ignored trees.
Skip links and non-regular files. Never expand a whole directory into a Lisp list."
  (let* ((prefix (sb-ext:native-namestring (truename root)))
         (queue (list (list prefix nil)))
         (tail queue) (visits 0) (count 0) (results nil))
    (loop while (and queue (< count limit) (< visits 24000))
          for (dir inherited) = (pop queue)
          for rules = (workspace-ignore-rules dir inherited)
          for handle = (ignore-errors (sb-posix:opendir dir))
          do (unless queue (setf tail nil))
             (when handle
               (unwind-protect
                    (loop while (and (< count limit) (< visits 24000))
                          for entry = (sb-posix:readdir handle)
                          until (sb-alien:null-alien entry)
                          do (incf visits)
                             (let ((name (sb-posix:dirent-name entry)))
                               (unless (or (member name '("." "..") :test #'equal)
                                           (member name *workspace-skip-dirs* :test #'equal))
                                 (let* ((full (concatenate 'string dir name))
                                        (stat (ignore-errors (sb-posix:lstat full)))
                                        (mode (and stat (sb-posix:stat-mode stat)))
                                        (subdir (and mode (sb-posix:s-isdir mode))))
                                   (when (and mode (not (workspace-ignored-p rules name full subdir)))
                                     (cond
                                       (subdir
                                        (let ((cell (list (list (concatenate 'string full "/") rules))))
                                          (if tail (setf (cdr tail) cell) (setf queue cell))
                                          (setf tail cell)))
                                       ((and (sb-posix:s-isreg mode)
                                             (not (%workspace-skip-file-p
                                                   (sb-ext:parse-native-namestring full))))
                                        (push (cons (subseq full (length prefix)) full) results)
                                        (incf count))))))))
                 (sb-posix:closedir handle))))
    (values (sort results #'string< :key #'car) prefix)))

(defun refresh-workspace-file-index ()
  "Rebuild the bounded Workbench index, skipping VCS, ignored and binary artifacts."
  (multiple-value-bind (files prefix)
      (scan-workspace-files (workbench-workspace-root) *workspace-file-index-limit*)
    (setf *workspace-file-index-root* prefix *workspace-file-index* files)))

(defun %ensure-workspace-file-index ()
  "Lazily return the cached workspace file index; NEVER called during idle sync."
  (let* ((raw-root (workbench-workspace-root))
         (root (or (ignore-errors (truename raw-root)) raw-root))
         (root-ns (namestring root)))
    (unless (equal root-ns *workspace-file-index-root*)
      (refresh-workspace-file-index))
    *workspace-file-index*))

(defun %normalize-recent-path (path)
  (when path
    (let ((p (or (ignore-errors (truename path))
                 (if (pathnamep path) path (pathname path)))))
      (let ((ns (namestring p)))
        (when (plusp (length ns)) ns)))))

(defun remember-recent-path (norm)
  (when norm
    (let ((updated (cons norm (remove norm *workbench-recent-files* :test #'string=))))
      (when (> (length updated) *workbench-recent-files-limit*)
        (setf updated (subseq updated 0 *workbench-recent-files-limit*)))
      (setf *workbench-recent-files* updated))
    norm))

(defun %record-recent-path (path)
  (remember-recent-path (%normalize-recent-path path)))

(defmethod record-recent-file ((app workbench-app) path)
  (declare (ignore app))
  (%record-recent-path path))

(defmethod record-recent-file ((app null) path)
  (declare (ignore app))
  (%record-recent-path path))

;;; ---------------------------------------------------------------------------
;;; Smart Fuzzy Matching & Ranking
;;; ---------------------------------------------------------------------------

(defun %word-boundary-char-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab)
      (char= ch #\-) (char= ch #\_) (char= ch #\/)
      (char= ch #\.) (char= ch #\:) (char= ch #\()
      (char= ch #\[) (char= ch #\\)))

(defun %fuzzy-score (query text)
  "Score QUERY against TEXT (case-insensitive).
Ranking: exact (10000) > prefix (~8000) > word-boundary (~6000) > substring (~4000) > subsequence (~1000).
Returns NIL when QUERY does not match TEXT."
  (let ((qlen (length query))
        (tlen (if (stringp text) (length text) 0)))
    (cond
      ((zerop qlen) 1)
      ((> qlen tlen) nil)
      ((string-equal query text) 10000)
      ((string-equal query text :end2 qlen)
       (- 8000 (min 500 (- tlen qlen))))
      (t
       (let ((sub-pos (search query text :test #'char-equal)))
         (if sub-pos
             (let ((wb-pos (loop with start = sub-pos
                                 for pos = (search query text :start2 start :test #'char-equal)
                                 while pos
                                 when (or (zerop pos) (%word-boundary-char-p (char text (1- pos))))
                                   return pos
                                 do (setf start (1+ pos)))))
               (if wb-pos
                   (- 6000 (min 500 wb-pos) (min 300 (- tlen qlen)))
                   (- 4000 (min 500 sub-pos) (min 300 (- tlen qlen)))))
             ;; Subsequence fallback
             (loop with qi = 0
                   with first-pos = nil
                   with prev-pos = -2
                   with consec = 0
                   with boundary-hits = 0
                   for ti from 0 below tlen
                   when (char-equal (char query qi) (char text ti))
                     do (unless first-pos (setf first-pos ti))
                        (when (= ti (1+ prev-pos)) (incf consec))
                        (when (or (zerop ti) (%word-boundary-char-p (char text (1- ti))))
                          (incf boundary-hits))
                        (setf prev-pos ti)
                        (incf qi)
                   when (= qi qlen)
                     return (max 100
                                 (- (+ 1000 (* 40 consec) (* 60 boundary-hits))
                                    (min 400 first-pos)
                                    (min 400 (- ti first-pos))))
                   finally (return nil))))))))

(defun %fuzzy-subseq-p (query text)
  (not (null (%fuzzy-score query text))))

(defun %kind-boost (kind)
  (cond
    ((string= kind "MODE")     500)
    ((string= kind "PIN")      450)
    ((string= kind "RECENT")   380)
    ((string= kind "BUF")      350)
    ((string= kind "S2-AGENT") 320)
    ((string= kind "S2-TERM")  310)
    ((string= kind "S2-SPACE") 280)
    ((string= kind "S2-TAB")   270)
    ((string= kind "NOTE")     250)
    ((or (string= kind "SHELL") (string= kind "TERM")) 220)
    ((string= kind "CMD")      200)
    ((string= kind "ACT")      180)
    ((or (string= kind "SYM") (string= kind "HDR") (string= kind "LINE")) 150)
    ((string= kind "FILE")     100)
    ((string= kind "GX-CMD")    50)
    (t 0)))

(defstruct jump-item
  kind     ; "PIN" | "MODE" | "RECENT" | "BUF" | "FILE" | "S2-TERM" | "S2-AGENT" | "S2-SPACE" | "S2-TAB" | "NOTE" | "SHELL" | "TERM" | "ACT" | "CMD" | "GX-CMD" | "SYM" | "HDR" | "LINE"
  label
  detail
  action)  ; thunk of 0 args

(defun %score-jump-item (query item)
  (if (zerop (length query))
      (+ 1 (%kind-boost (jump-item-kind item)))
      (let* ((lscore (%fuzzy-score query (jump-item-label item)))
             (dscore (let ((s (%fuzzy-score query (jump-item-detail item))))
                       (and s (floor s 2))))
             (kscore (let ((s (%fuzzy-score query (jump-item-kind item))))
                       (and s (floor s 3))))
             (best (cond
                     ((and lscore dscore kscore) (max lscore dscore kscore))
                     ((and lscore dscore) (max lscore dscore))
                     ((and lscore kscore) (max lscore kscore))
                     ((and dscore kscore) (max dscore kscore))
                     (t (or lscore dscore kscore)))))
        (when best
          (+ best (%kind-boost (jump-item-kind item)))))))

;;; ---------------------------------------------------------------------------
;;; Safe Runtime Side2 Discovery & Activation (Zero Load-Order Dependency)
;;; ---------------------------------------------------------------------------

(defun %s2-sym (pkg-name sym-name)
  (let ((pkg (find-package pkg-name)))
    (and pkg (find-symbol sym-name pkg))))

(defun %s2-call (pkg-name sym-name &rest args)
  (let ((sym (%s2-sym pkg-name sym-name)))
    (when (and sym (fboundp sym))
      (apply sym args))))

(defun %s2-val (pkg-name sym-name &optional default)
  (let ((sym (%s2-sym pkg-name sym-name)))
    (if (and sym (boundp sym))
        (symbol-value sym)
        default)))

(defun %short-text (str max-len)
  (if (not (stringp str))
      ""
      (let* ((clean (substitute-if #\Space (lambda (ch) (or (char= ch #\Newline) (char= ch #\Return) (char= ch #\Tab)))
                                   str))
             (trimmed (string-trim '(#\Space) clean)))
        (if (> (length trimmed) max-len)
            (concatenate 'string (subseq trimmed 0 (max 1 (1- max-len))) "…")
            trimmed))))

(defun %find-side2-mc-app (app)
  "Locate the active Side2 mission-control-app embedded in APP or in the session window."
  (let ((mounted (%s2-val :generix.side2-ui "*MOUNTED-CONTROLS*" nil))
        (root (and app (ui-app-root app))))
    (or (when (and mounted root)
          (dolist (view mounted)
            (when (eq (ui-root-of view) root)
              (return (%s2-call :generix.side2-ui "EMBEDDED-CONTROL" view)))))
        (let* ((sess (ignore-errors (current-session)))
               (win (and sess (fboundp 'generix.session:session-side2-win)
                         (generix.session:session-side2-win sess))))
          (when (and win (native-window-live-p win))
            (native-window-app win))))))

(defun %open-side2-workspace (app)
  "Switch Workbench to :side2 mode if registered, else open Side2 Mission Control.
Returns the live mission-control-app if available."
  (if (find-workbench-mode :side2)
      (progn
        (select-mode app :side2)
        (%find-side2-mc-app app))
      (let ((win (ignore-errors (invoke-command 'open-side2-mission-control nil))))
        (or (and win (typep win 'native-lisp-window) (native-window-app win))
            (%find-side2-mc-app app)))))

(defun %activate-side2-terminal (app terminal &key agent)
  (let ((mc (%open-side2-workspace app)))
    (when mc
      (cond
        (terminal
         (let ((tc-sym (%s2-sym :generix.side2-ui "TERM-CHOICE"))
               (lt-sym (%s2-sym :generix.side2-ui "LAST-TAB"))
               (term-tab (%s2-val :generix.side2-ui "*TERMINAL-TAB*" 4))
               (tabs (%s2-call :generix.side2-ui "WIDGET" mc :tabs)))
           (when (and tc-sym (slot-exists-p mc tc-sym))
             (setf (slot-value mc tc-sym) terminal))
           (when tabs
             (setf (ui-selected-index tabs) term-tab))
           (when (and lt-sym (slot-exists-p mc lt-sym))
             (setf (slot-value mc lt-sym) term-tab))
           (ignore-errors (%s2-call :generix.side2-ui "REFRESH-TERMINAL" mc))
           (ignore-errors (%s2-call :generix.side2-ui "FOCUS-TERMINAL" mc))))
        (agent
         (let ((tabs (%s2-call :generix.side2-ui "WIDGET" mc :tabs)))
           (when tabs (setf (ui-selected-index tabs) 0))
           (ignore-errors (%s2-call :generix.side2-ui "DESCRIBE-SELECTION" mc agent)))))))
  t)

(defun %activate-side2-space (app space)
  (ignore-errors (%s2-call :generix.side2 "SIDE2-SELECT-SPACE" space))
  (let ((mc (%open-side2-workspace app)))
    (when mc
      (ignore-errors (%s2-call :generix.side2-ui "PICK-TREE-ROW" mc space))))
  t)

(defun %activate-side2-tab (app tab)
  (ignore-errors (%s2-call :generix.side2 "SIDE2-SELECT-TAB" tab))
  (let ((mc (%open-side2-workspace app)))
    (when mc
      (ignore-errors (%s2-call :generix.side2-ui "PICK-TREE-ROW" mc tab))
      (let* ((panes (%s2-call :generix.side2 "SIDE2-TAB-PANES" tab))
             (pane (or (find-if (lambda (p) (%s2-call :generix.side2 "SIDE2-PANE-ACTIVE-P" p)) panes)
                       (first panes)))
             (term (and pane (%s2-call :generix.side2 "SIDE2-PANE-TERMINAL" pane)))
             (tc-sym (%s2-sym :generix.side2-ui "TERM-CHOICE")))
        (when (and term tc-sym (slot-exists-p mc tc-sym))
          (setf (slot-value mc tc-sym) term)))))
  t)

(defun %toggle-side2-terminal-focus-cmd (app)
  (let ((mc (or (%find-side2-mc-app app) (%open-side2-workspace app))))
    (if mc
        (progn
          (%s2-call :generix.side2-ui "TOGGLE-SIDE2-TERMINAL-FOCUS" mc)
          t)
        (progn
          (status app "Side2 Mission Control is not active")
          nil))))

(defun %side2-dialog-cmd (app sym-name)
  (let ((mc (or (%find-side2-mc-app app) (%open-side2-workspace app))))
    (if mc
        (let ((sym (%s2-sym :generix.side2-ui sym-name)))
          (if (and sym (fboundp sym))
              (progn
                (unless (or (eq :side2 (workbench-mode app))
                            (eq :side2 (workbench-split-mode app)))
                  (%open-side2-workspace app))
                (funcall sym mc)
                t)
              (progn
                (status app "Side2 dialog module is not loaded")
                nil)))
        (progn
          (status app "Side2 Mission Control is not active")
          nil))))

(defun %rename-side2-terminal-cmd (app)
  "Open the inline rename bar for the active Side2 Space, Tab, or Terminal (switching to Side2 if needed)."
  (let ((mc (or (%find-side2-mc-app app) (%open-side2-workspace app))))
    (if mc
        (let ((sym (or (%s2-sym :generix.side2-ui "SIDE2-BEGIN-RENAME-TARGET")
                       (%s2-sym :generix.side2-ui "SIDE2-BEGIN-RENAME-TERMINAL"))))
          (if (and sym (fboundp sym))
              (progn
                (unless (or (eq :side2 (workbench-mode app))
                            (eq :side2 (workbench-split-mode app)))
                  (%open-side2-workspace app))
                (funcall sym mc)
                t)
              (progn
                (status app "Side2 terminal rename is unavailable in this build")
                nil)))
        (progn
          (status app "Side2 Mission Control is not active")
          nil))))

(defun %collect-side2-candidates (app add-fn)
  "Discover live Side2 terminals, agents, spaces, and tabs without load-order dependencies."
  (let ((daemons (ignore-errors (%s2-call :generix.side2 "SIDE2-DAEMONS"))))
    (dolist (daemon daemons)
      (when (ignore-errors (%s2-call :generix.side2 "SIDE2-DAEMON-LIVE-P" daemon))
        (let* ((ep (%s2-call :generix.side2 "SIDE2-DAEMON-ENDPOINT" daemon))
               (host (or (and ep (%s2-call :generix.side2 "ENDPOINT-NAME" ep))
                         (format nil "daemon-~A" (%s2-call :generix.side2 "SIDE2-DAEMON-ID" daemon)))))
          ;; Live Side2 Agents
          (dolist (agent (%s2-call :generix.side2 "SIDE2-DAEMON-AGENTS" daemon))
            (let* ((ag agent)
                   (aname (or (%s2-call :generix.side2 "SIDE2-AGENT-NAME" ag)
                              (format nil "Agent #~A" (%s2-call :generix.side2 "SIDE2-OBJECT-ID" ag))))
                   (astate (%s2-call :generix.side2 "SIDE2-AGENT-STATE" ag))
                   (st-lbl (or (%s2-call :generix.side2 "AGENT-STATE-LABEL" astate)
                               (string-downcase (princ-to-string astate))))
                   (adetail (%s2-call :generix.side2 "SIDE2-AGENT-DETAIL" ag))
                   (aterm (%s2-call :generix.side2 "SIDE2-AGENT-TERMINAL" ag))
                   (custom (and aterm (%s2-call :generix.side2-ui "SIDE2-TERMINAL-CUSTOM-NAME" aterm)))
                   (has-custom (and (stringp custom) (plusp (length custom))))
                   (label (if has-custom custom aname))
                   (base-detail (if (and (stringp adetail) (plusp (length adetail)))
                                    (format nil "~A · ~A · @~A" st-lbl (%short-text adetail 36) host)
                                    (format nil "~A · @~A" st-lbl host)))
                   (detail (if has-custom
                               (format nil "~A · ~A" aname base-detail)
                               base-detail)))
              (funcall add-fn "S2-AGENT" label detail
                       (lambda () (%activate-side2-terminal app aterm :agent ag)))))
          ;; Live Side2 Terminals
          (dolist (term (%s2-call :generix.side2 "SIDE2-DAEMON-TERMINALS" daemon))
            (let* ((tm term)
                   (tid (%s2-call :generix.side2 "SIDE2-OBJECT-ID" tm))
                   (ag (%s2-call :generix.side2 "SIDE2-TERMINAL-AGENT" tm))
                   (pane (%s2-call :generix.side2 "SIDE2-TERMINAL-PANE" tm))
                   (aname (and ag (%s2-call :generix.side2 "SIDE2-AGENT-NAME" ag)))
                   (astate (and ag (%s2-call :generix.side2 "SIDE2-AGENT-STATE" ag)))
                   (pname (and pane (%s2-call :generix.side2 "SIDE2-PANE-NAME" pane)))
                   (pcwd (and pane (%s2-call :generix.side2 "SIDE2-PANE-CWD" pane)))
                   (alive (%s2-call :generix.side2 "SIDE2-TERMINAL-ALIVE-P" tm))
                   (custom (%s2-call :generix.side2-ui "SIDE2-TERMINAL-CUSTOM-NAME" tm))
                   (display (%s2-call :generix.side2-ui "SIDE2-TERMINAL-DISPLAY-NAME" tm))
                   (has-custom (and (stringp custom) (plusp (length custom))))
                   (default-label (cond
                                    ((and (stringp aname) (plusp (length aname)))
                                     (format nil "~A (term #~A)" aname tid))
                                    ((and (stringp pname) (plusp (length pname)))
                                     (format nil "~A (term #~A)" pname tid))
                                    (t (format nil "Terminal #~A" tid))))
                   (orig-ref (cond
                               ((and (stringp aname) (plusp (length aname))) aname)
                               ((and (stringp pname) (plusp (length pname)))
                                (format nil "~A #~A" pname tid))
                               (t (format nil "term #~A" tid))))
                   (label (cond
                            (has-custom custom)
                            ((and (stringp display) (plusp (length display))) display)
                            (t default-label)))
                   (state-str (if astate
                                  (or (%s2-call :generix.side2 "AGENT-STATE-LABEL" astate)
                                      (string-downcase (princ-to-string astate)))
                                  (if alive "alive" "exited")))
                   (base-detail (if (and (stringp pcwd) (plusp (length pcwd)))
                                    (format nil "~A · ~A · @~A" state-str (%short-text pcwd 32) host)
                                    (format nil "~A · @~A" state-str host)))
                   (detail (if (or has-custom
                                   (and (stringp display) (plusp (length display))
                                        (not (search orig-ref display :test #'char-equal))))
                               (format nil "~A · ~A" orig-ref base-detail)
                               base-detail)))
              (funcall add-fn "S2-TERM" label detail
                       (lambda () (%activate-side2-terminal app tm :agent ag)))))
          ;; Live Side2 Spaces & Tabs
          (dolist (space (%s2-call :generix.side2 "SIDE2-DAEMON-SPACES" daemon))
            (let* ((sp space)
                   (sname (or (%s2-call :generix.side2 "SIDE2-SPACE-NAME" sp)
                              (format nil "Space #~A" (%s2-call :generix.side2 "SIDE2-OBJECT-ID" sp))))
                   (scwd (%s2-call :generix.side2 "SIDE2-SPACE-CWD" sp)))
              (funcall add-fn "S2-SPACE" sname
                       (if (and (stringp scwd) (plusp (length scwd)))
                           (format nil "~A · @~A" (%short-text scwd 36) host)
                           (format nil "@~A" host))
                       (lambda () (%activate-side2-space app sp)))
              (dolist (tab (%s2-call :generix.side2 "SIDE2-SPACE-TABS" sp))
                (let* ((tb tab)
                       (tname (or (%s2-call :generix.side2 "SIDE2-TAB-TITLE" tb)
                                  (format nil "Tab #~A" (%s2-call :generix.side2 "SIDE2-OBJECT-ID" tb)))))
                  (funcall add-fn "S2-TAB" tname
                           (format nil "~A · @~A" sname host)
                           (lambda () (%activate-side2-tab app tb))))))))))))

;;; ---------------------------------------------------------------------------
;;; Buffer Symbols (@) & Go-To-Line (:) Helpers
;;; ---------------------------------------------------------------------------

(defun %active-editor-view (app)
  (let* ((active-mode (if (and (workbench-split-open-p app)
                               (eq (workbench-focused-split app) :secondary))
                          (workbench-split-mode app)
                          (workbench-mode app)))
         (nview (widget app :note-view)))
    (if (and (eq :notes active-mode) nview (ui-visible-p nview) (slot-boundp nview 'buffer))
        nview
        (let ((code (workbench-code app)))
          (when (and code (slot-boundp code 'buffer))
            code)))))

(defun %jump-to-buffer-line (app view line-1based)
  (when (and view (slot-boundp view 'buffer))
    (let* ((buf (code-buffer view))
           (lines (ed:buffer-lines buf))
           (max-idx (max 0 (1- (length lines))))
           (target-idx (max 0 (min max-idx (1- line-1based)))))
      (if (eq view (workbench-code app))
          (unless (eq :code (workbench-mode app)) (select-mode app :code))
          (unless (eq :notes (workbench-mode app)) (select-mode app :notes)))
      (setf (ed:buffer-cursor-line buf) target-idx
            (ed:buffer-cursor-col buf) 0)
      (reveal-cursor view)
      (ui-focus (ui-app-root app) view)
      (status app (format nil "~A · line ~D" (ed:buffer-name buf) (1+ target-idx)))
      t)))

(defparameter *symbol-def-prefixes*
  '(("(defun "                 . "defun")
    ("(defmethod "             . "defmethod")
    ("(defclass "              . "defclass")
    ("(defstruct "             . "defstruct")
    ("(defmacro "              . "defmacro")
    ("(defvar "                . "defvar")
    ("(defparameter "          . "defparameter")
    ("(defconstant "           . "defconstant")
    ("(defgeneric "            . "defgeneric")
    ("(define-command "        . "define-command")
    ("(define-setting "        . "define-setting")
    ("(define-protocol "       . "define-protocol")
    ("(define-application "    . "define-application")
    ("(define-workbench-mode " . "define-workbench-mode")
    ("(define-workbench-drawer " . "define-workbench-drawer")))

(defun %extract-def-symbol-name (line start)
  "Extract the symbol name from LINE beginning at START (after '(def... ')."
  (let* ((len (length line))
         (i (loop for p from start below len
                  while (member (char line p) '(#\Space #\Tab))
                  finally (return p))))
    (when (< i len)
      (if (char= (char line i) #\()
          ;; Handle (setf name) or (struct-name (:options ...))
          (let* ((inner-start (1+ i))
                 (end-paren (position #\) line :start inner-start)))
            (if (and (>= (- len inner-start) 5)
                     (string-equal "setf " line :start2 inner-start :end2 (+ inner-start 5)))
                (let ((close (or end-paren len)))
                  (string-trim '(#\Space #\Tab) (subseq line i (min len (1+ close)))))
                (let ((tok-end (or (position-if (lambda (ch) (member ch '(#\Space #\Tab #\( #\) #\;)))
                                                line :start inner-start)
                                   len)))
                  (when (> tok-end inner-start)
                    (subseq line inner-start tok-end)))))
          (let ((tok-end (or (position-if (lambda (ch) (member ch '(#\Space #\Tab #\( #\) #\;)))
                                          line :start i)
                             len)))
            (when (> tok-end i)
              (subseq line i tok-end)))))))

(defun %collect-buffer-symbol-candidates (app)
  (let ((view (%active-editor-view app))
        (out nil))
    (when view
      (let* ((buf (code-buffer view))
             (lines (ed:buffer-lines buf)))
        (loop for idx from 0 below (length lines)
              for raw = (aref lines idx)
              for trimmed = (string-left-trim '(#\Space #\Tab) raw)
              for tlen = (length trimmed)
              when (plusp tlen) do
                (cond
                  ;; Top-level Lisp definitions
                  ((char= (char trimmed 0) #\()
                   (dolist (entry *symbol-def-prefixes*)
                     (let* ((pref (car entry))
                            (plen (length pref)))
                       (when (and (> tlen plen)
                                  (string-equal pref trimmed :end2 plen))
                         (let ((sym-name (%extract-def-symbol-name trimmed plen))
                               (line-num (1+ idx))
                               (kind-name (cdr entry))
                               (target-view view))
                           (when (and sym-name (plusp (length sym-name)))
                             (push (make-jump-item
                                    :kind "SYM"
                                    :label sym-name
                                    :detail (format nil "~A · line ~D" kind-name line-num)
                                    :action (lambda () (%jump-to-buffer-line app target-view line-num)))
                                   out)))
                         (return)))))
                  ;; Markdown headings (# .. ###### followed by space)
                  ((char= (char trimmed 0) #\#)
                   (let ((hashes (loop for p from 0 below (min 6 tlen)
                                       while (char= (char trimmed p) #\#)
                                       count t)))
                     (when (and (plusp hashes)
                                (< hashes tlen)
                                (char= (char trimmed hashes) #\Space))
                       (let ((heading (string-trim '(#\Space #\Tab #\#) (subseq trimmed hashes)))
                             (line-num (1+ idx))
                             (target-view view))
                         (when (plusp (length heading))
                           (push (make-jump-item
                                  :kind "HDR"
                                  :label heading
                                  :detail (format nil "H~D · line ~D" hashes line-num)
                                  :action (lambda () (%jump-to-buffer-line app target-view line-num)))
                                 out))))))))))
    (nreverse out)))

(defun %collect-line-jump-candidates (app query)
  (let* ((view (%active-editor-view app))
         (buf (and view (code-buffer view)))
         (lines (and buf (ed:buffer-lines buf)))
         (total (if lines (length lines) 0))
         (parsed (when (plusp (length query))
                   (ignore-errors (parse-integer query :junk-allowed t)))))
    (cond
      ((null buf)
       (list (make-jump-item :kind "LINE" :label "No active buffer" :detail "" :action (lambda () nil))))
      ((and (integerp parsed) (plusp parsed))
       (let* ((target (max 1 (min (max 1 total) parsed)))
              (preview (if (plusp total) (%short-text (aref lines (1- target)) 44) ""))
              (target-view view))
         (list (make-jump-item
                :kind "LINE"
                :label (format nil "Go to line ~D" target)
                :detail (format nil "~A (1..~D) · ~A" (ed:buffer-name buf) total preview)
                :action (lambda () (%jump-to-buffer-line app target-view target))))))
      (t
       (let ((cur (1+ (ed:buffer-cursor-line buf)))
             (target-view view))
         (list (make-jump-item
                :kind "LINE"
                :label (format nil "Type line number (1..~D)" (max 1 total))
                :detail (format nil "~A · currently line ~D" (ed:buffer-name buf) cur)
                :action (lambda () (%jump-to-buffer-line app target-view cur)))))))))

;;; ---------------------------------------------------------------------------
;;; Command Catalog (> prefix / Ctrl+Shift+P) & Universal Candidates
;;; ---------------------------------------------------------------------------

(defun %apply-font-scale-safe (app px)
  (if (fboundp 'workbench-apply-font-scale)
      (funcall 'workbench-apply-font-scale app px)
      (progn
        (setf (setting-value :ui-font-size :by :workbench) (max 9 (min 22 px)))
        (ed:editor-set-font-size (workbench-code app) px)
        (refresh-zoom-label (workbench-code app))
        (ui-invalidate (ui-app-root app) :layout t))))

(defun %switch-theme-safe (app theme-kw label)
  (handler-case
      (progn
        (generix.theme:switch-theme theme-kw)
        (status app (format nil "Theme: ~A" label))
        t)
    (error (c) (status app (princ-to-string c)) nil)))

(defun %collect-command-candidates (app)
  (let ((out nil))
    (flet ((cmd (label detail thunk)
             (push (make-jump-item :kind "CMD" :label label :detail (or detail "") :action thunk) out)))
      ;; Editor & File commands
      (cmd "Open File…" "Buffers Drawer"
           (lambda ()
             (select-mode app :code)
             (show-drawer app :buffers)
             (when (widget app :path)
               (ui-focus (ui-app-root app) (widget app :path)))))
      (cmd "Save Buffer" "Ctrl+S"
           (lambda ()
             (let ((view (%active-editor-view app)))
               (when view
                 (handler-case
                     (let ((saved (save-document app (code-buffer view))))
                       (when saved (status app (format nil "Saved ~A" saved))))
                   (error (c) (status app (princ-to-string c))))))))
      (cmd "New Scratch Buffer" "Editor"
           (lambda ()
             (select-buffer app (ed:make-editor-buffer
                                 :name (format nil "scratch-~D" (1+ (length (documents app))))))
             (focus-workspace app)))
      (cmd "Evaluate Form" "Ctrl+Enter"
           (lambda () (select-mode app :code) (workbench-evaluate app :form)))
      (cmd "Evaluate Buffer" "Ctrl+Shift+Enter"
           (lambda () (select-mode app :code) (workbench-evaluate app :buffer)))
      (cmd "Toggle Eval Target (Sandbox / Live)" "Editor"
           (lambda ()
             (setf (run-target app) (if (eq (run-target app) :sandbox) :live :sandbox))
             (update-header app)
             (status app (format nil "Eval target: ~A" (run-target app)))))
      (cmd "Toggle Line Wrap" ":wrap / :nowrap"
           (lambda ()
             (let ((next (not (ed:editor-line-wrap-p))))
               (setf (setting-value :editor-line-wrap :by :workbench) next)
               (when (workbench-code app) (ui-invalidate (workbench-code app) :layout t))
               (when (widget app :note-view) (ui-invalidate (widget app :note-view) :layout t))
               (status app (if next "Line wrap enabled" "Line wrap disabled")))))
      (cmd "Send to glish" "Ctrl+Shift+G"
           (lambda () (send-to-lisp-shell app)))
      (cmd "Jump to Buffer Symbol (@)" "Ctrl+P @"
           (lambda () (open-quick-jump app "@ ")))
      (cmd "Go to Line (:)" "Ctrl+P :"
           (lambda () (open-quick-jump app ":")))

      ;; Layout & Chrome commands
      (cmd "Toggle Mode Rail" "Ctrl+Shift+\\"
           (lambda () (toggle-rail app)))
      (cmd "Toggle Slim Rail" "Ctrl+Alt+B"
           (lambda () (toggle-slim-rail app)))
      (cmd "Cycle Mode Rail (Full / Slim / Hidden)" "Right-click RAIL"
           (lambda () (cycle-rail-mode app)))
      (cmd "Toggle REPL in Mode Rail" "Show/hide legacy :repl rail button"
           (lambda ()
             (let ((next (not (workbench-show-repl-in-rail-p))))
               (when (find-setting :workbench-show-repl-in-rail)
                 (setf (setting-value :workbench-show-repl-in-rail :by :workbench) next))
               (sync-repl-rail-visibility app)
               (status app (if next "REPL shown in mode rail" "REPL hidden from mode rail")))))
      (cmd "Toggle Context Drawer" "Ctrl+\\"
           (lambda () (toggle-drawer app)))
      (cmd "Toggle Notes Sidebar" "Alt+P"
           (lambda () (select-mode app :notes) (toggle-notes-sidebar app)))
      (cmd "Toggle Zen Mode" "F11"
           (lambda () (toggle-zen-mode app)))
      (cmd "Pin / Unpin Current" "Rail Dock"
           (lambda () (pin-current-context app)))
      (cmd "Pop Out / Dock Super-Workbench" "Float / Tile"
           (lambda ()
             (if (overlay-p app)
                 (dock-super-workbench nil)
                 (pop-out-super-workbench nil))))

      ;; Workspace Split commands
      (let ((primary (workbench-mode app)))
        (dolist (spec (published-modes app))
          (let ((id (extension-id spec))
                (lbl (extension-label spec)))
            (unless (eq id primary)
              (cmd (format nil "Split Right: ~A" lbl)
                   "Side-by-side workspace split"
                   (lambda () (workbench-split-open app id :direction :right)))
              (cmd (format nil "Split Below: ~A" lbl)
                   "Stacked top/bottom workspace split"
                   (lambda () (workbench-split-open app id :direction :below)))))))
      (cmd "Focus Other Split" "Ctrl+Alt+O"
           (lambda ()
             (unless (workbench-split-focus-other app)
               (status app "No active workspace split"))))
      (cmd "Swap Split Panes" "Ctrl+Alt+X"
           (lambda ()
             (unless (workbench-split-swap app)
               (status app "No active workspace split"))))
      (cmd "Close Split" "Ctrl+Alt+W"
           (lambda ()
             (unless (workbench-split-close app)
               (status app "No active workspace split"))))

      ;; Modes & Notes & Side2
      (cmd "Open Settings" "Ctrl+7 / Ctrl+,"
           (lambda () (select-mode app :settings)))
      (cmd "Open Docs & Shortcuts" "Ctrl+4"
           (lambda () (display-docs app :keymaps :clear-filter t)))
      (cmd "New Note" "Notes"
           (lambda () (select-mode app :notes) (new-note app)))
      (cmd "Sync Notes Now" "Notes"
           (lambda () (select-mode app :notes) (sync-notes-now app)))
      (cmd "Toggle Side2 Terminal Focus" "Side2 · Ctrl+Shift+F"
           (lambda () (%toggle-side2-terminal-focus-cmd app)))
      (cmd "Side2: Rename Space / Tab / Terminal…" "Side2 · F2"
           (lambda () (%rename-side2-terminal-cmd app)))
      (cmd "Side2: Add Space / Tab / Agent…" "Side2 · Ctrl+N"
           (lambda () (%side2-dialog-cmd app "SIDE2-OPEN-ADD-DIALOG")))
      (cmd "Side2: Delete Shell / Tab / Space…" "Side2 · Ctrl+Shift+D"
           (lambda () (%side2-dialog-cmd app "SIDE2-OPEN-DELETE-DIALOG")))
      (cmd "Open Side2 Mission Control" "Ctrl+Alt+S · Side2"
           (lambda () (%open-side2-workspace app)))

      ;; Themes
      (cmd "Switch Theme: Crimson" "Motif Crimson"
           (lambda () (%switch-theme-safe app :motif-crimson "Crimson")))
      (cmd "Switch Theme: Indigo" "Motif Indigo"
           (lambda () (%switch-theme-safe app :motif-indigo "Indigo")))
      (cmd "Switch Theme: Obsidian" "Motif Obsidian"
           (lambda () (%switch-theme-safe app :motif-obsidian "Obsidian")))
      (cmd "Switch Theme: Broica" "Motif Broica"
           (lambda () (%switch-theme-safe app :motif-broica "Broica")))
      (cmd "Switch Theme: Parchment" "Motif Parchment"
           (lambda () (%switch-theme-safe app :motif-parchment "Parchment")))

      ;; Font Scale Presets
      (cmd "Font Scale: Compact 11" "11px all elements"
           (lambda () (%apply-font-scale-safe app 11)))
      (cmd "Font Scale: Standard 13" "13px all elements"
           (lambda () (%apply-font-scale-safe app 13)))
      (cmd "Font Scale: Comfort 15" "15px all elements"
           (lambda () (%apply-font-scale-safe app 15)))
      (cmd "Font Scale: Large 18" "18px all elements"
           (lambda () (%apply-font-scale-safe app 18)))

      ;; Workspace Root & Index & State
      (cmd "Set Workspace Root" "Use active buffer directory"
           (lambda ()
             (let* ((view (%active-editor-view app))
                    (path (and view (ed:buffer-pathname (code-buffer view)))))
               (if path
                   (set-workbench-workspace-root (uiop:pathname-directory-pathname path) app)
                   (set-workbench-workspace-root (workbench-workspace-root) app)))))
      (cmd "Refresh File Index" (namestring (workbench-workspace-root))
           (lambda ()
             (let ((files (refresh-workspace-file-index)))
               (status app (format nil "Indexed ~D files in ~A"
                                   (length files) (namestring (workbench-workspace-root)))))))
      (cmd "Save Workbench State" "workbench-state.sexp"
           (lambda ()
             (let ((saved (save-workbench-state app)))
               (status app (if saved (format nil "Saved state: ~A" (file-namestring saved))
                               "Failed to save Workbench state")))))
      (cmd "Reset Workbench Settings" "Defaults (13px)"
           (lambda ()
             (when (fboundp 'workbench-reset-settings)
               (funcall 'workbench-reset-settings app)))))

    ;; Registered Generix desktop commands (list-commands)
    (dolist (cd (list-commands))
      (let* ((cname (command-name cd))
             (args (command-arg-specs cd))
             (argc (length args))
             (hint (command-keybinding-hint cd))
             (doc (or (command-documentation cd) "")))
        (when (<= argc 1)
          (push (make-jump-item
                 :kind "GX-CMD"
                 :label (string-downcase (symbol-name cname))
                 :detail (if (and (stringp hint) (plusp (length hint)))
                             (format nil "~A · ~A" hint (%short-text doc 44))
                             (%short-text doc 52))
                 :action (let ((sym cname) (n argc))
                           (lambda ()
                             (handler-case
                                 (if (zerop n)
                                     (invoke-command sym)
                                     (invoke-command sym nil))
                               (error (c) (status app (princ-to-string c)))))))
                out))))
    (nreverse out)))

(defun %collect-jump-candidates (app)
  "Collect universal Quick-Jump candidates (Pins, Modes, Buffers, Recent Files,
Notes, Side2 objects, local Shell/Terminal tabs, Workspace Files, Actions)."
  (let ((out nil)
        (seen-paths (make-hash-table :test #'equal)))
    (flet ((add (kind label detail thunk)
             (push (make-jump-item :kind kind :label label :detail (or detail "") :action thunk) out)))
      ;; 1. Pinned items
      (dolist (pin (list-workbench-pins))
        (let ((p pin))
          (add "PIN" (workbench-pin-label p)
               (format nil "~(~A~): ~A" (workbench-pin-kind p) (workbench-pin-target p))
               (lambda () (activate-workbench-pin app p)))))
      ;; 2. Modes
      (dolist (spec (published-modes app))
        (let ((id (extension-id spec)))
          (add "MODE" (extension-label spec) (or (extension-key-chord spec) "")
               (lambda () (select-mode app id)))))
      ;; 3. Open Editor buffers
      (dolist (buf (documents app))
        (let* ((b buf)
               (p (ed:buffer-pathname b))
               (ns (and p (namestring p))))
          (when ns (setf (gethash ns seen-paths) t))
          (add "BUF" (ed:buffer-name b)
               (or ns "buffer")
               (lambda ()
                 (select-buffer app b)
                 (focus-workspace app)))))
      ;; 4. Recent Files
      (dolist (rpath *workbench-recent-files*)
        (let ((rp rpath))
          (setf (gethash rp seen-paths) t)
          (add "RECENT"
               (or (file-namestring (pathname rp)) rp)
               rp
               (lambda ()
                 (handler-case
                     (progn
                       (open-document app rp)
                       (focus-workspace app))
                   (error (c) (status app (princ-to-string c))))))))
      ;; 5. Notes pages (when notebook loaded)
      (when (notes-model app)
        (let ((state (notes-model app)))
          (dolist (page (append (local-pages state) (remote-pages state)))
            (let ((pg page))
              (add "NOTE" (page-title pg) (or (page-id pg) "note")
                   (lambda ()
                     (select-mode app :notes)
                     (visit-note app pg)
                     (focus-workspace app)))))))
      ;; 6. Live Side2 Terminals, Agents, Spaces & Tabs
      (%collect-side2-candidates app #'add)
      ;; 7. Live local glish tabs
      (let ((host (%get-term-host app :lisp-shell)))
        (when host
          (loop for tab in (term-host-tabs host) for idx from 0 do
            (let ((h host) (i idx))
              (add "GLISH"
                   (%tab-display-title tab)
                   (or (term-tab-cwd tab) "")
                   (lambda ()
                     (select-mode app :lisp-shell)
                     (select-terminal-tab h i)
                     (focus-workspace app)))))))
      ;; 8. Project Files on disk under workspace root (lazy cached scan)
      (dolist (entry (%ensure-workspace-file-index))
        (let ((rel (car entry))
              (full (cdr entry)))
          (unless (gethash full seen-paths)
            (add "FILE"
                 (or (file-namestring (pathname full)) rel)
                 rel
                 (lambda ()
                   (handler-case
                       (progn
                         (open-document app full)
                         (focus-workspace app))
                     (error (c) (status app (princ-to-string c)))))))))
      ;; 9. Quick Workbench Actions
      (add "ACT" "Toggle Mode Rail" "Ctrl+Shift+\\" (lambda () (toggle-rail app)))
      (add "ACT" "Toggle Slim Icon Rail" "Ctrl+Alt+B" (lambda () (toggle-slim-rail app)))
      (add "ACT" "Toggle Context Drawer" "Ctrl+\\" (lambda () (toggle-drawer app)))
      (add "ACT" "Toggle Notes Pages Sidebar" "Alt+P" (lambda () (select-mode app :notes) (toggle-notes-sidebar app)))
      (add "ACT" "Toggle Zen Focus Mode" "F11" (lambda () (toggle-zen-mode app)))
      (add "ACT" "Pin / Unpin Current Item" "Rail Dock" (lambda () (pin-current-context app)))
      (add "ACT" "Send Selection to glish" "Ctrl+Shift+G" (lambda () (send-to-lisp-shell app)))
      (add "ACT" "Open Workbench Settings" "Ctrl+7 / Ctrl+," (lambda () (select-mode app :settings)))
      (let ((primary (workbench-mode app)))
        (dolist (spec (published-modes app))
          (let ((id (extension-id spec))
                (lbl (extension-label spec)))
            (unless (eq id primary)
              (add "ACT" (format nil "Split Right: ~A" lbl) "Workspace split"
                   (lambda () (workbench-split-open app id :direction :right)))
              (add "ACT" (format nil "Split Below: ~A" lbl) "Workspace split"
                   (lambda () (workbench-split-open app id :direction :below)))))))
      (when (workbench-split-open-p app)
        (add "ACT" "Focus Other Split" "Ctrl+Alt+O" (lambda () (workbench-split-focus-other app)))
        (add "ACT" "Swap Split Panes" "Ctrl+Alt+X" (lambda () (workbench-split-swap app)))
        (add "ACT" "Close Split" "Ctrl+Alt+W" (lambda () (workbench-split-close app)))))
    (nreverse out)))

;;; ---------------------------------------------------------------------------
;;; Quick-Jump Palette Widget & Prefix Dispatch
;;; ---------------------------------------------------------------------------

(defstruct jump-state
  app
  items            ; currently ranked & capped list of jump-item (max 12)
  selected         ; integer 0..n-1
  bar              ; quick-jump-frame (ui-vstack, visible-p nil when closed)
  badge            ; ui-badge
  input            ; quick-jump-input (ui-readline-input)
  table            ; ui-vstack of ui-chooser-row widgets (:quick-jump-results)
  viewport         ; ui-chooser-viewport
  count-label      ; ui-label
  chips            ; list of ui-chooser-chip widgets
  mode             ; :all :commands :symbols :line
  suppress-refresh)

(defvar *jump-states* (make-hash-table :test #'eq :weakness :key))
(defun %get-jump-state (app) (gethash app *jump-states*))

(defparameter *quick-jump-max-results* 12)

(defun %atlas-configured-folders ()
  "Return extra directories configured in :ATLAS-FOLDERS setting (skipping workspace root)."
  (let* ((vec (ignore-errors (setting-value :atlas-folders)))
         (root (ignore-errors (truename (workbench-workspace-root)))))
    (when (vectorp vec)
      (loop for raw across vec
            for dir = (and (stringp raw) (plusp (length raw))
                           (ignore-errors (truename (uiop:ensure-directory-pathname raw))))
            when (and dir (not (equal dir root)))
              collect dir))))

(defun %scan-atlas-folder-files (limit seen-paths)
  "Scan configured :ATLAS-FOLDERS into ((display-rel . full) ...) up to LIMIT, skipping SEEN-PATHS."
  (let ((out nil)
        (budget (max 0 limit)))
    (dolist (dir (%atlas-configured-folders))
      (when (<= budget 0) (return))
      (let* ((leaf (or (car (last (pathname-directory dir))) (namestring dir)))
             (files (scan-workspace-files dir budget)))
        (dolist (entry files)
          (let ((full (cdr entry)))
            (unless (gethash full seen-paths)
              (setf (gethash full seen-paths) t)
              (push (cons (format nil "~A/~A" leaf (car entry)) full) out)
              (decf budget))))))
    (nreverse out)))

(defun %collect-file-candidates (app)
  "Collect open buffers, recent files, workspace files, and Atlas folder files for Quick-Jump :FILES mode."
  (let ((out nil)
        (seen-paths (make-hash-table :test #'equal)))
    (flet ((add (kind label detail thunk)
             (push (make-jump-item :kind kind :label label :detail (or detail "") :action thunk) out)))
      (dolist (buf (documents app))
        (unless (and (notes-model app) (note-buffer-p app buf))
          (let* ((b buf)
                 (p (ed:buffer-pathname b))
                 (ns (and p (namestring p))))
            (when ns (setf (gethash ns seen-paths) t))
            (add "BUF" (buffer-display-name b) (or ns "unsaved buffer")
                 (lambda () (select-buffer app b) (focus-workspace app))))))
      (dolist (rpath *workbench-recent-files*)
        (unless (gethash rpath seen-paths)
          (let ((rp rpath))
            (setf (gethash rp seen-paths) t)
            (add "RECENT" (or (file-namestring (pathname rp)) rp) rp
                 (lambda ()
                   (handler-case (progn (open-document app rp) (focus-workspace app))
                     (error (c) (status app (princ-to-string c)))))))))
      (dolist (entry (%ensure-workspace-file-index))
        (let ((rel (car entry))
              (full (cdr entry)))
          (unless (gethash full seen-paths)
            (setf (gethash full seen-paths) t)
            (add "FILE" (or (file-namestring (pathname full)) rel) rel
                 (lambda ()
                   (handler-case (progn (open-document app full) (focus-workspace app))
                     (error (c) (status app (princ-to-string c)))))))))
      (dolist (entry (%scan-atlas-folder-files 512 seen-paths))
        (let ((rel (car entry))
              (full (cdr entry)))
          (add "ATLAS" (or (file-namestring (pathname full)) rel) rel
               (lambda ()
                 (handler-case (progn (open-document app full) (focus-workspace app))
                   (error (c) (status app (princ-to-string c)))))))))
    (nreverse out)))

(defun %collect-agent-candidates (app)
  "Collect live SIDE2 agents, shells, tabs, and spaces for unified Quick-Jump :AGENTS mode (# )."
  (let ((out nil))
    (flet ((add (kind label detail thunk)
             (push (make-jump-item :kind kind :label label :detail (or detail "") :action thunk) out)))
      (%collect-side2-candidates app #'add))
    (nreverse out)))

(defun %new-file-fallback-item (app query)
  "Synthesize a Quick-Jump fallback item when QUERY matches no file."
  (let ((trimmed (string-trim '(#\Space #\Tab) (or query ""))))
    (when (plusp (length trimmed))
      (multiple-value-bind (path sensible-p disp) (resolve-new-buffer-path trimmed (workbench-workspace-root))
        (declare (ignore path))
        (if sensible-p
            (make-jump-item
             :kind "NEW"
             :label (format nil "Create ~A" disp)
             :detail "Open empty buffer (writes to this path on Ctrl+S)"
             :action (lambda () (open-or-create-file app trimmed)))
            (make-jump-item
             :kind "NEW"
             :label "New untitled buffer"
             :detail (format nil "Path ~S not valid — Save As dialog prompts on Ctrl+S" trimmed)
             :action (lambda () (open-or-create-file app nil))))))))

(defparameter *workbench-palette-modes*
  '((:all      "All"     nil)
    (:commands "> Cmds"  "> ")
    (:files    "? Files" "? ")
    (:agents   "# Agts"  "# ")
    (:symbols  "@ Syms"  "@ ")
    (:line     ": Line"  ":"))
  "Filter chip modes for the Super-Workbench unified Quick-Jump, File & Agent Finder.")

(defun %parse-palette-query (raw)
  "Return (VALUES MODE QUERY) where MODE is :ALL, :COMMANDS, :FILES, :AGENTS, :SYMBOLS, or :LINE."
  (let ((trimmed (string-left-trim '(#\Space #\Tab) (or raw ""))))
    (cond
      ((and (plusp (length trimmed)) (char= (char trimmed 0) #\>))
       (values :commands (string-trim '(#\Space #\Tab) (subseq trimmed 1))))
      ((and (plusp (length trimmed)) (char= (char trimmed 0) #\?))
       (values :files (string-trim '(#\Space #\Tab) (subseq trimmed 1))))
      ((and (plusp (length trimmed)) (char= (char trimmed 0) #\#))
       (values :agents (string-trim '(#\Space #\Tab) (subseq trimmed 1))))
      ((and (plusp (length trimmed)) (char= (char trimmed 0) #\@))
       (values :symbols (string-trim '(#\Space #\Tab) (subseq trimmed 1))))
      ((and (plusp (length trimmed)) (char= (char trimmed 0) #\:))
       (values :line (string-trim '(#\Space #\Tab) (subseq trimmed 1))))
      (t
       (values :all (string-trim '(#\Space #\Tab) trimmed))))))

(defun %palette-badge-label (mode)
  (ecase mode
    (:all      "QUICK JUMP")
    (:commands "COMMANDS >")
    (:files    "FILES ?")
    (:agents   "AGENTS #")
    (:symbols  "SYMBOLS @")
    (:line     "GO TO LINE :")))

(defun %palette-kind-color (kind theme)
  (let ((k (string-upcase (or kind ""))))
    (cond
      ((member k '("FILE" "RECENT" "ATLAS" "NEW") :test #'string=) (theme-syn-num theme))
      ((member k '("CMD" "ACT") :test #'string=) (theme-syn-kw theme))
      ((member k '("SIDE2" "SPACE" "TAB") :test #'string=) (theme-ok-fg theme))
      ((member k '("BUF" "SYM" "LINE") :test #'string=) (theme-syn-def theme))
      ((member k '("NOTE" "PIN") :test #'string=) (theme-warn-fg theme))
      ((member k '("GLISH" "SHELL" "MODE") :test #'string=) (theme-syn-str theme))
      (t (theme-muted-fg theme)))))

(defun %palette-mode-accent (mode theme)
  (case mode
    (:commands (theme-syn-kw theme))
    (:files (theme-syn-num theme))
    (:agents (theme-ok-fg theme))
    (:symbols (theme-syn-def theme))
    (:line (theme-syn-num theme))
    (t nil)))

(defun %set-palette-mode (state mode)
  (let* ((input (jump-state-input state))
         (entry (assoc mode *workbench-palette-modes*))
         (prefix (or (third entry) "")))
    (multiple-value-bind (_old-mode term) (%parse-palette-query (ui-value input))
      (declare (ignore _old-mode))
      (let ((next (concatenate 'string prefix term)))
        (setf (ui-value input) next)
        (ui-text-set-caret input (length next))
        (ui-focus (ui-app-root (jump-state-app state)) input)))))

(defun %cycle-palette-mode (state &optional backwards)
  (let* ((keys (mapcar #'first *workbench-palette-modes*))
         (idx (or (position (or (jump-state-mode state) :all) keys) 0))
         (next (nth (mod (+ idx (if backwards -1 1)) (length keys)) keys)))
    (%set-palette-mode state next)))

(defun %reveal-jump-selection (state)
  (let ((vp (jump-state-viewport state)))
    (when vp
      (let* ((rh (max 25 (+ (ui-control-height) 1)))
             (y (* (jump-state-selected state) rh))
             (offset (ui-scroll-y vp))
             (h (max rh (max 0 (- (ui-h vp) 14)))))
        (setf (ui-scroll-y vp) (max 0 (min y (max offset (- (+ y rh) h)))))))))

(defun %render-jump-table (state)
  (let* ((app (jump-state-app state))
         (items (jump-state-items state))
         (sel (if items (max 0 (min (1- (length items)) (jump-state-selected state))) 0))
         (rows-box (jump-state-table state))
         (cnt (jump-state-count-label state)))
    (setf (jump-state-selected state) sel)
    (when cnt
      (setf (ui-label-text cnt) (format nil "~D match~:[es~;~]" (length items) (= 1 (length items)))))
    (ui-rebuild-children
     rows-box
     (if items
         (loop for item in items for idx from 0
               collect
               (let ((it item) (i idx))
                 (make-instance 'ui-chooser-row
                                :object it
                                :ptype 'presentation-object
                                :label (jump-item-label it)
                                :badge (format nil "[~A]" (jump-item-kind it))
                                :badge-color (lambda (theme) (%palette-kind-color (jump-item-kind it) theme))
                                :detail (jump-item-detail it)
                                :selected-p (lambda () (= i (jump-state-selected state)))
                                :action (lambda (node)
                                          (declare (ignore node))
                                          (%activate-jump-item state it)))))
         (list (make-instance 'ui-label :text "No matching candidates"))))
    (let ((vp (jump-state-viewport state)))
      (when vp
        (let* ((rh (max 25 (+ (ui-control-height) 1)))
               (want-h (max 36 (min 220 (* (max 1 (min 8 (length items))) rh)))))
          (setf (ui-min-h vp) want-h))))
    (%reveal-jump-selection state)
    (ui-invalidate (ui-app-root app) :layout t)))

(defun %refresh-jump-matches (state)
  (let ((app (jump-state-app state)))
    (multiple-value-bind (mode query) (%parse-palette-query (ui-value (jump-state-input state)))
      (unless (eq mode (jump-state-mode state))
        (setf (jump-state-mode state) mode)
        (mapc #'ui-invalidate (jump-state-chips state)))
      (let ((badge (jump-state-badge state))
            (blabel (%palette-badge-label mode)))
        (when (and badge (not (equal blabel (ui-label-text badge))))
          (setf (ui-label-text badge) blabel)))
      (let* ((candidates (ecase mode
                           (:all      (%collect-jump-candidates app))
                           (:commands (%collect-command-candidates app))
                           (:files    (%collect-file-candidates app))
                           (:agents   (%collect-agent-candidates app))
                           (:symbols  (%collect-buffer-symbol-candidates app))
                           (:line     (%collect-line-jump-candidates app query))))
             (ranked (if (eq mode :line)
                         candidates
                         (let ((scored (loop for item in candidates
                                             for sc = (%score-jump-item query item)
                                             when sc collect (cons sc item))))
                           (mapcar #'cdr (stable-sort scored #'> :key #'car)))))
             (with-fallback (if (and (null ranked)
                                     (member mode '(:all :files))
                                     (plusp (length query)))
                                (let ((fb (%new-file-fallback-item app query)))
                                  (if fb (list fb) nil))
                                ranked))
             (capped (subseq with-fallback 0 (min *quick-jump-max-results* (length with-fallback)))))
        (setf (jump-state-items state) capped)
        (%render-jump-table state)))))

(defun %close-quick-jump (state &key (restore-focus t))
  (setf (ui-visible-p (jump-state-bar state)) nil)
  (ui-repair-root (ui-app-root (jump-state-app state)))
  (when restore-focus (focus-workspace (jump-state-app state)))
  (ui-invalidate (ui-app-root (jump-state-app state)) :layout t))

(defun %activate-jump-item (state item)
  (when item
    (%close-quick-jump state :restore-focus nil)
    (funcall (jump-item-action item))
    (generix.jewel:jewel-sound :click)
    t))

(defclass quick-jump-input (ui-readline-input)
  ((state :initarg :state :reader jump-input-state))
  (:default-initargs :always-caret-p t :reticle-p t))

(defmethod (setf ui-value) :after (val (field quick-jump-input))
  (declare (ignore val))
  (let ((st (jump-input-state field)))
    (when (and st (not (jump-state-suppress-refresh st)) (ui-visible-p (jump-state-bar st)))
      (setf (jump-state-selected st) 0)
      (%refresh-jump-matches st))))

(defmethod ui-handle-key ((field quick-jump-input) kc ks mods state)
  (let ((st (jump-input-state field)))
    (cond
      ((and (= state 1) (= ks #xFF1B)) ; Esc
       (%close-quick-jump st)
       t)
      ((and (= state 1) (= ks #xFF0D)) ; Enter
       (let ((item (nth (jump-state-selected st) (jump-state-items st))))
         (if item (%activate-jump-item st item) (%close-quick-jump st)))
       t)
      ((and (= state 1) (member ks '(#xFF09 #xFE20))) ; Tab / Shift+Tab cycles palette mode
       (%cycle-palette-mode st (or (= ks #xFE20) (logbitp 0 mods)))
       t)
      ((and (= state 1) (or (= ks #xFF52) (and (logbitp 2 mods) (= ks #x70)))) ; Up / Ctrl+P
       (when (jump-state-items st)
         (setf (jump-state-selected st)
               (mod (1- (jump-state-selected st)) (length (jump-state-items st))))
         (%reveal-jump-selection st)
         (ui-invalidate (jump-state-table st)))
       t)
      ((and (= state 1) (or (= ks #xFF54) (and (logbitp 2 mods) (= ks #x6E)))) ; Down / Ctrl+N
       (when (jump-state-items st)
         (setf (jump-state-selected st)
               (mod (1+ (jump-state-selected st)) (length (jump-state-items st))))
         (%reveal-jump-selection st)
         (ui-invalidate (jump-state-table st)))
       t)
      (t (call-next-method)))))

(defmethod build-quick-jump-bar ((app workbench-app))
  (let* ((st (make-jump-state :app app :selected 0 :mode :all))
         (chips (loop for (m lbl nil) in *workbench-palette-modes*
                      collect (let ((mode m))
                                (make-instance 'ui-chooser-chip
                                               :label lbl
                                               :selected-fn (lambda () (eq mode (jump-state-mode st)))
                                               :accent-color-fn (lambda (theme) (%palette-mode-accent mode theme))
                                               :action (lambda (node)
                                                         (declare (ignore node))
                                                         (%set-palette-mode
                                                          st (if (eq mode (jump-state-mode st)) :all mode)))))))
         (header (make-instance 'ui-chooser-header :children chips))
         (badge (control app 'ui-badge :quick-jump-badge :text "QUICK JUMP" :font :ui))
         (input (control app 'quick-jump-input :quick-jump-input :state st :value "" :weight 1))
         (count-lbl (make-instance 'ui-label :text "0 matches"))
         (rows-box (control app 'ui-vstack :quick-jump-results :padding 0 :gap 0))
         (viewport (make-instance 'ui-chooser-viewport :min-h 120 :children (list rows-box)))
         (hint (make-instance 'ui-label
                              :text "> Cmds  ? Files  # Agts  @ Syms  : Line  Tab Mode  Enter Open/Create  Esc Close"))
         (bar (control app 'ui-chooser-panel :quick-jump-bar :visible-p nil :padding 6 :gap 4
                       :chips chips :badge badge :input input :count-label count-lbl
                       :viewport viewport :rows rows-box :hint-label hint
                       :children (list header
                                       (make-instance 'ui-hstack :padding 0 :gap 4
                                                      :children (list badge input count-lbl
                                                                      (button "×" (lambda () (%close-quick-jump st))
                                                                              :id :quick-jump-close
                                                                              :hint "Esc · close Quick-Jump")))
                                       viewport
                                       hint))))
    (setf (jump-state-bar st) bar
          (jump-state-badge st) badge
          (jump-state-input st) input
          (jump-state-table st) rows-box
          (jump-state-viewport st) viewport
          (jump-state-count-label st) count-lbl
          (jump-state-chips st) chips
          (gethash app *jump-states*) st)
    bar))

(defmethod quick-jump-open-p ((app workbench-app))
  (let ((st (%get-jump-state app)))
    (and st (ui-visible-p (jump-state-bar st)) t)))

(defmethod open-quick-jump ((app workbench-app) &optional (initial-query ""))
  (let ((st (%get-jump-state app)))
    (when st
      (let ((input (jump-state-input st))
            (query (or initial-query "")))
        (setf (jump-state-suppress-refresh st) t)
        (unwind-protect
             (progn
               (setf (ui-visible-p (jump-state-bar st)) t
                     (jump-state-selected st) 0
                     (ui-value input) query)
               (ui-text-set-caret input (length query)))
          (setf (jump-state-suppress-refresh st) nil))
        (%refresh-jump-matches st)
        (ui-focus (ui-app-root app) input)
        (generix.jewel:jewel-sound :click))
      (quick-jump-open-p app))))

(defmethod open-command-palette ((app workbench-app))
  (open-quick-jump app "> "))

(defmethod open-file-finder ((app workbench-app))
  (open-quick-jump app "? "))

(defmethod open-agent-finder ((app workbench-app))
  (open-quick-jump app "# "))

(defmethod toggle-quick-jump ((app workbench-app))
  (let ((st (%get-jump-state app)))
    (when st
      (if (ui-visible-p (jump-state-bar st))
          (%close-quick-jump st)
          (open-quick-jump app ""))
      (quick-jump-open-p app))))

;;; ---------------------------------------------------------------------------
;;; Inline Waiting-Agent Attention Strip (STRICT 0 B Idle Allocation)
;;; ---------------------------------------------------------------------------

(defstruct attention-state
  app
  bar               ; attention-strip-bar (ui-hstack, visible-p nil by default)
  badge             ; ui-badge
  opt-buttons       ; simple-vector of 3 ui-button widgets
  prompt            ; active side2-prompt currently displayed, or NIL
  dismissed-prompts ; list of side2-prompt objects dismissed by user
  (generation -1 :type fixnum)
  has-prompts-p     ; T while side2-open-prompts was non-empty on last check
  on-prompts-p)     ; T while user was viewing Side2's Prompts tab

(defvar *attention-states* (make-hash-table :test #'eq :weakness :key))
(defun %get-attention-state (app) (gethash app *attention-states*))

;; Cached Side2 symbols so steady-state idle polling does zero find-package /
;; find-symbol calls and allocates strictly 0 bytes.
(defvar *s2-gen-sym* :unset)
(defvar *s2-mounted-controls-sym* :unset)
(defvar *s2-embedded-control-sym* :unset)
(defvar *s2-ui-widget-sym* :unset)

(defun %resolve-s2-idle-syms ()
  (when (eq *s2-gen-sym* :unset)
    (let* ((pkg (find-package :generix.side2))
           (sym (and pkg (find-symbol "SIDE2-MODEL-GENERATION" pkg))))
      (setf *s2-gen-sym* (and sym (fboundp sym) sym))))
  (when (eq *s2-mounted-controls-sym* :unset)
    (let ((pkg (find-package :generix.side2-ui)))
      (setf *s2-mounted-controls-sym* (and pkg (find-symbol "*MOUNTED-CONTROLS*" pkg))
            *s2-embedded-control-sym* (and pkg (find-symbol "EMBEDDED-CONTROL" pkg))
            *s2-ui-widget-sym*        (and pkg (find-symbol "WIDGET" pkg)))))
  *s2-gen-sym*)

(defun %viewing-side2-prompts-tab-p (app)
  "0 B allocation check: true iff APP is showing :side2 mode on the Prompts tab (index 2)."
  (when (or (eq :side2 (workbench-mode app))
            (eq :side2 (workbench-split-mode app)))
    (let ((mc-sym *s2-mounted-controls-sym*)
          (emb-sym *s2-embedded-control-sym*)
          (w-sym *s2-ui-widget-sym*))
      (when (and mc-sym (boundp mc-sym) emb-sym (fboundp emb-sym) w-sym (fboundp w-sym))
        (let ((root (ui-app-root app)))
          (dolist (view (symbol-value mc-sym))
            (when (eq (ui-root-of view) root)
              (let* ((mc (funcall emb-sym view))
                     (tabs (and mc (funcall w-sym mc :tabs))))
                (return-from %viewing-side2-prompts-tab-p
                  (and tabs (eql 2 (ui-selected-index tabs))))))))))))

(defclass attention-strip-bar (ui-hstack) ())
(defmethod ui-render ((node attention-strip-bar) canvas theme root)
  (let ((ramp (theme-chrome-ramp theme)))
    (generix.jewel:jewel-bevel canvas (ui-draw-x node root) (ui-draw-y node root)
                               (ui-w node) (ui-h node)
                               (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                               :bevel 1 :accent-top-rgba #xF59E0BFF))
  (call-next-method))

(defun %hide-attention-bar (app st)
  (let ((bar (attention-state-bar st)))
    (setf (attention-state-prompt st) nil)
    (when (ui-visible-p bar)
      (setf (ui-visible-p bar) nil)
      (ui-repair-root (ui-app-root app))
      (ui-invalidate (ui-app-root app) :layout t))))

(defun %answer-attention-prompt (app st option-index)
  (let ((prompt (attention-state-prompt st)))
    (when prompt
      (let ((sym (%s2-sym :generix.side2 "SIDE2-ANSWER-PROMPT")))
        (when sym
          (handler-case
              (multiple-value-bind (sent problem)
                  (if (find-command sym)
                      (invoke-command sym prompt option-index)
                      (when (fboundp sym) (funcall sym prompt option-index)))
                (status app (if sent
                                "Answer sent to waiting Side2 agent"
                                (or problem "Answer was not sent"))))
            (error (c) (status app (princ-to-string c))))))
      (generix.jewel:jewel-sound :click)
      (setf (attention-state-generation st) -1)
      (refresh-attention-strip app))))

(defun %dismiss-attention-prompt (app st)
  (let ((prompt (attention-state-prompt st)))
    (when prompt
      (pushnew prompt (attention-state-dismissed-prompts st) :test #'eq)))
  (%hide-attention-bar app st)
  (setf (attention-state-generation st) -1)
  (refresh-attention-strip app))

(defun %open-side2-from-attention (app st)
  (let ((prompt (attention-state-prompt st))
        (mc (%open-side2-workspace app)))
    (when mc
      (let ((tabs (%s2-call :generix.side2-ui "WIDGET" mc :tabs))
            (sp-sym (%s2-sym :generix.side2-ui "SELECTED-PROMPT")))
        (when (and prompt sp-sym (slot-exists-p mc sp-sym))
          (setf (slot-value mc sp-sym) prompt))
        (when tabs
          (setf (ui-selected-index tabs) 2))))
    (refresh-attention-strip app)))

(defmethod build-attention-strip ((app workbench-app))
  (let* ((st (make-attention-state :app app :generation -1))
         (badge (control app 'ui-badge :attention-badge :text "" :weight 1 :min-w 80
                         :color-role :warn :font :ui))
         (opts (make-array 3))
         (opt-list
           (loop for i from 0 below 3
                 collect (let ((idx i))
                           (setf (svref opts idx)
                                 (control app 'ui-button
                                          (ecase idx
                                            (0 :attention-opt-0)
                                            (1 :attention-opt-1)
                                            (2 :attention-opt-2))
                                          :label ""
                                          :visible-p nil
                                          :primary (zerop idx)
                                          :hint "Send quick answer to waiting Side2 agent"
                                          :on-click (lambda () (%answer-attention-prompt app st idx)))))))
         (open-btn (control app 'ui-button :attention-open-side2 :label "OPEN SIDE2"
                            :hint "Open Side2 Prompts tab"
                            :on-click (lambda () (%open-side2-from-attention app st))))
         (dismiss-btn (control app 'ui-button :attention-dismiss :label "×"
                               :hint "Dismiss banner for this prompt"
                               :on-click (lambda () (%dismiss-attention-prompt app st))))
         (bar (control app 'attention-strip-bar :attention-strip
                       :visible-p nil :padding 4 :gap 4
                       :children (append (list badge) opt-list (list open-btn dismiss-btn)))))
    (setf (attention-state-bar st) bar
          (attention-state-badge st) badge
          (attention-state-opt-buttons st) opts
          (gethash app *attention-states*) st)
    bar))

(defmethod attention-strip-visible-p ((app workbench-app))
  (let ((st (%get-attention-state app)))
    (and st (ui-visible-p (attention-state-bar st)) t)))

(defmethod refresh-attention-strip ((app workbench-app))
  "Poll Side2 waiting prompts with strict 0 B allocation when model generation is unchanged."
  (let ((st (gethash app *attention-states*)))
    (when st
      (let ((gen-sym (if (eq *s2-gen-sym* :unset)
                         (%resolve-s2-idle-syms)
                         *s2-gen-sym*)))
        (unless gen-sym
          (return-from refresh-attention-strip nil))
        (let ((gen (the fixnum (funcall gen-sym))))
          ;; Strict 0 B fast path when generation is unchanged and no prompts are open.
          (when (and (= gen (attention-state-generation st))
                     (not (attention-state-has-prompts-p st)))
            (return-from refresh-attention-strip nil))
          (let ((on-prompts (%viewing-side2-prompts-tab-p app)))
            ;; Strict 0 B fast path when prompts exist and neither generation nor tab changed.
            (when (and (= gen (attention-state-generation st))
                       (eq on-prompts (attention-state-on-prompts-p st)))
              (return-from refresh-attention-strip nil))
            (setf (attention-state-generation st) gen
                  (attention-state-on-prompts-p st) on-prompts)
            ;; Model changed or Side2 Prompts tab visibility changed: inspect open prompts.
            (let ((open-prompts (ignore-errors (%s2-call :generix.side2 "SIDE2-OPEN-PROMPTS"))))
              (cond
                ((null open-prompts)
                 (setf (attention-state-has-prompts-p st) nil
                       (attention-state-dismissed-prompts st) nil)
                 (%hide-attention-bar app st))
                (t
                 (setf (attention-state-has-prompts-p st) t)
                 ;; Prune dismissed list to only prompts still open.
                 (when (attention-state-dismissed-prompts st)
                   (setf (attention-state-dismissed-prompts st)
                         (remove-if-not (lambda (p) (member p open-prompts :test #'eq))
                                        (attention-state-dismissed-prompts st))))
                 (let ((active (find-if-not (lambda (p) (member p (attention-state-dismissed-prompts st) :test #'eq))
                                            open-prompts)))
                   (if (or (null active) on-prompts)
                       (%hide-attention-bar app st)
                       (let* ((bar (attention-state-bar st))
                              (badge (attention-state-badge st))
                              (opts-vec (attention-state-opt-buttons st))
                              (agent (%s2-call :generix.side2 "SIDE2-PROMPT-AGENT" active))
                              (agent-name (or (and agent (%s2-call :generix.side2 "SIDE2-AGENT-NAME" agent))
                                              "Agent"))
                              (question (or (%s2-call :generix.side2 "SIDE2-PROMPT-QUESTION" active) ""))
                              (options (%s2-call :generix.side2 "SIDE2-PROMPT-OPTIONS" active))
                              (pstatus (%s2-call :generix.side2 "SIDE2-PROMPT-STATUS" active))
                              (open-p (eq pstatus :open))
                              (badge-text (format nil "AGENT WAITING: ~A — ~A"
                                                  (%short-text agent-name 24)
                                                  (%short-text question 64))))
                         (setf (attention-state-prompt st) active)
                         (unless (equal badge-text (ui-label-text badge))
                           (setf (ui-label-text badge) badge-text))
                         (dotimes (i 3)
                           (let ((btn (svref opts-vec i))
                                 (opt (nth i options)))
                             (if opt
                                 (let ((lbl (format nil "~D ~A" (1+ i) (%short-text opt 22))))
                                   (unless (equal lbl (ui-label-text btn))
                                     (setf (ui-label-text btn) lbl))
                                   (setf (ui-enabled-p btn) open-p
                                         (ui-visible-p btn) t))
                                 (setf (ui-visible-p btn) nil))))
                         (unless (ui-visible-p bar)
                           (setf (ui-visible-p bar) t)
                           (ui-repair-root (ui-app-root app)))
                         (ui-invalidate (ui-app-root app) :layout t)))))))))))))

;;; ---------------------------------------------------------------------------
;;; Session State Persistence (~/.config/generix/workbench-state.sexp)
;;; ---------------------------------------------------------------------------

(defun effective-workbench-state-path ()
  (or (and *workbench-state-path* (pathname *workbench-state-path*))
      (let ((xdg (sb-ext:posix-getenv "XDG_CONFIG_HOME")))
        (if (and xdg (plusp (length xdg)))
            (merge-pathnames "generix/workbench-state.sexp"
                             (uiop:ensure-directory-pathname xdg))
            (merge-pathnames ".config/generix/workbench-state.sexp"
                             (user-homedir-pathname))))))

(defmethod save-workbench-state ((app workbench-app))
  "Persist Workbench layout, font sizes, workspace root, recent files, and preferences atomically."
  (let* ((path (effective-workbench-state-path))
         (tmp (make-pathname :name (format nil ".~A.tmp" (pathname-name path)) :defaults path))
         (code (workbench-code app))
         (nview (widget app :note-view))
         (ls-view (active-terminal-view app :lisp-shell))
         (tm-view (active-terminal-view app :terminal))
         (zen (gethash app *zen-snapshots*))
         (snap (list :schema :generix-workbench-state
                     :version 2
                     :rail-mode (if zen (getf zen :rail-mode :full) (rail-mode app))
                     :show-repl-in-rail (workbench-show-repl-in-rail-p)
                     :drawer-open (if zen (getf zen :drawer t) (drawer-open-p app))
                     :notes-sidebar-open (if zen (getf zen :notes-sidebar t) (notes-sidebar-open-p app))
                     :ui-font-size generix.canvas:*ui-font-size*
                     :code-font-size (and code (ed:editor-effective-font-size code))
                     :note-font-size (and nview (ed:editor-effective-font-size nview))
                     :repl-font-size generix.shell:*shell-font-size*
                     :lisp-shell-font-size (if ls-view (term:terminal-font-size ls-view) *lisp-shell-default-font-size*)
                     :terminal-font-size (if ls-view (term:terminal-font-size ls-view) *lisp-shell-default-font-size*)
                     :term-font-size (if ls-view (term:terminal-font-size ls-view) *lisp-shell-default-font-size*)
                     :notes-prose-max-width *notes-prose-max-width*
                     :sparks-enabled (not (null *workbench-sparks-enabled-p*))
                     :notes-idle-sync-ms *notes-idle-sync-ms*
                     :notes-max-sync-ms *notes-max-sync-ms*
                     :logs-tail-interval-ms *logs-tail-interval-ms*
                     :logs-max-rows *logs-max-rows*
                     :workspace-root (and *workbench-workspace-root*
                                          (namestring (workbench-workspace-root)))
                     :recent-files (copy-list *workbench-recent-files*)
                     :last-mode (ignore-errors (workbench-mode app)))))
    (handler-case
        (progn
          (ensure-directories-exist path)
          (with-open-file (out tmp :direction :output :if-exists :supersede
                                   :if-does-not-exist :create :external-format :utf-8)
            (let ((*print-pretty* t) (*print-circle* nil) (*print-readably* nil)
                  (*package* (find-package :keyword)))
              (prin1 snap out)
              (terpri out)))
          (rename-file tmp path)
          path)
      (error () nil))))

(defmethod restore-workbench-state ((app workbench-app))
  "Restore persisted Workbench layout, font sizes, workspace root, recent files, and preferences."
  (let ((path (effective-workbench-state-path)))
    (when (ignore-errors (probe-file path))
      (handler-case
          (with-open-file (in path :external-format :utf-8)
            (let* ((*read-eval* nil)
                   (*package* (find-package :keyword))
                   (form (read in nil nil)))
              (when (and (listp form) (eq (getf form :schema) :generix-workbench-state))
                (let ((rm (getf form :rail-mode))
                      (upx (getf form :ui-font-size))
                      (cpx (getf form :code-font-size))
                      (npx (getf form :note-font-size))
                      (rpx (getf form :repl-font-size))
                      (lpx (getf form :lisp-shell-font-size))
                      (tpx (or (getf form :terminal-font-size) (getf form :term-font-size)))
                      (wroot (getf form :workspace-root))
                      (last (getf form :last-mode)))
                  (when (member rm '(:full :slim :hidden))
                    (setf (rail-mode app) rm))
                  (when (member :show-repl-in-rail form)
                    (let ((show (not (null (getf form :show-repl-in-rail)))))
                      (when (find-setting :workbench-show-repl-in-rail)
                        (setf (setting-value :workbench-show-repl-in-rail :by :workbench) show))
                      (sync-repl-rail-visibility app)))
                  (when (member :drawer-open form)
                    (setf (drawer-open-p app) (not (null (getf form :drawer-open)))))
                  (when (member :notes-sidebar-open form)
                    (setf (notes-sidebar-open-p app) (not (null (getf form :notes-sidebar-open)))))
                  (when (integerp upx)
                    (setf (setting-value :ui-font-size :by :workbench) (max 9 (min 22 upx))))
                  (when (integerp cpx)
                    (ed:editor-set-font-size (workbench-code app) cpx)
                    (refresh-zoom-label (workbench-code app)))
                  (when (and (integerp npx) (widget app :note-view))
                    (ed:editor-set-font-size (widget app :note-view) npx)
                    (refresh-zoom-label (widget app :note-view)))
                  (when (integerp rpx)
                    (generix.shell:shell-set-font-size rpx))
                  (cond
                    ((integerp lpx)
                     (set-terminal-host-font-size app :lisp-shell lpx))
                    ((integerp tpx)
                     (set-terminal-host-font-size app :lisp-shell tpx)))
                  (when (member :notes-prose-max-width form)
                    (let ((pw (getf form :notes-prose-max-width)))
                      (when (or (null pw) (and (integerp pw) (<= 480 pw 1600)))
                        (setf *notes-prose-max-width* pw))))
                  (when (member :sparks-enabled form)
                    (setf *workbench-sparks-enabled-p* (not (null (getf form :sparks-enabled)))))
                  (let ((ims (getf form :notes-idle-sync-ms)))
                    (when (and (integerp ims) (<= 1000 ims 120000))
                      (setf *notes-idle-sync-ms* ims)))
                  (let ((mms (getf form :notes-max-sync-ms)))
                    (when (and (integerp mms) (<= 30000 mms 3600000))
                      (setf *notes-max-sync-ms* mms)))
                  (let ((tms (getf form :logs-tail-interval-ms)))
                    (when (and (integerp tms) (<= 200 tms 10000))
                      (setf *logs-tail-interval-ms* tms)))
                  (let ((lrows (getf form :logs-max-rows)))
                    (when (and (integerp lrows) (<= 50 lrows 5000))
                      (setf *logs-max-rows* lrows)))
                  (when (and (stringp wroot) (plusp (length wroot)))
                    (set-workbench-workspace-root wroot))
                  (when (member :recent-files form)
                    (let ((rf (getf form :recent-files)))
                      (when (listp rf)
                        (let ((valid (remove-if-not (lambda (x) (and (stringp x) (plusp (length x)))) rf)))
                          (setf *workbench-recent-files*
                                (subseq valid 0 (min *workbench-recent-files-limit* (length valid))))))))
                  (when (and (keywordp last) (find-workbench-mode last)
                             ;; Never auto-spawn PTY/network modes silently on restore unless requested.
                             (member last '(:code :docs :settings)))
                    (select-mode app last)))
                t)))
        (error () nil)))))
