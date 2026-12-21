;;;; Bounded, non-interactive Git CLI plumbing and machine-format (-z) parsers.
;;;; Self-contained in generix/git-core; never spawns a shell and always passes
;;;; --no-optional-locks so read-only scans never contend with active agents.

(in-package #:generix.git)

(defparameter *git-default-timeout* 15
  "Default timeout in seconds for bounded Git commands.")

(defparameter *git-diff-output-limit* (* 2 1024 1024)
  "Maximum stdout capture in bytes for bounded Git diff commands (2 MiB).")

;;; ---------------------------------------------------------------------------
;;; 1. Ref Validation & Hardened Bounded Runner
;;; ---------------------------------------------------------------------------

(defun git-valid-ref-p (ref)
  "Return T when REF is a safe Git ref/branch name free of option injection and illegal sequences."
  (and (stringp ref)
       (<= 1 (length ref) 255)
       (char/= #\- (char ref 0))
       (char/= #\/ (char ref 0))
       (char/= #\/ (char ref (1- (length ref))))
       (char/= #\. (char ref 0))
       (char/= #\. (char ref (1- (length ref))))
       (not (search ".." ref))
       (not (search "//" ref))
       (not (search "@{" ref))
       (not (search "/." ref))
       (not (uiop:string-suffix-p ref ".lock"))
       (not (string= ref "@"))
       (every (lambda (ch)
                (let ((code (char-code ch)))
                  (and (> code 32)
                       (< code 127)
                       (not (find ch "~^:?*[\\")))))
              ref)))

(defun %native-dir (path)
  (let ((s (cond ((pathnamep path) (sb-ext:native-namestring path))
                 ((stringp path) path)
                 (t (error "Invalid directory path: ~S" path)))))
    (string-right-trim "/" (if (string= s "/") "/" s))))

(defun git-run (dir args &key input (timeout *git-default-timeout*)
                              (output-limit (* 4 1024 1024))
                              (error-limit 65536)
                              extra-env)
  "Run Git in DIR with literal ARGS via GENERIX.ASYNC:RUN-BOUNDED-COMMAND.
Always disables interactive prompts/editors, forces LC_ALL=C, and passes
--no-optional-locks. Returns (VALUES STDOUT ERROR-MESSAGE EXIT-CODE TRUNCATED-P)."
  (check-type args list)
  (let* ((dir-str (%native-dir dir))
         (custom-editor (assoc "GIT_EDITOR" extra-env :test #'string=))
         (argv (append (list "env" "GIT_TERMINAL_PROMPT=0" "LC_ALL=C")
                       (unless custom-editor (list "GIT_EDITOR=true"))
                       (list "git" "--no-optional-locks" "-C" dir-str)
                       args)))
    (multiple-value-bind (out err code out-trunc err-trunc)
        (async:run-bounded-command argv
                                   :input input
                                   :timeout timeout
                                   :output-limit output-limit
                                   :error-limit error-limit
                                   :extra-env extra-env)
      (let ((truncated (or out-trunc err-trunc)))
        (cond
          ((zerop code)
           (values out nil 0 truncated))
          (t
           (let* ((detail (string-trim '(#\Space #\Tab #\Newline #\Return)
                                       (if (plusp (length err)) err out)))
                  (msg (format nil "git ~A exited ~D~@[: ~A~]"
                               (or (first args) "") code
                               (when (plusp (length detail)) detail))))
             (values nil msg code truncated))))))))

(defun git-run-async (dir args channel tag &key (seq 0) input (timeout *git-default-timeout*)
                                                (output-limit (* 4 1024 1024))
                                                transform-fn)
  "Run Git asynchronously on a worker thread and publish a reply to CHANNEL.
Posts (LIST TAG SEQ RESULT ERROR-MESSAGE EXIT-CODE TRUNCATED-P) to CHANNEL.
When TRANSFORM-FN is provided and Git exits 0, RESULT is (FUNCALL TRANSFORM-FN STDOUT TRUNCATED-P)."
  (async:submit-async-job
   (lambda ()
     (multiple-value-bind (out err code truncated)
         (git-run dir args :input input :timeout timeout :output-limit output-limit)
       (if err
           (async:channel-post channel (list tag seq nil err code truncated))
           (handler-case
               (let ((val (if transform-fn (funcall transform-fn out truncated) out)))
                 (async:channel-post channel (list tag seq val nil 0 truncated)))
             (error (c)
               (async:channel-post channel (list tag seq nil (princ-to-string c) -1 truncated)))))))
   :name (format nil "git ~A" (or (first args) "cmd"))))

;;; ---------------------------------------------------------------------------
;;; 2. Repository & In-Progress Operation Discovery
;;; ---------------------------------------------------------------------------

(defun %trim-eol (s)
  (if (stringp s) (string-right-trim '(#\Newline #\Return) s) ""))

(defun %split-char (text sep)
  "Split TEXT on character SEP, preserving empty fields except a single trailing terminator."
  (let ((n (length text))
        (start 0)
        (out nil))
    (loop while (< start n) do
      (let ((pos (position sep text :start start)))
        (if pos
            (progn
              (push (subseq text start pos) out)
              (setf start (1+ pos)))
            (progn
              (push (subseq text start n) out)
              (return)))))
    (nreverse out)))

(defun %split-nul (text)
  (remove "" (%split-char text (code-char 0)) :test #'equal))

(defun git-repo-root-for-path (path)
  "Return (VALUES TOPLEVEL-PATH COMMON-DIR-PATH) for PATH if inside a Git repository, or NIL."
  (let* ((probe (cond ((pathnamep path) path)
                      ((stringp path) (sb-ext:parse-native-namestring path))
                      (t nil)))
         (dir (cond
                ((null probe) nil)
                ((uiop:directory-exists-p probe) probe)
                ((uiop:directory-exists-p (uiop:pathname-directory-pathname probe))
                 (uiop:pathname-directory-pathname probe))
                (t nil))))
    (when dir
      (multiple-value-bind (out err)
          (git-run dir '("rev-parse" "--show-toplevel" "--git-common-dir"))
        (unless err
          (let ((lines (%split-lines out)))
            (when (first lines)
              (values (first lines)
                      (let ((cd (second lines)))
                        (when (and cd (plusp (length cd)))
                          (if (char= #\/ (char cd 0))
                              cd
                              (let ((resolved (or (ignore-errors
                                                    (truename (merge-pathnames cd (uiop:ensure-directory-pathname dir))))
                                                  (ignore-errors
                                                    (truename (merge-pathnames cd (uiop:ensure-directory-pathname (first lines))))))))
                                (when resolved
                                  (sb-ext:native-namestring resolved))))))))))))))

(defun git-operation-in-progress (dir)
  "Return a keyword (:rebase, :merge, :cherry-pick, :revert, :bisect) if a Git
sequencer operation is in progress in DIR, or NIL."
  (multiple-value-bind (out err) (git-run dir '("rev-parse" "--absolute-git-dir"))
    (unless err
      (let ((gdir (%trim-eol out)))
        (flet ((marker-p (name)
                 (ignore-errors (sb-posix:lstat (format nil "~A/~A" gdir name)))))
          (cond
            ((or (marker-p "rebase-merge") (marker-p "rebase-apply")) :rebase)
            ((marker-p "MERGE_HEAD") :merge)
            ((marker-p "CHERRY_PICK_HEAD") :cherry-pick)
            ((marker-p "REVERT_HEAD") :revert)
            ((marker-p "BISECT_LOG") :bisect)
            (t nil)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Machine-Format Parsers: Status, Worktrees, Branches, Commits, Stash, Reflog
;;; ---------------------------------------------------------------------------

(defun %parse-status-v2-z (repo-root common-dir text op-in-progress)
  "Parse `git status --porcelain=v2 -z --branch --untracked-files=all`."
  (let* ((records (%split-char text (code-char 0)))
         (repo (make-instance 'git-repo
                              :root repo-root
                              :common-dir common-dir
                              :operation-in-progress op-in-progress))
         (files nil)
         (rest records))
    (loop while rest do
      (let ((rec (pop rest)))
        (when (plusp (length rec))
          (cond
            ((uiop:string-prefix-p "# branch.oid " rec)
             (let ((oid (subseq rec 13)))
               (setf (git-repo-head-sha repo)
                     (unless (string= oid "(initial)") oid))))
            ((uiop:string-prefix-p "# branch.head " rec)
             (let ((head (subseq rec 14)))
               (setf (git-repo-head-ref repo) head
                     (git-repo-branch repo) head)))
            ((uiop:string-prefix-p "# branch.upstream " rec)
             (setf (git-repo-upstream repo) (subseq rec 18)))
            ((uiop:string-prefix-p "# branch.ab " rec)
             (let* ((parts (uiop:split-string (subseq rec 12) :separator '(#\Space)))
                    (a (first parts))
                    (b (second parts)))
               (when (and a (plusp (length a)))
                 (setf (git-repo-ahead repo) (abs (or (parse-integer a :junk-allowed t) 0))))
               (when (and b (plusp (length b)))
                 (setf (git-repo-behind repo) (abs (or (parse-integer b :junk-allowed t) 0))))))
            ;; Ordinary changed entry: "1 XY sub mH mI mW hH hI path" (8 space-separated fields before path)
            ((uiop:string-prefix-p "1 " rec)
             (let* ((x (char rec 2))
                    (y (char rec 3))
                    (pos 2))
               (dotimes (k 7)
                 (let ((sp (position #\Space rec :start pos)))
                   (setf pos (if sp (1+ sp) (length rec)))))
               (let ((path (subseq rec pos)))
                 (push (make-instance 'git-file-status
                                      :repo repo-root
                                      :path path
                                      :index-code (if (char= x #\.) #\Space x)
                                      :worktree-code (if (char= y #\.) #\Space y)
                                      :staged-p (char/= x #\.)
                                      :unstaged-p (char/= y #\.))
                       files))))
            ;; Renamed/copied entry: "2 XY sub mH mI mW hH hI Xscore path\0origPath" (9 fields before path)
            ((uiop:string-prefix-p "2 " rec)
             (let* ((x (char rec 2))
                    (y (char rec 3))
                    (pos 2)
                    (orig (pop rest)))
               (dotimes (k 8)
                 (let ((sp (position #\Space rec :start pos)))
                   (setf pos (if sp (1+ sp) (length rec)))))
               (let ((path (subseq rec pos)))
                 (push (make-instance 'git-file-status
                                      :repo repo-root
                                      :path path
                                      :old-path orig
                                      :index-code (if (char= x #\.) #\Space x)
                                      :worktree-code (if (char= y #\.) #\Space y)
                                      :staged-p (char/= x #\.)
                                      :unstaged-p (char/= y #\.)
                                      :renamed-p t)
                       files))))
            ;; Unmerged/conflicted entry: "u XY sub m1 m2 m3 mW h1 h2 h3 path" (10 fields before path)
            ((uiop:string-prefix-p "u " rec)
             (let* ((x (char rec 2))
                    (y (char rec 3))
                    (pos 2))
               (dotimes (k 9)
                 (let ((sp (position #\Space rec :start pos)))
                   (setf pos (if sp (1+ sp) (length rec)))))
               (let ((path (subseq rec pos)))
                 (push (make-instance 'git-file-status
                                      :repo repo-root
                                      :path path
                                      :index-code x
                                      :worktree-code y
                                      :staged-p nil
                                      :unstaged-p t
                                      :conflicted-p t)
                       files))))
            ;; Untracked entry: "? path"
            ((uiop:string-prefix-p "? " rec)
             (push (make-instance 'git-file-status
                                  :repo repo-root
                                  :path (subseq rec 2)
                                  :index-code #\?
                                  :worktree-code #\?
                                  :untracked-p t)
                   files))))))
    (values repo (nreverse files))))

(defun git-status (dir)
  "Query repository status in DIR using `git status --porcelain=v2 -z --branch`.
Returns (VALUES GIT-REPO FILE-STATUS-LIST ERROR-MESSAGE)."
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (unless root
      (return-from git-status (values nil nil (format nil "Not a Git repository: ~A" dir))))
    (multiple-value-bind (out err)
        (git-run root '("status" "--porcelain=v2" "-z" "--branch" "--untracked-files=all"))
      (if err
          (values nil nil err)
          (multiple-value-bind (repo files)
              (%parse-status-v2-z root common-dir out (git-operation-in-progress root))
            (values repo files nil))))))

(defun git-list-worktrees (dir &key (measure-p t))
  "List linked worktrees for the repository containing DIR.
When MEASURE-P is true (default), also computes ahead/behind vs main/master and
dirty file counts for each live worktree. Returns (VALUES WORKTREES ERROR-MESSAGE)."
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (declare (ignore common-dir))
    (unless root
      (return-from git-list-worktrees (values nil (format nil "Not a Git repository: ~A" dir))))
    (multiple-value-bind (out err)
        (git-run root '("worktree" "list" "--porcelain" "-z"))
      (when err (return-from git-list-worktrees (values nil err)))
      (let ((rows nil) (cur nil))
        (dolist (field (%split-nul out))
          (cond
            ((uiop:string-prefix-p "worktree " field)
             (setf cur (make-instance 'git-worktree :repo root :path (subseq field 9)
                                                    :branch "(detached)"))
             (push cur rows))
            ((and cur (uiop:string-prefix-p "HEAD " field))
             (setf (git-wt-head-sha cur) (subseq field 5)))
            ((and cur (uiop:string-prefix-p "branch refs/heads/" field))
             (let ((br (subseq field 18)))
               (setf (git-wt-branch cur) br
                     (git-wt-main-p cur) (or (string= br "main") (string= br "master")))))
            ((and cur (string= field "detached"))
             (setf (git-wt-detached-p cur) t))
            ((and cur (string= field "bare"))
             (pop rows)
             (setf cur nil))
            ((and cur (uiop:string-prefix-p "prunable" field))
             (setf (git-wt-prunable-p cur) t))
            ((and cur (uiop:string-prefix-p "locked" field))
             (setf (git-wt-locked-p cur) t))))
        (let ((trees (nreverse rows)))
          (when measure-p
            (let ((base (or (let ((o (git-run root '("rev-parse" "--verify" "refs/heads/main"))))
                              (and o (%trim-eol o)))
                            (let ((o (git-run root '("rev-parse" "--verify" "refs/heads/master"))))
                              (and o (%trim-eol o))))))
              (dolist (wt trees)
                (when (and (not (git-wt-prunable-p wt))
                           (uiop:directory-exists-p (uiop:ensure-directory-pathname (git-wt-path wt))))
                  (multiple-value-bind (st st-err)
                      (git-run (git-wt-path wt)
                               '("status" "--porcelain=v1" "-z" "--no-renames" "--untracked-files=all"))
                    (unless st-err
                      (setf (git-wt-dirty-count wt) (length (%split-nul st)))))
                  (when (and base (not (git-wt-main-p wt)))
                    (multiple-value-bind (cnt cnt-err)
                        (git-run (git-wt-path wt)
                                 (list "rev-list" "--left-right" "--count"
                                       (format nil "~A...HEAD" base)))
                      (unless cnt-err
                        (multiple-value-bind (behind pos) (parse-integer cnt :junk-allowed t)
                          (when behind
                            (setf (git-wt-behind wt) behind
                                  (git-wt-ahead wt)
                                  (or (parse-integer cnt :start pos :junk-allowed t) 0)))))))))))
          (values trees nil))))))

(defun %parse-track-ab (track)
  "Parse %(upstream:track) such as `[ahead 3, behind 1]` into (VALUES AHEAD BEHIND)."
  (let ((ahead 0) (behind 0))
    (when (stringp track)
      (let ((ap (search "ahead " track))
            (bp (search "behind " track)))
        (when ap (setf ahead (or (parse-integer track :start (+ ap 6) :junk-allowed t) 0)))
        (when bp (setf behind (or (parse-integer track :start (+ bp 7) :junk-allowed t) 0)))))
    (values ahead behind)))

(defun git-list-branches (dir &key include-remotes-p)
  "List local (and optionally remote-tracking) branches in DIR.
Returns (VALUES BRANCHES ERROR-MESSAGE)."
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (declare (ignore common-dir))
    (unless root
      (return-from git-list-branches (values nil (format nil "Not a Git repository: ~A" dir))))
    (let* ((refs (if include-remotes-p '("refs/heads" "refs/remotes") '("refs/heads")))
           (fmt "%(HEAD)%1f%(refname)%1f%(refname:short)%1f%(upstream:short)%1f%(upstream:track)%1f%(objectname)%1f%(worktreepath)%1f%(contents:subject)%00"))
      (multiple-value-bind (out err)
          (git-run root (list* "for-each-ref" "--sort=-committerdate"
                               (concatenate 'string "--format=" fmt) refs))
        (when err (return-from git-list-branches (values nil err)))
        (let ((branches nil))
          (dolist (rec (%split-nul out))
            (let* ((clean (string-left-trim '(#\Newline #\Return) rec))
                   (parts (%split-char clean (code-char 31))))
              (when (>= (length parts) 8)
                (destructuring-bind (head refname short up track sha wtpath subj) (subseq parts 0 8)
                  (unless (uiop:string-suffix-p refname "/HEAD")
                    (multiple-value-bind (ah bh) (%parse-track-ab track)
                      (push (make-instance 'git-branch
                                           :repo root
                                           :name short
                                           :upstream (when (plusp (length up)) up)
                                           :sha sha
                                           :subject subj
                                           :ahead ah :behind bh
                                           :current-p (string= head "*")
                                           :remote-p (uiop:string-prefix-p "refs/remotes/" refname)
                                           :worktree-path (when (plusp (length wtpath)) wtpath))
                            branches)))))))
          (values (nreverse branches) nil))))))

(defun %parse-decorations (raw)
  (let ((trimmed (string-trim '(#\Space #\Tab) raw)))
    (when (plusp (length trimmed))
      (loop for item in (uiop:split-string trimmed :separator '(#\,))
            for clean = (string-trim '(#\Space #\Tab) item)
            when (plusp (length clean)) collect clean))))

(defun git-list-commits (dir &key (limit 100) ref path)
  "List commits in DIR (up to LIMIT) for REF (default HEAD) and optional relative PATH.
Returns (VALUES COMMITS ERROR-MESSAGE)."
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (declare (ignore common-dir))
    (unless root
      (return-from git-list-commits (values nil (format nil "Not a Git repository: ~A" dir))))
    (when (and ref (not (git-valid-ref-p ref)))
      (return-from git-list-commits (values nil (format nil "Invalid Git ref: ~S" ref))))
    (let* ((us (code-char 31))
           (fmt (format nil "%H~C%h~C%P~C%an~C%ae~C%at~C%D~C%s~C%b"
                        us us us us us us us us))
           (args (append (list "log" "-z" (format nil "-n~D" (max 1 limit))
                               (concatenate 'string "--format=" fmt))
                         (when ref (list ref))
                         (when path (list "--" path)))))
      (multiple-value-bind (out err) (git-run root args)
        (when err (return-from git-list-commits (values nil err)))
        (let ((commits nil))
          (dolist (rec (%split-nul out))
            (let ((parts (%split-char rec us)))
              (when (>= (length parts) 8)
                (let* ((sha (nth 0 parts))
                       (short (nth 1 parts))
                       (parents-raw (nth 2 parts))
                       (author (nth 3 parts))
                       (email (nth 4 parts))
                       (ts (or (parse-integer (nth 5 parts) :junk-allowed t) 0))
                       (refs (%parse-decorations (nth 6 parts)))
                       (subj (nth 7 parts))
                       (body (string-right-trim '(#\Newline #\Return #\Space)
                                                (or (nth 8 parts) ""))))
                  (push (make-instance 'git-commit
                                       :repo root :sha sha :short-sha short
                                       :parents (remove "" (uiop:split-string parents-raw :separator '(#\Space))
                                                        :test #'equal)
                                       :author author :email email :timestamp ts
                                       :subject subj :body body :refs refs)
                        commits)))))
          (values (nreverse commits) nil))))))

(defun git-list-stashes (dir)
  "List saved stashes in DIR. Returns (VALUES STASHES ERROR-MESSAGE)."
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (declare (ignore common-dir))
    (unless root
      (return-from git-list-stashes (values nil (format nil "Not a Git repository: ~A" dir))))
    (let* ((us (code-char 31))
           (fmt (format nil "%gd~C%H~C%at~C%gs" us us us)))
      (multiple-value-bind (out err)
          (git-run root (list "stash" "list" "-z" (concatenate 'string "--format=" fmt)))
        (when err (return-from git-list-stashes (values nil err)))
        (let ((stashes nil) (idx 0))
          (dolist (rec (%split-nul out))
            (let ((parts (%split-char rec us)))
              (when (>= (length parts) 4)
                (push (make-instance 'git-stash
                                     :repo root :index idx
                                     :ref (nth 0 parts) :sha (nth 1 parts)
                                     :timestamp (or (parse-integer (nth 2 parts) :junk-allowed t) 0)
                                     :message (nth 3 parts))
                      stashes)
                (incf idx))))
          (values (nreverse stashes) nil))))))

(defun git-list-reflog (dir &key (limit 50))
  "List recent HEAD reflog entries in DIR. Returns (VALUES ENTRIES ERROR-MESSAGE)."
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (declare (ignore common-dir))
    (unless root
      (return-from git-list-reflog (values nil (format nil "Not a Git repository: ~A" dir))))
    (let* ((us (code-char 31))
           (fmt (format nil "%H~C%h~C%gd~C%at~C%gs" us us us us)))
      (multiple-value-bind (out err)
          (git-run root (list "reflog" "-z" (format nil "-n~D" (max 1 limit))
                              (concatenate 'string "--format=" fmt)))
        (when err (return-from git-list-reflog (values nil err)))
        (let ((entries nil))
          (dolist (rec (%split-nul out))
            (let ((parts (%split-char rec us)))
              (when (>= (length parts) 5)
                (push (make-instance 'git-reflog-entry
                                     :sha (nth 0 parts) :short-sha (nth 1 parts)
                                     :selector (nth 2 parts)
                                     :timestamp (or (parse-integer (nth 3 parts) :junk-allowed t) 0)
                                     :subject (nth 4 parts))
                      entries))))
          (values (nreverse entries) nil))))))

;;; ---------------------------------------------------------------------------
;;; 4. Diff Queries & Patch Application
;;; ---------------------------------------------------------------------------

(defun git-diff-file (dir path &key staged-p (context 3) (annotate-lisp-p t))
  "Compute and parse unified diff for PATH in DIR (staged when STAGED-P is true).
Returns (VALUES FILE-DIFFS ERROR-MESSAGE TRUNCATED-P)."
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (declare (ignore common-dir))
    (unless root
      (return-from git-diff-file (values nil (format nil "Not a Git repository: ~A" dir) nil)))
    (let ((args (append (list "diff" "--no-ext-diff" "--no-color"
                              (format nil "-U~D" (max 0 context)))
                        (when staged-p (list "--cached"))
                        (list "--" path))))
      (multiple-value-bind (out err code truncated)
          (git-run root args :output-limit *git-diff-output-limit*)
        (declare (ignore code))
        (when err (return-from git-diff-file (values nil err truncated)))
        (let ((diffs (parse-unified-diff out :staged-p staged-p :truncated-p truncated)))
          (when annotate-lisp-p
            (annotate-diff-with-lisp-outlines diffs :repo-root root))
          (values diffs nil truncated))))))

(defun git-diff-worktree (dir &key staged-p (context 3) (annotate-lisp-p t))
  "Compute and parse unified diff for all changes in DIR (staged when STAGED-P is true).
Returns (VALUES FILE-DIFFS ERROR-MESSAGE TRUNCATED-P)."
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (declare (ignore common-dir))
    (unless root
      (return-from git-diff-worktree (values nil (format nil "Not a Git repository: ~A" dir) nil)))
    (let ((args (append (list "diff" "--no-ext-diff" "--no-color"
                              (format nil "-U~D" (max 0 context)))
                        (when staged-p (list "--cached")))))
      (multiple-value-bind (out err code truncated)
          (git-run root args :output-limit *git-diff-output-limit*)
        (declare (ignore code))
        (when err (return-from git-diff-worktree (values nil err truncated)))
        (let ((diffs (parse-unified-diff out :staged-p staged-p :truncated-p truncated)))
          (when annotate-lisp-p
            (annotate-diff-with-lisp-outlines diffs :repo-root root))
          (values diffs nil truncated))))))

(defun git-diff-commit (dir sha &key (context 3) path (annotate-lisp-p t))
  "Compute and parse unified diff for commit SHA in DIR (optionally filtered to PATH).
Returns (VALUES FILE-DIFFS ERROR-MESSAGE TRUNCATED-P)."
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (declare (ignore common-dir))
    (unless root
      (return-from git-diff-commit (values nil (format nil "Not a Git repository: ~A" dir) nil)))
    (unless (git-valid-ref-p sha)
      (return-from git-diff-commit (values nil (format nil "Invalid commit ref: ~S" sha) nil)))
    (let ((args (append (list "show" "--format=" "--no-ext-diff" "--no-color"
                              (format nil "-U~D" (max 0 context)) sha)
                        (when path (list "--" path)))))
      (multiple-value-bind (out err code truncated)
          (git-run root args :output-limit *git-diff-output-limit*)
        (declare (ignore code))
        (when err (return-from git-diff-commit (values nil err truncated)))
        (let ((diffs (parse-unified-diff out :staged-p nil :truncated-p truncated)))
          (when annotate-lisp-p
            (annotate-diff-with-lisp-outlines diffs :repo-root root))
          (values diffs nil truncated))))))

(defun git-apply-patch (dir patch-text &key cached-p reverse-p)
  "Apply PATCH-TEXT in DIR using `git apply --unidiff-zero`.
CACHED-P targets the Git index; REVERSE-P applies the patch in reverse.
Returns (VALUES OK-P ERROR-MESSAGE)."
  (unless (and (stringp patch-text) (plusp (length patch-text)))
    (return-from git-apply-patch (values nil "Empty patch")))
  (multiple-value-bind (root common-dir) (git-repo-root-for-path dir)
    (declare (ignore common-dir))
    (unless root
      (return-from git-apply-patch (values nil (format nil "Not a Git repository: ~A" dir))))
    (let ((args (append (list "apply" "--unidiff-zero" "--whitespace=nowarn")
                        (when cached-p (list "--cached"))
                        (when reverse-p (list "--reverse")))))
      (multiple-value-bind (out err code)
          (git-run root args :input patch-text)
        (declare (ignore out code))
        (if err
            (values nil err)
            (values t nil))))))
