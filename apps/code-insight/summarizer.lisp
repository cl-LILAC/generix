;;;; Pluggable Agent Summarize engine with hash-keyed cache.
;;;; Default target (:side2-agy) opens a fresh side2d agy session primed with
;;;; the deterministic IR packet for the focused module or diff slice.

(in-package #:generix.code-insight)

;;; ---------------------------------------------------------------------------
;;; 1. Hash-Keyed Summary Cache
;;; ---------------------------------------------------------------------------

(defstruct summary-entry
  "Cached plain-English architectural summary keyed by repo + module + commit SHA."
  (text "" :type string)
  (target :side2-agy :type keyword)
  (sha "" :type string)
  (timestamp 0 :type integer))

(defvar *summary-cache* (make-hash-table :test #'equal)
  "In-memory hash table mapping (REPO-ID . MODULE-ID) to SUMMARY-ENTRY.")

(defun %summary-cache-key (repo-id module-id)
  (cons (or repo-id "") (or module-id "")))

(defun %module-current-sha (graph module)
  (or (and module (insight-module-recent-commits module)
           (insight-commit-hash (first (insight-module-recent-commits module))))
      (and graph (plusp (length (insight-graph-head-sha graph)))
           (insight-graph-head-sha graph))
      "HEAD"))

(defun lookup-module-summary (repo-id module-id)
  "Return the cached SUMMARY-ENTRY for MODULE-ID in REPO-ID, or NIL."
  (gethash (%summary-cache-key repo-id module-id) *summary-cache*))

(defun store-module-summary (repo-id module-id text &key (target :side2-agy) (sha "HEAD"))
  "Store TEXT in *SUMMARY-CACHE* for MODULE-ID in REPO-ID at commit SHA."
  (let ((entry (make-summary-entry :text text :target target :sha (or sha "HEAD")
                                   :timestamp (get-universal-time))))
    (setf (gethash (%summary-cache-key repo-id module-id) *summary-cache*) entry)
    entry))

(defun module-summary-status (graph module)
  "Return (VALUES STATUS ENTRY) where STATUS is :fresh, :stale, or :none."
  (if (or (null graph) (null module))
      (values :none nil)
      (let ((entry (lookup-module-summary (insight-graph-repo-id graph)
                                          (insight-module-id module))))
        (if (null entry)
            (values :none nil)
            (let ((cur (%module-current-sha graph module)))
              (if (string= cur (summary-entry-sha entry))
                  (values :fresh entry)
                  (values :stale entry)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Deterministic Ground-Truth IR Packet Formatter
;;; ---------------------------------------------------------------------------

(defun format-insight-ir-packet (graph module)
  "Format a deterministic S-expression ground-truth packet for MODULE in GRAPH.
Sent to Agent Summarize targets so summaries stay grounded in real metrics and edges."
  (when (or (null graph) (null module))
    (return-from format-insight-ir-packet "(code-insight-packet :empty t)"))
  (let* ((id (insight-module-id module))
         (ins (loop for e in (module-incoming-edges graph id)
                    for i below 10 collect (insight-edge-source e)))
         (outs (loop for e in (module-outgoing-edges graph id)
                     for i below 10 collect (insight-edge-target e)))
         (syms (loop for s in (insight-module-symbols module)
                     for i below 10
                     collect (format nil "(~A ~A :line ~D)"
                                     (string-downcase (symbol-name (insight-symbol-kind s)))
                                     (insight-symbol-name s)
                                     (insight-symbol-line s))))
         (commits (loop for c in (insight-module-recent-commits module)
                        for i below 4
                        collect (format nil "~A: ~A"
                                        (insight-commit-hash c)
                                        (insight-commit-subject c)))))
    (with-output-to-string (s)
      (format s "(code-insight-packet~%")
      (format s "  :repo ~S :branch ~S :head ~S~%"
              (insight-graph-repo-id graph)
              (insight-graph-branch graph)
              (insight-graph-head-sha graph))
      (format s "  :module ~S :subsystem ~S :role :~A~%"
              id (insight-module-subsystem-name module)
              (string-downcase (symbol-name (insight-module-role module))))
      (when (plusp (length (insight-module-package-name module)))
        (format s "  :package ~S~%" (insight-module-package-name module)))
      (format s "  :metrics (:loc ~D :forms ~D :classes ~D :methods ~D :fan-in ~D :fan-out ~D :commits-7d ~D)~%"
              (insight-module-loc module)
              (insight-module-form-count module)
              (insight-module-class-count module)
              (insight-module-method-count module)
              (insight-module-fan-in module)
              (insight-module-fan-out module)
              (insight-module-commits-7d module))
      (format s "  :live-image (:state :~A :details ~S)~%"
              (string-downcase (symbol-name (insight-module-live-state module)))
              (insight-module-live-details module))
      (when (or (insight-module-cycle-p module)
                (plusp (length (insight-module-boundary-warn module))))
        (format s "  :drift (:cycle ~A :boundary ~S)~%"
                (if (insight-module-cycle-p module) "t" "nil")
                (insight-module-boundary-warn module)))
      (format s "  :incoming (~{~S~^ ~})~%" ins)
      (format s "  :outgoing (~{~S~^ ~})~%" outs)
      (format s "  :symbols (~{~A~^ ~})~%" syms)
      (when commits
        (format s "  :recent-commits (~{~S~^ ~})~%" commits))
      (format s ")"))))

(defun format-subsystem-ir-packet (graph subsystem)
  "Format a deterministic S-expression ground-truth IR packet for SUBSYSTEM in GRAPH."
  (when (or (null graph) (null subsystem))
    (return-from format-subsystem-ir-packet "(code-insight-subsystem-packet :empty t)"))
  (let* ((sid (insight-subsystem-id subsystem))
         (mods (sort (remove-if-not (lambda (m) (string= (insight-module-subsystem m) sid))
                                    (insight-graph-modules graph))
                     #'> :key #'insight-module-loc))
         (cycles (count-if #'insight-module-cycle-p mods))
         (monoliths (count-if (lambda (m) (>= (insight-module-loc m) 1500)) mods))
         (se (compute-subsystem-edges graph))
         (ins (loop for e in se when (string= (insight-subsystem-edge-target e) sid)
                    collect (insight-subsystem-edge-source e)))
         (outs (loop for e in se when (string= (insight-subsystem-edge-source e) sid)
                     collect (insight-subsystem-edge-target e)))
         (top-mods (loop for m in mods for i below 8 collect (insight-module-id m))))
    (with-output-to-string (s)
      (format s "(code-insight-subsystem-packet~%")
      (format s "  :repo ~S :branch ~S :subsystem ~S~%"
              (insight-graph-repo-id graph)
              (insight-graph-branch graph)
              (insight-subsystem-name subsystem))
      (format s "  :metrics (:files ~D :loc ~D :commits-7d ~D :cycles ~D :monoliths ~D)~%"
              (insight-subsystem-file-count subsystem)
              (insight-subsystem-loc subsystem)
              (insight-subsystem-commits-7d subsystem)
              cycles monoliths)
      (format s "  :callers (~{~S~^ ~})~%" ins)
      (format s "  :deps (~{~S~^ ~})~%" outs)
      (format s "  :top-modules (~{~S~^ ~})~%)" top-mods))))

(defun format-repo-ir-packet (repo-card)
  "Format a deterministic S-expression ground-truth IR packet for a workspace REPO-CARD."
  (if (null repo-card)
      "(code-insight-repo-packet :empty t)"
      (format nil
              "(code-insight-repo-packet~%  :repo ~S :path ~S :branch ~S~%  :lang ~S :files ~D :commits-7d ~D)"
              (insight-repo-card-name repo-card)
              (insight-repo-card-path repo-card)
              (insight-repo-card-branch repo-card)
              (insight-repo-card-primary-lang repo-card)
              (insight-repo-card-file-count repo-card)
              (insight-repo-card-commits-7d repo-card))))

(defun context-agent-action (lens kind obj)
  "Return a plist (:action-kind :label :prompt-prefix) tuned to the active Question LENS
and selected item KIND (:repo, :subsystem, or :module) + OBJ."
  (let ((issue-p (case kind
                   (:module (and obj (or (insight-module-cycle-p obj)
                                         (plusp (length (insight-module-boundary-warn obj)))
                                         (>= (insight-module-loc obj) 1500))))
                   (:subsystem t)
                   (t nil))))
    (cond
      ((eq lens :changed)
       (list :action-kind :review-diff
             :label "Review Blast Radius in agy"
             :prompt-prefix "Review recent changes, blast radius, and regression risks for"))
      ((and (eq lens :health) issue-p)
       (list :action-kind :refactor
             :label "Plan Refactor in agy"
             :prompt-prefix "Analyze the cycles, layer leaks, or monolith bloat and propose a concrete refactor plan for"))
      (t
       (list :action-kind :explain
             :label "Explain in agy (SIDE2)"
             :prompt-prefix "Summarize the architectural role, key responsibilities, coupling risks, and recent changes of")))))

(defun %build-agent-prompt (graph module &key (lens :structure))
  (let ((act (context-agent-action lens :module module)))
    (format nil
            "~A ~A in ~A in 3-4 concise sentences. Ground your explanation strictly in this deterministic Code Insight IR packet (and inspect the file if helpful):~%~%~A"
            (getf act :prompt-prefix)
            (insight-module-id module)
            (insight-graph-repo-id graph)
            (format-insight-ir-packet graph module))))

(defun %build-target-prompt (lens kind obj &key graph)
  (let ((act (context-agent-action lens kind obj)))
    (case kind
      (:module (%build-agent-prompt graph obj :lens lens))
      (:subsystem
       (format nil
               "~A subsystem ~A in ~A. Ground your answer in this deterministic Code Insight subsystem IR packet:~%~%~A"
               (getf act :prompt-prefix)
               (insight-subsystem-name obj)
               (if graph (insight-graph-repo-id graph) "repo")
               (format-subsystem-ir-packet graph obj)))
      (:repo
       (format nil
               "~A repository ~A (~A). Ground your answer in this workspace IR packet:~%~%~A"
               (getf act :prompt-prefix)
               (insight-repo-card-name obj)
               (insight-repo-card-path obj)
               (format-repo-ir-packet obj)))
      (t "Inspect the active Code Insight selection."))))

;;; ---------------------------------------------------------------------------
;;; 3. Pluggable Summarizer Targets (Default: New side2d agy Session)
;;; ---------------------------------------------------------------------------

(defvar *summarizer-targets* (make-hash-table :test #'eq)
  "Registry of pluggable Agent Summarize targets mapping keyword ID -> plist
(:id :label :kind :runner-fn).")

(defvar *side2-spawn-fn* nil
  "Optional test hook (TEMPLATE CWD TITLE PROMPT) -> PLIST overriding live side2d spawning.")

(defun register-summarizer-target (id label runner-fn &key (kind :side2))
  "Register or replace a pluggable Agent Summarize target under keyword ID.
RUNNER-FN takes (GRAPH MODULE &key ON-COMPLETE) and returns a status plist."
  (check-type id keyword)
  (check-type label string)
  (check-type runner-fn (or function symbol))
  (setf (gethash id *summarizer-targets*)
        (list :id id :label label :kind kind :runner-fn runner-fn))
  id)

(defun find-summarizer-target (id)
  "Look up a registered Agent Summarize target plist by keyword ID."
  (gethash id *summarizer-targets*))

(defun list-summarizer-targets ()
  "Return the ordered list of registered Agent Summarize target plists."
  (let ((preferred '(:side2-agy :side2-claude :side2-codex :side2-nanocoder
                     :cli-agy :cli-claude :cli-codex :cli-nanocoder :deterministic))
        (out nil)
        (seen (make-hash-table :test #'eq)))
    (dolist (id preferred)
      (let ((spec (gethash id *summarizer-targets*)))
        (when spec
          (setf (gethash id seen) t)
          (push spec out))))
    (maphash (lambda (k v)
               (unless (gethash k seen) (push v out)))
             *summarizer-targets*)
    (nreverse out)))

(defun %synthesize-deterministic-summary (graph module)
  (let* ((id (insight-module-id module))
         (ins (module-incoming-edges graph id))
         (outs (module-outgoing-edges graph id))
         (role-str (case (insight-module-role module)
                     (:core "a core foundation module")
                     (:hal "a native C11 HAL / FFI boundary module")
                     (:studio "a specialized studio/DSL module")
                     (:test "a verification test suite")
                     (t "an application module")))
         (sym-names (loop for s in (insight-module-symbols module)
                          for i below 4 collect (insight-symbol-name s)))
         (last-c (first (insight-module-recent-commits module))))
    (with-output-to-string (s)
      (format s "~A is ~A in ~A (~D LOC, ~D forms~@[, defs: ~{~A~^, ~}~])."
              (insight-module-name module) role-str (insight-module-subsystem-name module)
              (insight-module-loc module) (insight-module-form-count module)
              (when sym-names sym-names))
      (when (plusp (length ins))
        (format s " Used by ~D module~:P." (length ins)))
      (when (plusp (length outs))
        (format s " Depends on ~D module~:P." (length outs)))
      (when (insight-module-cycle-p module)
        (format s " Participates in a mutual dependency cycle."))
      (when (eq (insight-module-live-state module) :redefined)
        (format s " Live SBCL image differs from disk."))
      (when last-c
        (format s " Recent (~D/7d): ~A." (insight-module-commits-7d module)
                (insight-commit-subject last-c))))))

(defun %spawn-side2-agent-session (template graph module &key on-complete (lens :structure))
  "Open a new side2d session with TEMPLATE (:agy, :claude, :codex, :nanocoder)
and paste the grounded IR prompt into it."
  (let* ((cwd (let ((r (insight-graph-repo-root graph)))
                (if (and (plusp (length r)) (not (uiop:string-prefix-p "code-search://" r)))
                    r
                    (namestring (user-homedir-pathname)))))
         (title (format nil "Insight: ~A" (insight-module-stem module)))
         (prompt (%build-agent-prompt graph module :lens lens)))
    (when *side2-spawn-fn*
      (let ((res (funcall *side2-spawn-fn* template cwd title prompt)))
        (when on-complete (funcall on-complete res))
        (return-from %spawn-side2-agent-session res)))
    (let* ((daemons-fn (and (find-package "GENERIX.SIDE2")
                            (find-symbol "SIDE2-DAEMONS" "GENERIX.SIDE2")))
           (create-tab-fn (and (find-package "GENERIX.SIDE2")
                               (find-symbol "SIDE2-CREATE-TAB" "GENERIX.SIDE2")))
           (create-term-fn (and (find-package "GENERIX.SIDE2")
                                (find-symbol "SIDE2-CREATE-TERMINAL" "GENERIX.SIDE2")))
           (paste-fn (and (find-package "GENERIX.SIDE2")
                          (find-symbol "SIDE2-PASTE-TO-TERMINAL" "GENERIX.SIDE2")))
           (spaces-fn (and (find-package "GENERIX.SIDE2")
                           (find-symbol "SIDE2-DAEMON-SPACES" "GENERIX.SIDE2")))
           (tab-term-fn (and (find-package "GENERIX.SIDE2")
                             (find-symbol "SIDE2-TAB-ACTIVE-TERMINAL" "GENERIX.SIDE2")))
           (daemons (and daemons-fn (fboundp daemons-fn) (ignore-errors (funcall daemons-fn))))
           (daemon (first daemons)))
      (unless daemon
        (let ((fallback (list :ok nil
                              :mode :side2
                              :template template
                              :message "No live side2d daemon connected. Connect SIDE2 Desk or switch target to Deterministic / CLI.")))
          (when on-complete (funcall on-complete fallback))
          (return-from %spawn-side2-agent-session fallback)))
      (let* ((spaces (and spaces-fn (fboundp spaces-fn) (ignore-errors (funcall spaces-fn daemon))))
             (space (first spaces))
             (payload (concatenate 'string prompt (string #\Newline)))
             (on-term
               (lambda (term)
                 (when (and term paste-fn (fboundp paste-fn))
                   (ignore-errors (funcall paste-fn term payload)))
                 (let ((res (list :ok (not (null term))
                                  :mode :side2
                                  :template template
                                  :title title
                                  :message (if term
                                               (format nil "Opened new side2d ~A session (~A) with IR packet."
                                                       (string-downcase (symbol-name template)) title)
                                               "Requested side2d session; check SIDE2 Desk."))))
                   (when on-complete (funcall on-complete res))))))
        (cond
          ((and space create-tab-fn (fboundp create-tab-fn))
           (funcall create-tab-fn space
                    :title title :cwd cwd :template template
                    :continuation
                    (lambda (ok tab-or-err)
                      (let ((term (and ok tab-or-err tab-term-fn (fboundp tab-term-fn)
                                       (ignore-errors (funcall tab-term-fn tab-or-err)))))
                        (funcall on-term term))))
           (list :ok t :pending t :mode :side2 :template template :title title
                 :message (format nil "Launching new side2d ~A tab (~A)..."
                                  (string-downcase (symbol-name template)) title)))
          ((and create-term-fn (fboundp create-term-fn))
           (funcall create-term-fn daemon
                    :cwd cwd :template template
                    :continuation
                    (lambda (ok term-or-err)
                      (funcall on-term (and ok term-or-err))))
           (list :ok t :pending t :mode :side2 :template template :title title
                 :message (format nil "Launching new side2d ~A session..."
                                  (string-downcase (symbol-name template)))))
          (t
           (let ((res (list :ok nil :mode :side2 :template template
                            :message "side2d terminal creation API unavailable.")))
             (when on-complete (funcall on-complete res))
             res)))))))

(defun %run-cli-summarizer (cli-argv target-id graph module &key on-complete)
  (let* ((prompt (%build-agent-prompt graph module))
         (sha (%module-current-sha graph module))
         (repo-id (insight-graph-repo-id graph))
         (mod-id (insight-module-id module))
         (argv (append cli-argv (list prompt))))
    (generix.async:submit-async-job
     (lambda ()
       (handler-case
           (let ((out (%trim (%run-cmd argv))))
             (if (plusp (length out))
                 (let ((entry (store-module-summary repo-id mod-id out :target target-id :sha sha)))
                   (when on-complete (funcall on-complete (list :ok t :entry entry :text out)))
                   entry)
                 (let ((res (list :ok nil :message (format nil "CLI ~A returned no output." (first cli-argv)))))
                   (when on-complete (funcall on-complete res))
                   res)))
         (serious-condition (c)
           (let ((res (list :ok nil :message (format nil "CLI ~A failed: ~A" (first cli-argv) c))))
             (when on-complete (funcall on-complete res))
             res))))
     :name (format nil "Code Insight summarize (~A)" target-id)
     :channel nil)
    (list :ok t :pending t :mode :cli :target target-id
          :message (format nil "Running ~A in background..." (first cli-argv)))))

;; Register default built-in targets (:side2-agy is default!)
(register-summarizer-target
 :side2-agy "SIDE2: new agy"
 (lambda (g m &key on-complete) (%spawn-side2-agent-session :agy g m :on-complete on-complete))
 :kind :side2)

(register-summarizer-target
 :side2-claude "SIDE2: new claude"
 (lambda (g m &key on-complete) (%spawn-side2-agent-session :claude g m :on-complete on-complete))
 :kind :side2)

(register-summarizer-target
 :side2-codex "SIDE2: new codex"
 (lambda (g m &key on-complete) (%spawn-side2-agent-session :codex g m :on-complete on-complete))
 :kind :side2)

(register-summarizer-target
 :side2-nanocoder "SIDE2: new nanocoder"
 (lambda (g m &key on-complete) (%spawn-side2-agent-session :nanocoder g m :on-complete on-complete))
 :kind :side2)

(register-summarizer-target
 :cli-agy "CLI: agy (cached)"
 (lambda (g m &key on-complete) (%run-cli-summarizer '("agy" "-p") :cli-agy g m :on-complete on-complete))
 :kind :cli)

(register-summarizer-target
 :cli-claude "CLI: claude (cached)"
 (lambda (g m &key on-complete) (%run-cli-summarizer '("claude" "-p") :cli-claude g m :on-complete on-complete))
 :kind :cli)

(register-summarizer-target
 :cli-codex "CLI: codex (cached)"
 (lambda (g m &key on-complete) (%run-cli-summarizer '("codex" "exec") :cli-codex g m :on-complete on-complete))
 :kind :cli)

(register-summarizer-target
 :deterministic "Deterministic IR"
 (lambda (g m &key on-complete)
   (let* ((txt (%synthesize-deterministic-summary g m))
          (entry (store-module-summary (insight-graph-repo-id g)
                                       (insight-module-id m)
                                       txt
                                       :target :deterministic
                                       :sha (%module-current-sha g m)))
          (res (list :ok t :entry entry :text txt :message "Generated deterministic IR summary.")))
     (when on-complete (funcall on-complete res))
     res))
 :kind :deterministic)

(defun summarize-module (graph module &key target on-complete)
  "Run pluggable Agent Summarize on MODULE in GRAPH using TARGET
(defaults to :code-insight-summarizer-target setting, which defaults to :side2-agy)."
  (let* ((tid (or target
                  (ignore-errors (setting-value :code-insight-summarizer-target))
                  :side2-agy))
         (spec (or (find-summarizer-target tid)
                   (find-summarizer-target :side2-agy))))
    (funcall (getf spec :runner-fn) graph module :on-complete on-complete)))

(defun summarize-target (kind obj &key graph (lens :structure) target on-complete)
  "Run pluggable context-aware Agent Summarize on KIND (:repo, :subsystem, or :module) + OBJ,
tailoring the prompt to LENS (:structure, :changed, :health, :live) and launching TARGET."
  (when (and (eq kind :module) graph obj (eq lens :structure))
    (return-from summarize-target
      (summarize-module graph obj :target target :on-complete on-complete)))
  (let* ((tid (or target
                  (ignore-errors (setting-value :code-insight-summarizer-target))
                  :side2-agy))
         (title (case kind
                  (:repo (format nil "Insight: ~A" (insight-repo-card-name obj)))
                  (:subsystem (format nil "Insight: ~A" (insight-subsystem-name obj)))
                  (:module (format nil "Insight: ~A" (insight-module-stem obj)))
                  (t "Insight")))
         (cwd (cond
                ((eq kind :repo) (insight-repo-card-path obj))
                ((and graph (plusp (length (insight-graph-repo-root graph)))
                      (not (uiop:string-prefix-p "code-search://" (insight-graph-repo-root graph))))
                 (insight-graph-repo-root graph))
                (t (namestring (user-homedir-pathname)))))
         (prompt (%build-target-prompt lens kind obj :graph graph)))
    (case tid
      (:deterministic
       (let* ((txt (case kind
                     (:module (%synthesize-deterministic-summary graph obj))
                     (:subsystem (subsystem-blurb obj))
                     (:repo (format nil "~A (~A): ~D files, ~D commits/7d, primary ~A."
                                    (insight-repo-card-name obj)
                                    (insight-repo-card-branch obj)
                                    (insight-repo-card-file-count obj)
                                    (insight-repo-card-commits-7d obj)
                                    (insight-repo-card-primary-lang obj)))
                     (t "")))
              (res (list :ok t :text txt :message "Generated deterministic IR summary.")))
         (when (and (eq kind :module) graph obj)
           (store-module-summary (insight-graph-repo-id graph) (insight-module-id obj)
                                 txt :target :deterministic :sha (%module-current-sha graph obj)))
         (when on-complete (funcall on-complete res))
         res))
      ((:side2-agy :side2-claude :side2-codex :side2-nanocoder)
       (let ((tmpl (case tid
                     (:side2-claude :claude)
                     (:side2-codex :codex)
                     (:side2-nanocoder :nanocoder)
                     (t :agy))))
         (when *side2-spawn-fn*
           (let ((res (funcall *side2-spawn-fn* tmpl cwd title prompt)))
             (when on-complete (funcall on-complete res))
             (return-from summarize-target res)))
         ;; Reuse %spawn-side2-agent-session via lightweight proxy when module, else direct side2 call
         (if (and (eq kind :module) graph obj)
             (%spawn-side2-agent-session tmpl graph obj :on-complete on-complete :lens lens)
             (let* ((daemons-fn (and (find-package "GENERIX.SIDE2")
                                     (find-symbol "SIDE2-DAEMONS" "GENERIX.SIDE2")))
                    (create-tab-fn (and (find-package "GENERIX.SIDE2")
                                        (find-symbol "SIDE2-CREATE-TAB" "GENERIX.SIDE2")))
                    (paste-fn (and (find-package "GENERIX.SIDE2")
                                   (find-symbol "SIDE2-PASTE-TO-TERMINAL" "GENERIX.SIDE2")))
                    (spaces-fn (and (find-package "GENERIX.SIDE2")
                                    (find-symbol "SIDE2-DAEMON-SPACES" "GENERIX.SIDE2")))
                    (tab-term-fn (and (find-package "GENERIX.SIDE2")
                                      (find-symbol "SIDE2-TAB-ACTIVE-TERMINAL" "GENERIX.SIDE2")))
                    (daemon (first (and daemons-fn (fboundp daemons-fn) (ignore-errors (funcall daemons-fn)))))
                    (space (first (and daemon spaces-fn (fboundp spaces-fn) (ignore-errors (funcall spaces-fn daemon))))))
               (if (and space create-tab-fn (fboundp create-tab-fn))
                   (progn
                     (funcall create-tab-fn space :title title :cwd cwd :template tmpl
                              :continuation
                              (lambda (ok tab-or-err)
                                (let ((term (and ok tab-or-err tab-term-fn (fboundp tab-term-fn)
                                                 (ignore-errors (funcall tab-term-fn tab-or-err)))))
                                  (when (and term paste-fn (fboundp paste-fn))
                                    (ignore-errors (funcall paste-fn term (concatenate 'string prompt (string #\Newline)))))
                                  (when on-complete
                                    (funcall on-complete
                                             (list :ok (not (null term)) :mode :side2 :template tmpl :title title
                                                   :message (format nil "Opened side2d ~A tab (~A)."
                                                                    (string-downcase (symbol-name tmpl)) title)))))))
                     (list :ok t :pending t :mode :side2 :template tmpl :title title
                           :message (format nil "Launching side2d ~A tab (~A)..."
                                            (string-downcase (symbol-name tmpl)) title)))
                   (let ((res (list :ok nil :mode :side2 :template tmpl
                                    :message "No live side2d daemon connected. Connect SIDE2 Desk or switch target.")))
                     (when on-complete (funcall on-complete res))
                     res))))))
      (t
       (if (and (eq kind :module) graph obj)
           (summarize-module graph obj :target tid :on-complete on-complete)
           (let ((res (list :ok nil :message "CLI summarizer applies to individual modules; select a module or use SIDE2.")))
             (when on-complete (funcall on-complete res))
             res))))))
