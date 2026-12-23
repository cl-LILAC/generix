;;;; Headless tests for Side2 Activity Timestamps, Hierarchy-Preserving Sort/Filter,
;;;; Cached Age Badges, and Safe Stale Thread Cleanup Modal.

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.side2-sort-cleanup-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.side2
        #:generix.notifications #:generix.test-helpers)
  (:local-nicknames (#:mc #:generix.side2-ui)
                    (#:wb #:generix.workbench)
                    (#:th #:generix.theme)))
(in-package #:generix.side2-sort-cleanup-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defvar *test-dir*
  (let* ((base (or (sb-posix:getenv "XDG_RUNTIME_DIR") (namestring (truename "build/"))))
         (dir (format nil "~A/generix-side2-sort-cleanup-~D"
                      (string-right-trim "/" base) (sb-posix:getpid))))
    (ensure-directories-exist (uiop:ensure-directory-pathname dir))
    dir))

(sb-posix:setenv "SIDE2_WS_SOCKET" (format nil "~A/nothing.sock" *test-dir*) 1)
(setf mc:*side2-auto-connect* nil
      mc:*side2-names-persist-p* nil
      *side2-activity-path* (merge-pathnames "side2-activity.sexp" (uiop:ensure-directory-pathname *test-dir*))
      *side2-activity-persist-p* t
      *side2-activity-flush-interval-ms* 0)

(defvar *fake-now-ms* 1800000000000) ; deterministic base clock (multiple of 60,000)
(setf *side2-now-ms-fn* (lambda () *fake-now-ms*))

(defconstant +min-ms+ (* 60 1000))
(defconstant +hour-ms+ (* 60 60 1000))
(defconstant +day-ms+ (* 24 60 60 1000))

(defvar *session* nil)
(defun pump (&optional (n 1) (timeout-ms 0))
  (dotimes (i n) (session-step *session* :timeout-ms timeout-ms)))

(defun deliver (tr msg)
  (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
  (side2-poll))

(defun drain-sent (tr)
  (loop for entry = (cl-side2:mock-transport-pop-sent tr)
        while entry
        for parsed = (ignore-errors (cl-side2:json-parse (cdr entry)))
        when parsed collect parsed))

(defun make-workspace-payload (spaces-spec &optional (rev 1))
  "SPACES-SPEC: list of (sp-id sp-name ((tab-id tab-title (sid ...)) ...))."
  (let ((spaces-vec (make-array (length spaces-spec)))
        (tabs-list nil))
    (loop for sp in spaces-spec
          for idx from 0
          do (destructuring-bind (sp-id sp-name tab-specs) sp
               (let ((tab-ids (mapcar #'first tab-specs)))
                 (setf (aref spaces-vec idx)
                       (cl-side2:jhash "space_id" (format nil "~D" sp-id)
                                       "name" sp-name
                                       "tab_order" (coerce (mapcar (lambda (id) (format nil "~D" id)) tab-ids) 'vector)
                                       "active_tab_id" (if tab-ids (format nil "~D" (first tab-ids)) "0")))
                 (dolist (tb tab-specs)
                   (destructuring-bind (tb-id tb-title pane-sids) tb
                     (let ((shells (coerce
                                    (loop for sid in pane-sids
                                          collect (cl-side2:jhash "kind" "terminal"
                                                                  "session_id" (format nil "~D" sid)))
                                    'vector)))
                       (push (cl-side2:jhash "tab_id" (format nil "~D" tb-id)
                                             "space_id" (format nil "~D" sp-id)
                                             "title" tb-title
                                             "active_shell" 0
                                             "shells" shells)
                             tabs-list)))))))
    (cl-side2:jhash
     "rev" rev
     "active_space_id" (if spaces-spec (format nil "~D" (first (first spaces-spec))) "0")
     "spaces" spaces-vec
     "tabs" (coerce (nreverse tabs-list) 'vector))))

(defun make-terminal-json (spec)
  "SPEC: (sid harness state detail &key alive created-at-ms last-activity-ms unread)"
  (destructuring-bind (sid harness state detail &key (alive t) created-at-ms last-activity-ms unread) spec
    (let ((h (cl-side2:jhash "session_id" (format nil "~D" sid)
                             "alive" (if alive :true :false)
                             "cols" 80 "rows" 24
                             "harness" harness
                             "state" state
                             "detail" detail)))
      (when unread (setf (gethash "unread" h) :true))
      (when created-at-ms (setf (gethash "created_at_ms" h) created-at-ms))
      (when last-activity-ms (setf (gethash "last_activity_ms" h) last-activity-ms))
      h)))

(defun make-welcome (peer-id daemon-id spaces-spec terminals-spec &optional (rev 1))
  (cl-side2:jhash
   "type" "welcome"
   "protocol" "side2.v2"
   "peer_id" peer-id
   "epoch" "1"
   "daemon_id" (format nil "~D" daemon-id)
   "workspace" (make-workspace-payload spaces-spec rev)
   "terminals" (coerce (mapcar #'make-terminal-json terminals-spec) 'vector)))

;;; ---------------------------------------------------------------------------
;;; 1. Docstring Audit & Command Registration
;;; ---------------------------------------------------------------------------

(defun doc-and-command-tests ()
  (let* ((new-syms '(generix.side2:side2-terminal-created-at-ms
                     generix.side2:side2-terminal-last-activity-ms
                     generix.side2:*side2-now-ms-fn*
                     generix.side2:side2-default-now-ms
                     generix.side2:side2-now-ms
                     generix.side2:+side2-stale-threshold-ms+
                     generix.side2:+side2-default-cleanup-threshold-ms+
                     generix.side2:*side2-activity-path*
                     generix.side2:*side2-activity-persist-p*
                     generix.side2:*side2-activity-flush-interval-ms*
                     generix.side2:side2-load-activity-timestamps
                     generix.side2:side2-save-activity-timestamps
                     generix.side2:side2-flush-activity-timestamps
                     generix.side2:side2-record-terminal-activity
                     generix.side2:side2-object-last-activity-ms
                     generix.side2:side2-space-last-activity-ms
                     generix.side2:side2-tab-last-activity-ms
                     generix.side2:side2-daemon-last-activity-ms
                     generix.side2:side2-object-age-ms
                     generix.side2:side2-object-stale-p
                     generix.protocol:open-side2-cleanup
                     mc:*side2-tree-sort-modes*
                     mc:*side2-tree-filter-modes*
                     mc:side2-tree-sort-mode
                     mc:set-side2-tree-sort-mode
                     mc:cycle-side2-tree-sort-mode
                     mc:side2-tree-filter-mode
                     mc:set-side2-tree-filter-mode
                     mc:cycle-side2-tree-filter-mode
                     mc:side2-format-age-badge
                     mc:side2-format-cleanup-age
                     mc:side2-refresh-age-badge-cache
                     mc:side2-cached-row-age-badge
                     mc:side2-sync-age-badges
                     mc:side2-sorted-filtered-tree-rows
                     mc:side2-empty-filter-row
                     mc:side2-cleanup-dialog-panel
                     mc:side2-cleanup-list-widget
                     mc:side2-cleanup-candidate
                     mc:cleanup-candidate-terminal
                     mc:cleanup-candidate-daemon
                     mc:cleanup-candidate-pane
                     mc:cleanup-candidate-tab
                     mc:cleanup-candidate-space
                     mc:cleanup-candidate-age-ms
                     mc:cleanup-candidate-age-label
                     mc:cleanup-candidate-state-label
                     mc:cleanup-candidate-protected-p
                     mc:side2-cleanup-candidates
                     mc:side2-open-cleanup-dialog
                     mc:side2-close-cleanup-dialog
                     mc:side2-cleanup-set-threshold-hours
                     mc:side2-cleanup-set-include-active
                     mc:side2-cleanup-toggle-candidate
                     mc:side2-cleanup-select-all
                     mc:side2-cleanup-select-none
                     mc:side2-cleanup-included-candidates
                     mc:side2-cleanup-excluded-count
                     mc:side2-cleanup-execute
                     mc:ensure-side2-cleanup-controls
                     mc:refresh-side2-cleanup-controls
                     mc:open-side2-cleanup))
         (missing (remove-if-not
                   (lambda (e) (member (second e) new-syms))
                   (wb:audit-exported-docstrings
                    '(:generix.side2 :generix.side2-ui :generix.protocol :generix.session)))))
    (check "All new exported symbols pass audit-exported-docstrings"
      (null missing))
    (let ((cmd (find-command 'open-side2-cleanup)))
      (check "Desktop command open-side2-cleanup is registered and documented"
        (and cmd
             (stringp (command-documentation cmd))
             (plusp (length (command-documentation cmd))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Activity Timestamp Sync & Persisted Fallback Round-Trip
;;; ---------------------------------------------------------------------------

(defun timestamp-sync-and-persistence-tests ()
  (setf *fake-now-ms* 1800000000000)
  (let ((act-file (merge-pathnames "persist-roundtrip.sexp" (uiop:ensure-directory-pathname *test-dir*))))
    (when (probe-file act-file) (delete-file act-file))
    (let ((*side2-activity-path* act-file)
          (*side2-activity-persist-p* t)
          (*side2-activity-flush-interval-ms* 0))
      ;; 2a. Modern peer supplying created_at_ms & last_activity_ms
      (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
             (ep (side2-connect :name "modern-host" :transport tr))
             (t-old (- *fake-now-ms* (* 50 +hour-ms+)))
             (t-mid (- *fake-now-ms* (* 10 +hour-ms+)))
             (t-new (- *fake-now-ms* (* 4 +min-ms+))))
        (unwind-protect
             (progn
               (deliver tr
                        (make-welcome
                         "modern-host" 801
                         '((10 "MainSpace" ((20 "TabA" (100 101))
                                            (21 "TabB" (102)))))
                         `((100 "claude" "idle" "Old" :created-at-ms ,(- t-old +day-ms+) :last-activity-ms ,t-old)
                           (101 "codex"  "working" "Fresh" :created-at-ms ,t-mid :last-activity-ms ,t-new)
                           (102 "shell"  "unknown" "" :created-at-ms ,t-old :last-activity-ms ,t-old))))
               (let* ((d (endpoint-daemon ep))
                      (sp (side2-find-space d 10))
                      (ta (side2-find-tab d 20))
                      (tb (side2-find-tab d 21))
                      (tm100 (side2-find-terminal d 100))
                      (tm101 (side2-find-terminal d 101)))
                 (check "Server created_at_ms and last_activity_ms project onto side2-terminal"
                   (and (= (side2-terminal-created-at-ms tm100) (- t-old +day-ms+))
                        (= (side2-terminal-last-activity-ms tm100) t-old)
                        (= (side2-terminal-created-at-ms tm101) t-mid)
                        (= (side2-terminal-last-activity-ms tm101) t-new)))
                 (check "Tab, Space, and Daemon rollup helpers return newest child last-activity-ms"
                   (and (= (side2-tab-last-activity-ms ta) t-new)
                        (= (side2-tab-last-activity-ms tb) t-old)
                        (= (side2-space-last-activity-ms sp) t-new)
                        (= (side2-daemon-last-activity-ms d) t-new)
                        (= (side2-object-last-activity-ms ep) t-new)))
                 (check "Staleness check triggers at >=48h (172,800,000 ms) and respects custom thresholds"
                   (and (side2-object-stale-p tm100)
                        (side2-object-stale-p tb)
                        (not (side2-object-stale-p tm101))
                        (not (side2-object-stale-p ta))
                        (not (side2-object-stale-p tm100 :threshold-ms (* 60 +hour-ms+)))
                        (side2-object-stale-p tm101 :threshold-ms (* 3 +min-ms+))))))
          (side2-disconnect ep)))

      ;; 2b. Older peer omitting timestamps -> persisted fallback round-trip + monotonic advance
      (let* ((t-seed 1799000000000)
             (t-bump (+ t-seed (* 2 +hour-ms+)))
             (t-later (+ t-bump (* 30 +hour-ms+))))
        (setf *fake-now-ms* t-seed)
        (let* ((tr1 (cl-side2:make-mock-transport :auto-open-p t))
               (ep1 (side2-connect :name "legacy-host" :transport tr1)))
          (unwind-protect
               (progn
                 (deliver tr1
                          (make-welcome
                           "legacy-host" 802
                           '((1 "LegacySpace" ((2 "LegacyTab" (50 51)))))
                           '((50 "claude" "idle" "Quiet")
                             (51 "codex" "idle" "BusyLater"))))
                 (let* ((d (endpoint-daemon ep1))
                        (tm50 (side2-find-terminal d 50))
                        (tm51 (side2-find-terminal d 51)))
                   (check "Older peer without timestamps seeds fallback to current clock and saves to disk"
                     (and (= (side2-terminal-created-at-ms tm50) t-seed)
                          (= (side2-terminal-last-activity-ms tm50) t-seed)
                          (probe-file act-file)))
                   ;; Advance clock and fire a live terminal.status transition on session 51 only
                   (setf *fake-now-ms* t-bump)
                   (deliver tr1
                            (cl-side2:jhash "type" "event" "event" "terminal.status"
                                            "data" (cl-side2:jhash "session_id" "51"
                                                                   "alive" :true
                                                                   "state" "working"
                                                                   "harness" "codex"
                                                                   "detail" "Running tests")))
                   (side2-flush-activity-timestamps :force t)
                   (check "Live state transition advances fallback last-activity-ms monotonically for changed session only"
                     (and (= (side2-terminal-last-activity-ms tm51) t-bump)
                          (= (side2-terminal-created-at-ms tm51) t-seed)
                          (= (side2-terminal-last-activity-ms tm50) t-seed)))))
            (side2-disconnect ep1)))

        ;; Simulate full restart 30 hours later: reload from disk without clobbering persisted timestamps
        (setf *fake-now-ms* t-later
              generix.side2::*side2-activity-loaded-path* :unloaded)
        (clrhash generix.side2::*side2-activity-table*)
        ;; Also clear cached daemon object to simulate fresh process
        (remhash 802 generix.side2::*daemons*)
        (let* ((tr2 (cl-side2:make-mock-transport :auto-open-p t))
               (ep2 (side2-connect :name "legacy-host" :transport tr2)))
          (unwind-protect
               (progn
                 (deliver tr2
                          (make-welcome
                           "legacy-host" 802
                           '((1 "LegacySpace" ((2 "LegacyTab" (50 51)))))
                           '((50 "claude" "idle" "Quiet")
                             (51 "codex" "idle" "Finished"))))
                 (let* ((d (endpoint-daemon ep2))
                        (tm50 (side2-find-terminal d 50))
                        (tm51 (side2-find-terminal d 51)))
                   (check "After restart, persisted fallback restores exact timestamps for older peer without clobbering"
                     (and (= (side2-terminal-created-at-ms tm50) t-seed)
                          (= (side2-terminal-last-activity-ms tm50) t-seed)
                          (= (side2-terminal-created-at-ms tm51) t-seed)
                          (= (side2-terminal-last-activity-ms tm51) t-bump)
                          (= (side2-object-age-ms tm51) (* 30 +hour-ms+))))))
            (side2-disconnect ep2)))

        ;; Verify safe reader (*read-eval* NIL) refuses malicious #. payloads
        (let ((bad-file (merge-pathnames "bad-activity.sexp" (uiop:ensure-directory-pathname *test-dir*))))
          (with-open-file (out bad-file :direction :output :if-exists :supersede)
            (write-string "(:schema :generix-side2-activity :version 1 :entries #.(error \"pwned\"))" out))
          (let ((tbl (side2-load-activity-timestamps :path bad-file :force t)))
            (check "Safe activity loader uses *read-eval* NIL and ignores #. payloads safely"
              (and (hash-table-p tbl) (zerop (hash-table-count tbl)))))
          (ignore-errors (delete-file bad-file)))
        (ignore-errors (delete-file act-file))))))

;;; ---------------------------------------------------------------------------
;;; 3. Age Badge Formatting & Minute-Bucket Caching
;;; ---------------------------------------------------------------------------

(defun age-badge-and-cache-tests ()
  (check "side2-format-age-badge formats compact ASCII badges accurately"
    (and (string= "now" (mc:side2-format-age-badge 0))
         (string= "now" (mc:side2-format-age-badge 59000))
         (string= "1m"  (mc:side2-format-age-badge 60000))
         (string= "4m"  (mc:side2-format-age-badge (* 4 +min-ms+)))
         (string= "59m" (mc:side2-format-age-badge (* 59 +min-ms+)))
         (string= "1h"  (mc:side2-format-age-badge +hour-ms+))
         (string= "3h"  (mc:side2-format-age-badge (* 3 +hour-ms+)))
         (string= "23h" (mc:side2-format-age-badge (* 23 +hour-ms+)))
         (string= "1d"  (mc:side2-format-age-badge +day-ms+))
         (string= "3d"  (mc:side2-format-age-badge (* 3 +day-ms+)))
         (null (mc:side2-format-age-badge nil))))
  (check "side2-format-cleanup-age shows hours up to 48h and days at >=48h"
    (and (string= "12h" (mc:side2-format-cleanup-age (* 12 +hour-ms+)))
         (string= "36h" (mc:side2-format-cleanup-age (* 36 +hour-ms+)))
         (string= "2d"  (mc:side2-format-cleanup-age (* 48 +hour-ms+)))
         (string= "3d"  (mc:side2-format-cleanup-age (* 72 +hour-ms+)))))

  (setf *fake-now-ms* 1800000000000)
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "badge-host" :transport tr)))
    (unwind-protect
         (progn
           (deliver tr
                    (make-welcome
                     "badge-host" 803
                     '((1 "Space1" ((2 "Tab1" (10 11)))))
                     `((10 "claude" "idle" "Fresh" :last-activity-ms ,(- *fake-now-ms* (* 4 +min-ms+)))
                       (11 "codex"  "idle" "Stale" :last-activity-ms ,(- *fake-now-ms* (* 72 +hour-ms+))))))
           (let* ((d (endpoint-daemon ep))
                  (t10 (side2-find-terminal d 10))
                  (t11 (side2-find-terminal d 11)))
             (mc:side2-refresh-age-badge-cache *fake-now-ms* t)
             (multiple-value-bind (txt10 w10 st10) (mc:side2-cached-row-age-badge t10)
               (multiple-value-bind (txt11 w11 st11) (mc:side2-cached-row-age-badge t11)
                 (check "Cached age badges store text, pixel width, and >=48h staleness flag"
                   (and (string= "4m" txt10) (plusp w10) (not st10)
                        (string= "3d" txt11) (plusp w11) st11))))
             ;; Same minute bucket -> no rebuild & 0 B
             (check "Same minute bucket does not rebuild age badge cache"
               (not (mc:side2-refresh-age-badge-cache (+ *fake-now-ms* 30000))))
             ;; Advance into next minute bucket -> rebuilds and updates 4m -> 5m
             (incf *fake-now-ms* +min-ms+)
             (check "Advancing to next minute bucket rebuilds cache and updates badge text"
               (and (mc:side2-refresh-age-badge-cache *fake-now-ms*)
                    (string= "5m" (mc:side2-cached-row-age-badge t10))))))
      (side2-disconnect ep))))

;;; ---------------------------------------------------------------------------
;;; 4. Hierarchy-Preserving Sort (4 modes) & Filter (3 modes) on Full & Detached
;;; ---------------------------------------------------------------------------

(defun row-child-ids (rows)
  (mapcar (lambda (r)
            (let ((o (first r)))
              (typecase o
                (side2-daemon (list :daemon (side2-daemon-id o)))
                (side2-space (list :space (side2-object-id o)))
                (side2-tab (list :tab (side2-object-id o)))
                (side2-pane (list :pane (and (side2-pane-terminal o)
                                             (side2-object-id (side2-pane-terminal o)))))
                (t o))))
          rows))

(defun sort-and-filter-tests ()
  (setf *fake-now-ms* 1800000000000)
  (let* ((tr-a (cl-side2:make-mock-transport :auto-open-p t))
         (ep-a (side2-connect :name "host-a" :transport tr-a))
         (tr-b (cl-side2:make-mock-transport :auto-open-p t))
         (ep-b (side2-connect :name "host-b" :transport tr-b))
         (t-5m  (- *fake-now-ms* (* 5 +min-ms+)))
         (t-2h  (- *fake-now-ms* (* 2 +hour-ms+)))
         (t-10h (- *fake-now-ms* (* 10 +hour-ms+)))
         (t-60h (- *fake-now-ms* (* 60 +hour-ms+)))
         (t-96h (- *fake-now-ms* (* 96 +hour-ms+))))
    (unwind-protect
         (progn
           ;; Host A:
           ;;   Space 10 ("OldSpace"): Tab 20 ("StaleTab"): 101 (idle 96h), 102 (exited 60h)
           ;;   Space 11 ("MixSpace"): Tab 21 ("WorkTab"):  103 (working 2h), 104 (idle 5m)
           ;;   Space 12 ("EmptySpace"): no tabs!
           (deliver tr-a
                    (make-welcome
                     "host-a" 810
                     '((10 "OldSpace"   ((20 "StaleTab" (101 102))))
                       (11 "MixSpace"   ((21 "WorkTab"  (103 104))))
                       (12 "EmptySpace" ()))
                     `((101 "claude" "idle"    "Old idle" :last-activity-ms ,t-96h)
                       (102 "codex"  "exited"  "Done"     :alive nil :last-activity-ms ,t-60h)
                       (103 "codex"  "working" "Building" :last-activity-ms ,t-2h)
                       (104 "shell"  "unknown" ""         :last-activity-ms ,t-5m))))
           ;; Host B:
           ;;   Space 30 ("BlockedSpace"): Tab 40 ("AskTab"): 201 (blocked 10h)
           ;;                              Tab 41 ("IdleTab"): 202 (idle 60h)
           (deliver tr-b
                    (make-welcome
                     "host-b" 820
                     '((30 "BlockedSpace" ((40 "AskTab"  (201))
                                           (41 "IdleTab" (202)))))
                     `((201 "claude" "blocked" "Need answer" :last-activity-ms ,t-10h)
                       (202 "shell"  "unknown" ""            :last-activity-ms ,t-60h))))

           (let* ((w (invoke-command 'open-side2-mission-control nil))
                  (app (native-window-app w))
                  (da (endpoint-daemon ep-a))
                  (db (endpoint-daemon ep-b)))
             (unwind-protect
                  (progn
                    (pump 2)
                    ;; Verify sidebar header controls are mounted
                    (check "Sidebar header controls (:tree-sort-btn, :tree-filter-btn, :tree-cleanup-btn) exist"
                      (and (mc::widget app :tree-controls-bar)
                           (mc::widget app :tree-sort-btn)
                           (mc::widget app :tree-filter-btn)
                           (mc::widget app :tree-cleanup-btn)
                           (string= "SORT: Default" (ui-label-text (mc::widget app :tree-sort-btn)))
                           (string= "SHOW: All" (ui-label-text (mc::widget app :tree-filter-btn)))
                           (string= "CLEANUP" (ui-label-text (mc::widget app :tree-cleanup-btn)))))

                    ;; 1. Default sort: preserves daemon order (host-a then host-b; spaces 10, 11, 12)
                    (let* ((rows (ui-rows (mc::widget app :tree)))
                           (a-row (find da rows :key #'first)))
                      (check ":default sort preserves daemon order and Host -> Space -> Tab -> Shell nesting"
                        (and (equal (row-child-ids rows) '((:daemon 810) (:daemon 820)))
                             (equal (row-child-ids (cddr a-row))
                                    '((:space 10) (:space 11) (:space 12))))))

                    ;; 2. Active sort: flattens into globally sorted individual agents/shells:
                    ;;    201 (:blocked) > 103 (:working) > 104 (plain shell 5m) > 202 (:idle 60h) > 101 (:idle 96h) > 102 (:exited)
                    (mc:cycle-side2-tree-sort-mode app)
                    (let ((rows (ui-rows (mc::widget app :tree))))
                      (check ":active sort flattens into globally sorted individual agents/shells (:blocked > :working > :idle > :exited)"
                        (and (eq :active (mc:side2-tree-sort-mode app))
                             (string= "SORT: Active" (ui-label-text (mc::widget app :tree-sort-btn)))
                             (every (lambda (r) (null (cddr r))) rows)
                             (equal (row-child-ids rows)
                                    '((:pane 201) (:pane 103) (:pane 104) (:pane 202) (:pane 101) (:pane 102)))
                             (search "MixSpace" (second (second rows))))))

                    ;; 3. Recent sort: flattens into newest last-activity-ms first globally:
                    ;;    104 (5m) > 103 (2h) > 201 (10h) > 102 (60h) / 202 (60h) > 101 (96h)
                    (mc:cycle-side2-tree-sort-mode app)
                    (let ((rows (ui-rows (mc::widget app :tree))))
                      (check ":recent sort flattens into newest last-activity-ms first globally"
                        (and (eq :recent (mc:side2-tree-sort-mode app))
                             (string= "SORT: Recent" (ui-label-text (mc::widget app :tree-sort-btn)))
                             (every (lambda (r) (null (cddr r))) rows)
                             (equal (subseq (row-child-ids rows) 0 3)
                                    '((:pane 104) (:pane 103) (:pane 201)))
                             (equal (car (last (row-child-ids rows))) '(:pane 101)))))

                    ;; 4. Stale >48h sort: flattens into oldest last-activity-ms first globally:
                    ;;    101 (96h) first, 104 (5m) last
                    (mc:cycle-side2-tree-sort-mode app)
                    (let ((rows (ui-rows (mc::widget app :tree))))
                      (check ":stale-48h sort flattens into oldest/stale >48h shells first globally"
                        (and (eq :stale-48h (mc:side2-tree-sort-mode app))
                             (string= "SORT: Stale>48h" (ui-label-text (mc::widget app :tree-sort-btn)))
                             (every (lambda (r) (null (cddr r))) rows)
                             (equal (first (row-child-ids rows)) '(:pane 101))
                             (equal (car (last (row-child-ids rows))) '(:pane 104)))))

                    ;; 4b. Inline `/` tree filter, hover tooltips (0 B steady), and right-click Rename/Delete menu
                    (mc:set-side2-tree-sort-mode app :default)
                    (mc:open-side2-tree-search app "MixSpace")
                    (pump 2)
                    (let ((rows (ui-rows (mc::widget app :tree))))
                      (check "Inline `/` tree search filters rows by space/name cleanly"
                        (and (ui-visible-p (mc::widget app :tree-search-bar))
                             (string= "MixSpace" (mc:side2-tree-search-query app))
                             (= 1 (length rows))
                             (equal (row-child-ids (cddr (first rows))) '((:space 11))))))
                    (mc:set-side2-tree-search-query app "zzzz-no-such-agent")
                    (pump 2)
                    (let ((rows (ui-rows (mc::widget app :tree))))
                      (check "Inline `/` search with zero matches shows clean inline empty message"
                        (and (= 1 (length rows))
                             (typep (first (first rows)) 'mc:side2-empty-filter-row)
                             (search "zzzz-no-such-agent" (second (first rows))))))
                    (mc:close-side2-tree-search app :clear t :focus-tree t)
                    (pump 2)
                    (let* ((p103 (side2-terminal-pane (side2-find-terminal da 103)))
                           (tip1 (mc:side2-tree-row-tooltip p103))
                           (tip2 (mc:side2-tree-row-tooltip p103))
                           (tbtn (mc::widget app :term-session))
                           (ttip (ui-tooltip tbtn)))
                      (check "Side2 tree row tooltips and prominent terminal-bar tooltip return cached EQ plists"
                        (and (eq tip1 tip2)
                             (listp tip1)
                             (stringp (getf tip1 :title))
                             (>= (mc::button-max-w tbtn) 240)
                             (or (null (mc::term-terminal (mc::widget app :terminal-view)))
                                 (and (listp ttip) (stringp (getf ttip :title))))))
                      ;; Right-click context menu exposes Rename & Delete/Close
                      (mc:side2-open-tree-row-menu app p103 200 200)
                      (let* ((pmenu (generix.session:session-presentation-menu *session*))
                             (labels (map 'list #'generix.presentation-menu:presentation-menu-item-label
                                          (generix.presentation-menu:presentation-menu-items pmenu))))
                        (check "Right-click context menu on tree row exposes Rename and Close/Delete actions"
                          (and (generix.presentation-menu:presentation-menu-open-p pmenu)
                               (member "Rename" labels :test #'string=)
                               (some (lambda (l) (search "Delete" l)) labels)))
                        (generix.presentation-menu:presentation-menu-close pmenu)))

                    ;; 5. Filter :active -> keeps 103 (working), 104 (plain shell 5m), 201 (blocked);
                    ;;    drops 101 (stale 96h), 102 (exited), 202 (stale 60h), OldSpace, EmptySpace, IdleTab!
                    (mc:set-side2-tree-sort-mode app :default)
                    (mc:cycle-side2-tree-filter-mode app)
                    (let* ((rows (ui-rows (mc::widget app :tree)))
                           (a-row (find da rows :key #'first))
                           (b-row (find db rows :key #'first)))
                      (check ":active filter keeps active/working/blocked/recent-alive shells and drops empty orphan parents"
                        (and (eq :active (mc:side2-tree-filter-mode app))
                             (string= "SHOW: Active" (ui-label-text (mc::widget app :tree-filter-btn)))
                             (equal (row-child-ids (cddr a-row)) '((:space 11)))
                             (equal (row-child-ids (cddr (first (cddr a-row)))) '((:tab 21)))
                             (equal (row-child-ids (cddr (first (cddr (first (cddr a-row)))))) '((:pane 103) (:pane 104)))
                             (equal (row-child-ids (cddr (first (cddr b-row)))) '((:tab 40))))))

                    ;; 6. Filter :stale-48h -> keeps ONLY 101 (96h), 102 (60h), 202 (60h) and their ancestors (zero orphans!)
                    (mc:cycle-side2-tree-filter-mode app)
                    (let* ((rows (ui-rows (mc::widget app :tree)))
                           (a-row (find da rows :key #'first))
                           (b-row (find db rows :key #'first)))
                      (check ":stale-48h filter keeps ONLY >=48h shells and ancestors with zero empty orphan parents"
                        (and (eq :stale-48h (mc:side2-tree-filter-mode app))
                             (string= "SHOW: Stale>48h" (ui-label-text (mc::widget app :tree-filter-btn)))
                             (equal (row-child-ids (cddr a-row)) '((:space 10)))
                             (equal (row-child-ids (cddr (first (cddr a-row)))) '((:tab 20)))
                             (equal (row-child-ids (cddr (first (cddr (first (cddr a-row)))))) '((:pane 101) (:pane 102)))
                             (equal (row-child-ids (cddr (first (cddr b-row)))) '((:tab 41))))))

                    ;; 7. Detached window (:space 11 = MixSpace, which has NO stale >=48h shells)
                    ;;    Verify sort & filter work on detached scoped-tree-rows AND show clean empty message!
                    (let* ((w-det (detach-side2-space (side2-find-space da 11)))
                           (a-det (native-window-app w-det)))
                      (unwind-protect
                           (progn
                             (pump 2)
                             (mc:set-side2-tree-sort-mode a-det :recent)
                             (let ((drows (ui-rows (mc::widget a-det :tree))))
                               (check "Detached scoped-tree-rows respects flat :recent sort mode"
                                 (and (every (lambda (r) (null (cddr r))) drows)
                                      (equal (row-child-ids drows) '((:pane 104) (:pane 103))))))
                             (mc:set-side2-tree-filter-mode a-det :stale-48h)
                             (let ((drows (ui-rows (mc::widget a-det :tree))))
                               (check "When nothing is stale >48h, :stale-48h shows clean inline empty message"
                                 (and (= 1 (length drows))
                                      (typep (first (first drows)) 'mc:side2-empty-filter-row)
                                      (string= "No stale threads (>48h)" (second (first drows)))))))
                        (when (native-window-live-p w-det)
                          (window-close-request w-det (session-engine *session*)))
                        (pump 2))))
               (when (native-window-live-p w)
                 (window-close-request w (session-engine *session*)))
               (pump 2))))
      (side2-disconnect ep-a)
      (side2-disconnect ep-b)
      (dismiss-notification :all))))

;;; ---------------------------------------------------------------------------
;;; 5. Safe Stale Thread Cleanup Modal, Exclusion, & Empty-Only Pruning
;;; ---------------------------------------------------------------------------

(defun cleanup-modal-and-pruning-tests ()
  (setf *fake-now-ms* 1800000000000)
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "clean-host" :transport tr))
         (t-2h  (- *fake-now-ms* (* 2 +hour-ms+)))
         (t-30h (- *fake-now-ms* (* 30 +hour-ms+)))
         (t-36h (- *fake-now-ms* (* 36 +hour-ms+)))
         (t-72h (- *fake-now-ms* (* 72 +hour-ms+)))
         ;; Live mutable workspace model backing our mock daemon responder!
         (ws-rev 1)
         (spaces-state
           (list (list 10 "KeepSpace"
                       (list (list 20 "MixedTab" (list 101 102))  ; 101=36h idle (del), 102=30h idle (EXCLUDED!)
                             (list 21 "EmptyTab" (list 103))))    ; 103=72h idle (del -> T21 pruned; S10 kept!)
                 (list 11 "PruneSpace"
                       (list (list 22 "GoneTab"  (list 104))))    ; 104=72h idle (del -> T22 pruned -> S11 pruned!)
                 (list 12 "ProtectedSpace"
                       (list (list 23 "LiveTab"  (list 105 106 107 108))))))
         ;; 105=working 72h, 106=blocked 72h, 107=done-unread 72h, 108=idle 2h (too fresh)
         (closed-sids nil)
         (updated-tabs nil)
         (closed-tabs nil)
         (deleted-spaces nil))
    (labels ((reply-ok (id &optional payload)
               (let ((msg (cl-side2:jhash "type" "response" "id" id "ok" :true)))
                 (when payload (setf (gethash "result" msg) payload))
                 (deliver tr msg)))
             (reply-err (id code message)
               (deliver tr (cl-side2:jhash "type" "response" "id" id "ok" :false
                                           "error" (cl-side2:jhash "code" code "message" message))))
             (remove-pane-from-model (tab-id new-nodes)
               (incf ws-rev)
               (dolist (sp spaces-state)
                 (dolist (tb (third sp))
                   (when (= (first tb) tab-id)
                     (let ((old-sids (third tb))
                           (kept nil))
                       (loop for node across new-nodes do
                         (let ((orig (cl-side2:jget node "origin")))
                           (when (and (integerp orig) (< -1 orig (length old-sids)))
                             (push (nth orig old-sids) kept))))
                       (setf (third tb) (nreverse kept)))))))
             (remove-tab-from-model (tab-id)
               (incf ws-rev)
               (dolist (sp spaces-state)
                 (setf (third sp) (remove tab-id (third sp) :key #'first))))
             (remove-space-from-model (sp-id)
               (incf ws-rev)
               (setf spaces-state (remove sp-id spaces-state :key #'first)))
             (drive-mock-daemon (&key fail-sid)
               (loop for step from 0 below 40
                     for msgs = (drain-sent tr)
                     while msgs
                     do (dolist (m msgs)
                          (let ((mtype (cl-side2:jget m "type"))
                                (mid (cl-side2:jget m "id")))
                            (cond
                              ((equal mtype "terminal.close")
                               (let ((sid (cl-side2:parse-u64-id (cl-side2:jget m "session_id"))))
                                 (if (eql sid fail-sid)
                                     (reply-err mid "busy" "stubborn process refused SIGHUP")
                                     (progn
                                       (push sid closed-sids)
                                       (reply-ok mid (cl-side2:jhash "session_id" (format nil "~D" sid)))))))
                              ((equal mtype "tab.update")
                               (let ((tid (cl-side2:parse-u64-id (cl-side2:jget m "tab_id")))
                                     (nodes (cl-side2:jget m "nodes")))
                                 (push tid updated-tabs)
                                 (remove-pane-from-model tid nodes)
                                 (reply-ok mid (cl-side2:jhash "tab_id" (format nil "~D" tid)))))
                              ((equal mtype "tab.close")
                               (let ((tid (cl-side2:parse-u64-id (cl-side2:jget m "tab_id"))))
                                 (push tid closed-tabs)
                                 (remove-tab-from-model tid)
                                 (reply-ok mid (cl-side2:jhash "tab_id" (format nil "~D" tid)))))
                              ((equal mtype "space.delete")
                               (let ((spid (cl-side2:parse-u64-id (cl-side2:jget m "space_id"))))
                                 (push spid deleted-spaces)
                                 (remove-space-from-model spid)
                                 (reply-ok mid (cl-side2:jhash "space_id" (format nil "~D" spid)))))
                              ((equal mtype "workspace.get")
                               (reply-ok mid (make-workspace-payload spaces-state ws-rev)))
                              (t
                               (reply-ok mid (cl-side2:jhash)))))))))
      (unwind-protect
           (progn
             (deliver tr
                      (make-welcome
                       "clean-host" 830
                       spaces-state
                       `((101 "claude" "idle"    "Stale 36h"  :last-activity-ms ,t-36h)
                         (102 "codex"  "idle"    "Keep 30h"   :last-activity-ms ,t-30h)
                         (103 "shell"  "unknown" ""           :last-activity-ms ,t-72h)
                         (104 "claude" "idle"    "Stale 72h"  :last-activity-ms ,t-72h)
                         (105 "codex"  "working" "Active 72h" :last-activity-ms ,t-72h)
                         (106 "claude" "blocked" "Asking 72h" :last-activity-ms ,t-72h)
                         (107 "claude" "idle"    "Unread 72h" :last-activity-ms ,t-72h :unread t)
                         (108 "claude" "idle"    "Fresh 2h"   :last-activity-ms ,t-2h))
                       ws-rev))
             (drain-sent tr)
             (let* ((d (endpoint-daemon ep))
                    (t101 (side2-find-terminal d 101))
                    (t102 (side2-find-terminal d 102))
                    (t103 (side2-find-terminal d 103))
                    (t104 (side2-find-terminal d 104))
                    (t105 (side2-find-terminal d 105))
                    (t106 (side2-find-terminal d 106))
                    (t107 (side2-find-terminal d 107))
                    (t108 (side2-find-terminal d 108)))
               ;; Mark t107 as confirmed :finished (done-unread)
               (setf (generix.side2::%terminal-turn t107) :finished)

               (let* ((w (invoke-command 'open-side2-mission-control nil))
                      (app (native-window-app w)))
                 (unwind-protect
                      (progn
                        (pump 2)
                        ;; Open via exported desktop command open-side2-cleanup
                        (invoke-command 'open-side2-cleanup app)
                        (let ((panel (mc::widget app :side2-cleanup-dialog))
                              (cancel-btn (mc::widget app :side2-cleanup-cancel))
                              (exec-btn (mc::widget app :side2-cleanup-execute))
                              (sum-lbl (mc::widget app :side2-cleanup-summary))
                              (list-w (mc::widget app :side2-cleanup-list))
                              (root (ui-app-root app)))
                          (check "open-side2-cleanup opens modal with default 24h threshold and CANCEL focused"
                            (and panel (ui-visible-p panel)
                                 (= 24 (mc::cleanup-dialog-threshold-hours panel))
                                 (not (mc::cleanup-dialog-include-active-p panel))
                                 (eq cancel-btn (ui-focused-node root))))

                          ;; Safety default: 101, 102, 103, 104 eligible; 105 (working), 106 (blocked), 107 (done-unread), 108 (2h) skipped!
                          (let ((cand-terms (mapcar #'mc:cleanup-candidate-terminal
                                                    (mc::cleanup-dialog-candidates panel))))
                            (check "Default 24h eligibility skips :working, :blocked, :done-unread, and <24h threads"
                              (and (= 4 (length cand-terms))
                                   (member t101 cand-terms)
                                   (member t102 cand-terms)
                                   (member t103 cand-terms)
                                   (member t104 cand-terms)
                                   (not (member t105 cand-terms))
                                   (not (member t106 cand-terms))
                                   (not (member t107 cand-terms))
                                   (not (member t108 cand-terms))
                                   (string= "Remove 4 old threads (0 excluded)" (ui-label-text sum-lbl))
                                   (string= "REMOVE 4 THREADS" (ui-label-text exec-btn)))))

                          ;; Opt-in toggle includes :working, :blocked, :done-unread
                          (mc:side2-cleanup-set-include-active app t)
                          (check "Opt-in '[x] Include active/unread' adds 105, 106, 107 to candidate list"
                            (and (= 7 (length (mc::cleanup-dialog-candidates panel)))
                                 (string= "[x] Include active/unread"
                                          (ui-label-text (mc::widget app :side2-cleanup-include-active)))))
                          (mc:side2-cleanup-set-include-active app nil)

                          ;; Custom threshold presets (48h -> only 103 & 104; 7d -> 0; back to 24h -> 4)
                          (mc:side2-cleanup-set-threshold-hours app 48)
                          (check "48h preset narrows candidates to >=48h threads only (103, 104)"
                            (= 2 (length (mc::cleanup-dialog-candidates panel))))
                          (mc:side2-cleanup-set-threshold-hours app 168)
                          (check "7d (168h) preset shows 0 candidates and disables execute button"
                            (and (zerop (length (mc::cleanup-dialog-candidates panel)))
                                 (not (ui-enabled-p exec-btn))))
                          (mc:side2-cleanup-set-threshold-hours app 24)

                          ;; Custom hours text input (:on-change callback with valid & invalid values)
                          (let ((inp (mc::widget app :side2-cleanup-hours-input)))
                            (setf (ui-value inp) "36")
                            (check "Custom hours text input '36' updates threshold and narrows candidates to >=36h (101, 103, 104)"
                              (and (= 36 (mc::cleanup-dialog-threshold-hours panel))
                                   (= 3 (length (mc::cleanup-dialog-candidates panel)))))
                            (setf (ui-value inp) "invalid")
                            (check "Invalid custom hours text disables execute cleanly with guidance message"
                              (and (mc::cleanup-dialog-invalid-hours-p panel)
                                   (not (ui-enabled-p exec-btn))
                                   (plusp (length (ui-label-text (mc::widget app :side2-cleanup-status))))))
                            (mc:side2-cleanup-set-threshold-hours app 24))

                          ;; Exclusion toggles: ALL / NONE, Space key on list widget, and programmatic toggle
                          (mc:side2-cleanup-select-none app)
                          (check "NONE excludes all candidates and disables REMOVE button"
                            (and (= 4 (mc:side2-cleanup-excluded-count app))
                                 (null (mc:side2-cleanup-included-candidates app))
                                 (not (ui-enabled-p exec-btn))
                                 (string= "Remove 0 old threads (4 excluded)" (ui-label-text sum-lbl))))
                          (mc:side2-cleanup-select-all app)
                          (check "ALL re-includes all 4 candidates"
                            (and (= 0 (mc:side2-cleanup-excluded-count app))
                                 (= 4 (length (mc:side2-cleanup-included-candidates app)))))
                          ;; Press Space on row 0, then toggle back; then exclude t102 specifically
                          (setf (mc::cleanup-list-cursor list-w) 0)
                          (ui-handle-key list-w 0 #x20 0 1)
                          (check "Pressing Space on cleanup candidate list toggles exclusion on cursor row"
                            (= 1 (mc:side2-cleanup-excluded-count app)))
                          (ui-handle-key list-w 0 #x20 0 1)
                          (mc:side2-cleanup-toggle-candidate app t102)
                          (check "Excluding t102 updates summary to 'Remove 3 old threads (1 excluded)'"
                            (and (= 1 (mc:side2-cleanup-excluded-count app))
                                 (= 3 (length (mc:side2-cleanup-included-candidates app)))
                                 (string= "Remove 3 old threads (1 excluded)" (ui-label-text sum-lbl))
                                 (string= "REMOVE 3 THREADS" (ui-label-text exec-btn))))

                          ;; Detached scope check: opening cleanup on detached Space 11 lists ONLY t104!
                          (let* ((w-sp (detach-side2-space (side2-find-space d 11)))
                                 (a-sp (native-window-app w-sp)))
                            (unwind-protect
                                 (progn
                                   (pump 2)
                                   (mc:side2-open-cleanup-dialog a-sp)
                                   (let ((sp-cands (mc::cleanup-dialog-candidates
                                                    (mc::widget a-sp :side2-cleanup-dialog))))
                                     (check "Cleanup modal opened from detached Space scopes candidates strictly to that Space"
                                       (and (= 1 (length sp-cands))
                                            (eq t104 (mc:cleanup-candidate-terminal (first sp-cands)))))))
                              (when (native-window-live-p w-sp)
                                (window-close-request w-sp (session-engine *session*)))
                              (pump 2)))

                          ;; Execute cleanup (removing t101, t103, t104 while keeping excluded t102)!
                          (let ((report nil))
                            (mc:side2-cleanup-execute app :on-complete (lambda (r) (setf report r)))
                            (drive-mock-daemon)
                            (check "Execution closes ONLY non-excluded shells (101, 103, 104), never excluded 102"
                              (and report
                                   (= 3 (getf report :removed-shells))
                                   (= 0 (getf report :failed))
                                   (member 101 closed-sids)
                                   (member 103 closed-sids)
                                   (member 104 closed-sids)
                                   (not (member 102 closed-sids))))
                            (check "Execution prunes ONLY newly-emptied tabs (21, 22) and spaces (11), preserving partially-excluded Tab 20 & Space 10"
                              (and (= 2 (getf report :pruned-tabs))
                                   (= 1 (getf report :pruned-spaces))
                                   (member 20 updated-tabs)
                                   (not (member 20 closed-tabs))
                                   (member 21 closed-tabs)
                                   (member 22 closed-tabs)
                                   (not (member 10 deleted-spaces))
                                   (member 11 deleted-spaces)
                                   (side2-find-tab d 20)
                                   (side2-find-space d 10)
                                   (null (side2-find-tab d 21))
                                   (null (side2-find-tab d 22))
                                   (null (side2-find-space d 11))
                                   (search "Removed 3 shells" (getf report :summary)))))

                          ;; Scenario B: Stubborn process failure on remaining t102 -> no crash, Tab 20 & Space 10 NOT pruned!
                          (mc:side2-cleanup-select-all app)
                          (let ((fail-report nil))
                            (mc:side2-cleanup-execute app :on-complete (lambda (r) (setf fail-report r)))
                            (drive-mock-daemon :fail-sid 102)
                            (check "Stubborn process error reports cleanly without crashing or pruning tainted tab/space"
                              (and fail-report
                                   (= 0 (getf fail-report :removed-shells))
                                   (= 1 (getf fail-report :failed))
                                   (= 0 (getf fail-report :pruned-tabs))
                                   (= 0 (getf fail-report :pruned-spaces))
                                   (side2-find-tab d 20)
                                   (side2-find-space d 10)
                                   (not (mc::cleanup-dialog-busy-p panel))
                                   (search "1 failed" (getf fail-report :summary)))))))
                   (when (native-window-live-p w)
                     (window-close-request w (session-engine *session*)))
                   (pump 2)))))
        (side2-disconnect ep)
        (dismiss-notification :all)))))

;;; ---------------------------------------------------------------------------
;;; 6. Strict 0 B Steady-State Idle Allocation (session-step & ui-render across themes)
;;; ---------------------------------------------------------------------------

(defun idle-zero-alloc-tests ()
  (setf *fake-now-ms* 1800000000000)
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "zero-alloc-host" :transport tr)))
    (unwind-protect
         (progn
           (deliver tr
                    (make-welcome
                     "zero-alloc-host" 840
                     '((10 "SpaceA" ((20 "TabA" (30 31)))))
                     `((30 "claude" "idle" "Recent" :last-activity-ms ,(- *fake-now-ms* (* 4 +min-ms+)))
                       (31 "codex"  "idle" "Stale"  :last-activity-ms ,(- *fake-now-ms* (* 72 +hour-ms+))))))
           (let* ((w (invoke-command 'open-side2-mission-control nil))
                  (app (native-window-app w))
                  (next (generix.session::next-widget-poll *session*)))
             (unwind-protect
                  (progn
                    (setf (generix.session::next-widget-poll *session*) most-positive-fixnum)
                    (dismiss-notification :all)
                    (mc:side2-open-cleanup-dialog app)
                    (pump 16)

                    ;; 1. 4,096 idle session-steps with sidebar age badges + open Cleanup modal -> 0 B
                    (let ((b0 (settled-heap-bytes)))
                      (dotimes (i 4096)
                        (session-step *session* :timeout-ms 0))
                      (let ((delta (- (settled-heap-bytes) b0)))
                        (check (format nil "4,096 idle session-steps with age badges + open Cleanup modal allocate 0 B (got ~D B)" delta)
                          (zerop delta))))

                    ;; 2. 64 steady-state ui-renders of sidebar tree (with age badges), controls bar,
                    ;;    and open Cleanup modal across bundled themes (Motif, BeOS, Litho dark, Litho light) -> 0 B!
                    (let ((canvas (make-rgba-canvas 960 640))
                          (root (ui-app-root app))
                          (tree (mc::widget app :tree))
                          (cbar (mc::widget app :tree-controls-bar))
                          (modal (mc::widget app :side2-cleanup-dialog))
                          (themes (remove nil (list (th:find-theme :motif-crimson)
                                                    (th:find-theme :genera-beos)
                                                    (th:find-theme :amiga-wb3)
                                                    (th:find-theme :litho-charcoal)
                                                    (th:find-theme :litho-stone)))))
                      (unwind-protect
                           (dolist (theme themes)
                             (ui-layout root 0 0 960 640)
                             (dotimes (i 4)
                               (ui-render cbar canvas theme root)
                               (ui-render tree canvas theme root)
                               (ui-render modal canvas theme root))
                             (let ((b0 (settled-heap-bytes)))
                               (dotimes (i 64)
                                 (ui-render cbar canvas theme root)
                                 (ui-render tree canvas theme root)
                                 (ui-render modal canvas theme root))
                               (let ((delta (- (settled-heap-bytes) b0)))
                                 (check (format nil "64 steady-state renders of tree+badges, controls bar, and Cleanup modal under ~A allocate 0 B (got ~D B)"
                                                (th:theme-name theme) delta)
                                   (zerop delta)))))
                        (destroy-rgba-canvas canvas))))
               (setf (generix.session::next-widget-poll *session*) next)
               (when (native-window-live-p w)
                 (window-close-request w (session-engine *session*)))
               (pump 2))))
      (side2-disconnect ep)
      (dismiss-notification :all))))

(with-checks ("Side2 Activity Timestamps, Sort/Filter, Age Badges & Stale Cleanup")
  (unwind-protect
       (progn
         (doc-and-command-tests)
         (timestamp-sync-and-persistence-tests)
         (age-badge-and-cache-tests)
         (let ((*session* (make-workspace-session
                           :library "build/libhal_mock.so"
                           :headless-p t :nested-p nil
                           :width 1280 :height 800
                           :launch-listener-p nil :launch-inspector-p nil)))
           (unwind-protect
                (progn
                  (sort-and-filter-tests)
                  (cleanup-modal-and-pruning-tests)
                  (idle-zero-alloc-tests))
             (destroy-desktop-session *session*))))
    (side2-disconnect-all)
    (ignore-errors (uiop:delete-directory-tree (uiop:ensure-directory-pathname *test-dir*)
                                               :validate t :if-does-not-exist :ignore))))
