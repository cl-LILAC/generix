;;;; Conductor C6 resident rules tests: SHA-256 ledger, eligibility, window-close
;;;; survival, closed-window toast log click-through, single-owner live attach,
;;;; Lock pause/clear -> Unlock auto-resume, tamper rejection on login bootstrap,
;;;; Front Panel badge, stop-all command, and 0 B steady-state allocation gates.
(in-package #:generix.conductor)

(defun test-resident-ledger ()
  (check "Pure-Lisp SHA-256 matches FIPS 180-4 test vectors"
    (and (string= "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
                  (sha256-hex (sb-ext:string-to-octets "" :external-format :utf-8)))
         (string= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                  (sha256-hex (sb-ext:string-to-octets "abc" :external-format :utf-8)))))
  (let* ((a (list (part 1 :build 0 0) (part 2 :offer-log 180 0 1)))
         (b (list (part 1 :build 0 0) (part 2 :announce 180 0 1)))
         (da (patch-digest a)) (db (patch-digest b)))
    (check "Board digest changes when wiring or actions change"
      (and (valid-sha256-p da) (valid-sha256-p db) (not (string= da db))))
    (check "External Afterimage live bindings cannot run resident"
      (and (rejects (eligible-resident-p (play-a-color)))
           (eligible-resident-p a)
           (eligible-resident-p (color-duet))
           (eligible-resident-p (build-bell))))
    (let* ((entry (make-ledger-entry :name "Bell Rule" :sha256 da :folder nil
                                     :auto-start t :approved-at 12345))
           (parsed (parse-resident-ledger (ledger-text (list entry)))))
      (check "Resident ledger round-trips strictly and rejects tampered or malformed entries"
        (and (= 1 (length parsed))
             (string= "Bell Rule" (ledger-entry-name (first parsed)))
             (string= da (ledger-entry-sha256 (first parsed)))
             (ledger-entry-auto-start (first parsed))
             (rejects (parse-resident-ledger "{\"version\":2,\"rules\":[]}"))
             (rejects (parse-resident-ledger "{\"version\":1,\"rules\":[{\"name\":\"../bad\",\"sha256\":\"0000000000000000000000000000000000000000000000000000000000000000\",\"folder\":null,\"auto_start\":true,\"approved_at\":1}]}"))
             (rejects (parse-resident-ledger "{\"version\":1,\"rules\":[{\"name\":\"Ok\",\"sha256\":\"short\",\"folder\":null,\"auto_start\":true,\"approved_at\":1}]}"))
             (rejects (parse-resident-ledger "{\"version\":1,\"rules\":[{\"name\":\"Ok\",\"sha256\":\"0000000000000000000000000000000000000000000000000000000000000000\",\"folder\":\"relative/dir\",\"auto_start\":true,\"approved_at\":1}]}"))
             (rejects (parse-resident-ledger "{\"version\":1,\"rules\":[{\"name\":\"Ok\",\"sha256\":\"0000000000000000000000000000000000000000000000000000000000000000\",\"folder\":null,\"auto_start\":true,\"approved_at\":1,\"extra\":1}]}")))))
    (write-patch "Portable Only" a)
    (read-patch "Portable Only")
    (check "Saving and reading a portable board file never creates a resident authorization"
      (null (probe-file (resident-ledger-path))))
    (delete-file (document-path "Portable Only"))))

(defun resident-badge-enabled-p ()
  (let ((item (find :conductor-rules (fp:list-bar-items) :key #'fp:instrument-name)))
    (and item (fp:bar-item-enabled-p item))))

(defun test-resident-lifecycle (s)
  (generix.test-helpers:with-temp-dir (watch-dir "res-watch-" :in "build/")
    (let ((dir-str (namestring watch-dir)))
      (generix.notifications:dismiss-notification :all)
      (stop-all-resident-rules s)
      (check "Front Panel badge stays hidden when zero resident rules are active"
        (and (not (resident-badge-enabled-p)) (null *resident-top-text*)))
      ;; 1. Start Build Bell (with embedded Beacon!) via Arm -> Keep running
      (let* ((win (new-window)) (app (win:native-window-app win)))
        (pump s)
        (open-document app "Resident Bell" (build-bell))
        (click s win :arm)
        (let ((pre-beacon (first (editors app))))
          (check "Keep running appears when armed on an eligible board"
            (and (ui-visible-p (widget app :keep-running)) (ui-enabled-p (widget app :keep-running))))
          (click s win :keep-running)
          (let* ((bell (find-resident-rule s "Resident Bell"))
                 (beacon-link (and bell (first (editors bell))))
                 (beacon-win (and beacon-link (editor-window beacon-link)))
                 (beacon-synth (and beacon-link (editor-app beacon-link)))
                 (beacon-view (and beacon-synth (generix.afterimage::preview beacon-synth))))
            (when beacon-synth (generix.afterimage::toggle-pause beacon-synth))
            (check "Keep running promotes Build Bell to resident, reuses Beacon without duplicating it, and lights Front Panel badge"
              (and bell (eq :running (rule-status bell)) (eq bell (attached-rule app))
                   (eq pre-beacon beacon-link)
                   (not (armed app)) (live-armed app)
                   (string= "RESIDENT" (ui-label-text (widget app :mode)))
                   (resident-badge-enabled-p) (string= "RULES 1" *resident-badge-text*)
                   beacon-link (= 1 (length (editors bell)))))
          (check "Editing a board while attached to a running resident rule is blocked"
            (and (null (remove-selected app)) (= 8 (length (parts app)))
                 (search "Stop" (ui-label-text (widget app :message)))))
          ;; Close the Conductor window: resident rule MUST keep running!
          (close-test-window s win)
          (check "Closing Conductor leaves the resident rule, Beacon, and Front Panel badge running"
            (and (closed-p app) (eq :running (rule-status bell))
                 (current-studio-p beacon-link) (resident-badge-enabled-p)
                 (null (find-if (lambda (w) (typep (win:native-window-app w) 'conductor-app))
                                (session:session-native-windows s)))))
          ;; Fire a failed build then a success while ZERO Conductor windows exist!
          (generix.notifications:dismiss-notification :all)
          (build-finished s :microbench :failed :project "/private/ResApp/" :exit-code 2
                          :elapsed-ms 155 :output-lines '("Resident fail line 7"))
          (let* ((fail-note (first (generix.notifications:list-notifications)))
                 (fail-action (and fail-note (generix.notifications::notification-action-fn fail-note))))
            (check "Resident Build Bell drives Beacon and posts an actionable log toast with Conductor closed"
              (and (= 1 (length (recent-runs bell))) (functionp fail-action)
                   (= 1 (length (generix.afterimage::live-drivers beacon-view)))
                   (string= "Build failed / ResApp" (generix.notifications:notification-summary fail-note))))
            (build-finished s :microbench :success :project "/private/ResApp/" :exit-code 0
                            :elapsed-ms 90 :output-lines '("All green"))
            (check "A newer build updates Beacon while the earlier failure toast stays valid"
              (= 2 (length (recent-runs bell))))
            ;; Click the earlier failed toast while NO Conductor window is open!
            (funcall fail-action)
            (pump s)
            (let* ((reopened (find-if (lambda (w) (typep (win:native-window-app w) 'conductor-app))
                                      (session:session-native-windows s)))
                   (rapp (and reopened (win:native-window-app reopened))))
              (check "Clicking a resident toast opens Conductor attached live to that exact failed build log"
                (and reopened (eq bell (attached-rule rapp)) (showing-runs-p rapp)
                     (reviewing rapp)
                     (equalp #("Resident fail line 7") (output-lines (widget rapp :output)))
                     (search "Exit 2" (ui-label-text (widget rapp :run-title)))))
              ;; Duplicate launch attaches/reveals the same window instead of starting a second copy
              (let ((same (open-resident-rule-window s bell)))
                (check "Reopening a running resident rule reuses the single attached window"
                  (and (eq same reopened)
                       (= 1 (count-if (lambda (w) (typep (win:native-window-app w) 'conductor-app))
                                      (session:session-native-windows s))))))
              ;; Also start Photo Finish (folder watch + Iris) as a second resident rule!
              (let* ((w2 (new-window)) (app2 (win:native-window-app w2)))
                (pump s)
                (open-document app2 "Resident Photo" (photo-finish))
                (setf (ui-value (widget app2 :folder-path)) dir-str)
                (start-resident-from-app app2)
                (let* ((photo (find-resident-rule s "Resident Photo"))
                       (iris-link (and photo (first (editors photo))))
                       (iris-win (and iris-link (editor-window iris-link)))
                       (iris-synth (and iris-link (editor-app iris-link))))
                  (when iris-synth (generix.afterimage::toggle-pause iris-synth))
                  (check "Two resident rules run concurrently and update the Front Panel badge to RULES 2"
                    (and photo (eq :running (rule-status photo))
                         (string= "RULES 2" *resident-badge-text*)))
                  (close-test-window s w2)
                  ;; Open Resident manager and check 0 B paint + idle budget with 2 active rules + badge!
                  (invoke-command 'open-conductor-resident nil)
                  (pump s)
                  (generix.test-helpers:capture-session-png s "build/conductor-c6-resident.png")
                  ;; Keep Build Bell's active pulse pending throughout the allocation gate.
                  (when (pulses bell) (setf (caar (pulses bell)) most-positive-fixnum))
                  (budget s reopened :all-themes t)
                  ;; Lock -> Pause & clear logs/watches/drives -> Unlock -> Auto-resume!
                  (invoke-command 'session:lock-session nil)
                  (check "Lock pauses all resident rules, closes watches, releases drives, and clears logs"
                    (and (eq :paused (rule-status bell)) (eq :paused (rule-status photo))
                         (null (event-listener photo)) (null (recent-runs bell))
                         (null (generix.afterimage::live-drivers beacon-view))
                         (null (generix.notifications:list-notifications))
                         (string= "PAUSED" *resident-badge-text*)))
                  ;; Events while locked must NOT fire or queue!
                  (build-finished s :microbench :success :project "LockedBuild" :exit-code 0)
                  (with-open-file (out (merge-pathnames "locked.png" watch-dir)
                                       :direction :output :if-exists :supersede)
                    (write-string "x" out))
                  (pump s)
                  (check "Builds and folder writes while locked are ignored"
                    (and (null (recent-runs bell)) (null (recent-runs photo))))
                  ;; Unlock auto-resumes both healthy rules!
                  (invoke-command 'session:unlock-session nil)
                  (pump s)
                  (check "Unlock automatically resumes healthy paused resident rules"
                    (and (eq :running (rule-status bell)) (eq :running (rule-status photo))
                         (event-listener photo) (string= "RULES 2" *resident-badge-text*)))
                  (with-open-file (out (merge-pathnames "after-unlock.png" watch-dir)
                                       :direction :output :if-exists :supersede)
                    (write-string "y" out))
                  (pump s)
                  (check "Resumed folder watch fires on new PNG after unlock (never replaying locked.png)"
                    (and (= 1 (length (recent-runs photo)))
                         (string= "after-unlock.png" (observation-name (run-sample (first (recent-runs photo)))))))
                  ;; Delete watched directory while locked -> Unlock isolates error to Photo Finish!
                  (invoke-command 'session:lock-session nil)
                  (uiop:delete-directory-tree watch-dir :validate t)
                  (invoke-command 'session:unlock-session nil)
                  (pump s)
                  (check "A vanished folder fails only that rule on unlock while Build Bell resumes cleanly"
                    (and (eq :running (rule-status bell))
                         (eq :error (rule-status photo))
                         (plusp (length (rule-status-reason photo)))))
                  ;; Closing Beacon stops Build Bell cleanly with error status
                  (close-test-window s beacon-win)
                  (check "Closing an embedded instrument window stops its resident rule cleanly"
                    (and (eq :error (rule-status bell))
                         (search "Instrument" (rule-status-reason bell))))
                  (when (and iris-win (win:native-window-live-p iris-win))
                    (close-test-window s iris-win))
                  ;; Clean up both rules
                  (revoke-resident-rule s bell)
                  (revoke-resident-rule s photo)
                  (close-test-window s reopened))))))))
      ;; 2. Login bootstrap & SHA-256 tamper protection (simulated fresh session)
      (let* ((auto-parts (list (part 1 :build 0 0) (part 2 :announce 180 0 1)))
             (tamper-parts (list (part 1 :build 0 0) (part 2 :offer-log 180 0 1)))
             (manual-parts (list (part 1 :pin 0 0) (part 2 :swatch 180 0 1) (part 3 :notify 360 0 2)))
             (win (new-window)) (app (win:native-window-app win)))
        (pump s)
        (open-document app "Auto Rule" auto-parts)
        (start-resident-from-app app)
        (toggle-resident-auto-start s (find-resident-rule s "Auto Rule"))
        (stop-patch app)
        (open-document app "Tampered Rule" tamper-parts)
        (start-resident-from-app app)
        (toggle-resident-auto-start s (find-resident-rule s "Tampered Rule"))
        (stop-patch app)
        (open-document app "Manual Rule" manual-parts)
        (start-resident-from-app app)
        (stop-patch app)
        (close-test-window s win)
        ;; Tamper with Tampered Rule on disk without re-approving!
        (write-patch "Tampered Rule" (list (part 1 :build 0 0) (part 2 :announce 180 0 1)))
        ;; Simulate logout + fresh session login bootstrap
        (teardown-resident-session s)
        (bootstrap-resident-rules s)
        (let ((r-auto (find-resident-rule s "Auto Rule"))
              (r-tamp (find-resident-rule s "Tampered Rule"))
              (r-man  (find-resident-rule s "Manual Rule")))
          (check "Fresh login auto-starts approved unchanged rule, blocks tampered board, leaves opt-out stopped"
            (and r-auto (eq :running (rule-status r-auto))
                 r-tamp (eq :error (rule-status r-tamp))
                 (search "Board changed" (rule-status-reason r-tamp))
                 r-man (eq :stopped (rule-status r-man))))
          (generix.notifications:dismiss-notification :all)
          (build-finished s :microbench :success :project "BootCheck" :exit-code 0)
          (check "Only the approved auto-started rule fires after fresh login"
            (and (= 1 (length (recent-runs r-auto))) (null (recent-runs r-tamp))))
          ;; Emergency Meta-Run stop-all command!
          (let ((stopped (invoke-command 'stop-all-conductor-rules nil)))
            (check "stop-all-conductor-rules stops every rule and hides the Front Panel badge"
              (and (>= stopped 1)
                   (eq :stopped (rule-status r-auto))
                   (not (resident-badge-enabled-p))
                   (null *resident-top-text*))))
          (dolist (r (list r-auto r-tamp r-man)) (revoke-resident-rule s r))
          (check "Revoking all resident rules cleans up resident.json completely"
            (and (null (resident-rules-for-session s))
                 (null (probe-file (resident-ledger-path))))))))))
