;;;; Native Common Lisp Read-Only Passwords App (generix/passwords) test suite.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-passwords.lisp
;;;;   GENERIX_PASSWORDS_CAPTURE=1 sbcl --noinform --non-interactive --load tests/test-passwords.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.passwords-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:pw #:generix.passwords)
                    (#:ag #:generix.agentic)
                    (#:async #:generix.async)
                    (#:pal #:generix.palette)
                    (#:icons #:generix.icons)
                    (#:dm #:generix.desktop-menu)))
(in-package #:generix.passwords-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun pump (s n)
  "Advance desktop session S by N zero-timeout frames."
  (loop repeat n do (session-step s :timeout-ms 0)))

;;; ---------------------------------------------------------------------------
;;; 1. Unit, Validation, Subprocess-Env & Hermetic Bitwarden CLI Wrapper Tests
;;; ---------------------------------------------------------------------------

(defun %fake-bw-items-json ()
  "[{\"id\":\"item-1\",\"name\":\"GitHub\",\"type\":1,\"folderId\":\"fld-1\",\"favorite\":true,\"revisionDate\":\"2026-12-18T10:00:00Z\",\"notes\":\"SUPER-SECRET-NOTE-999\",\"login\":{\"username\":\"swatson\",\"password\":\"SUPER-SECRET-PASS-999\",\"totp\":\"JBSWY3DPEHPK3PXP\",\"uris\":[{\"uri\":\"https://github.com/login\"}]}},{\"id\":\"item-2\",\"name\":\"Corp Card\",\"type\":3,\"folderId\":\"fld-2\",\"favorite\":false,\"notes\":\"\",\"card\":{\"brand\":\"Visa\",\"number\":\"4111111111114242\",\"code\":\"987\"}}]")

(defun passwords-unit-tests ()
  ;; 1. Child-only EXTRA-ENV in run-bounded-command
  (let ((before (sb-ext:posix-getenv "GENERIX_TEST_CHILD_SECRET")))
    (multiple-value-bind (out err code)
        (async:run-bounded-command
         '("/bin/sh" "-c" "printf '%s' \"$GENERIX_TEST_CHILD_SECRET\"")
         :extra-env '(("GENERIX_TEST_CHILD_SECRET" . "ephemeral-child-only-val")))
      (declare (ignore err))
      (check "run-bounded-command passes :extra-env strictly to child without mutating parent env"
        (and (zerop code)
             (string= "ephemeral-child-only-val" out)
             (null before)
             (null (sb-ext:posix-getenv "GENERIX_TEST_CHILD_SECRET"))))))

  ;; 2. Strict vault ID & field allowlist validation
  (check "safe-vault-id-p accepts UUIDs/slugs and rejects option injection & whitespace"
    (and (pw:safe-vault-id-p "a1b2c3d4-e5f6-4789-abcd-ef0123456789")
         (pw:safe-vault-id-p "item-github")
         (not (pw:safe-vault-id-p ""))
         (not (pw:safe-vault-id-p "--session"))
         (not (pw:safe-vault-id-p "-x"))
         (not (pw:safe-vault-id-p "id with spaces"))
         (not (pw:safe-vault-id-p "id;rm -rf /"))))

  (check "validate-secret-field accepts only read-only fields and rejects mutations"
    (and (eq :password (pw:validate-secret-field :password))
         (eq :totp (pw:validate-secret-field :totp))
         (eq :notes (pw:validate-secret-field :notes))
         (eq :username (pw:validate-secret-field :username))
         (eq :uri (pw:validate-secret-field :uri))
         (handler-case (progn (pw:validate-secret-field :delete) nil) (error () t))
         (handler-case (progn (pw:validate-secret-field :export) nil) (error () t))))

  ;; 3. Scrubbing, FNV-1a fingerprint, URI host extraction, TOTP window
  (let ((buf (copy-seq "top-secret-buffer")))
    (pw:scrub-string buf)
    (check "scrub-string overwrites every character with NUL"
      (every (lambda (ch) (char= ch #\Nul)) buf)))

  (check "fnv1a-64-string distinguishes distinct strings deterministically"
    (and (= (pw:fnv1a-64-string "abc123") (pw:fnv1a-64-string "abc123"))
         (/= (pw:fnv1a-64-string "abc123") (pw:fnv1a-64-string "abc124"))))

  (check "extract-uri-host extracts concise display host and TOTP window is in 1..30"
    (and (string= "github.com" (pw:extract-uri-host "https://github.com/login?next=/"))
         (string= "switchyard.watson.lan:8712" (pw:extract-uri-host "https://switchyard.watson.lan:8712/"))
         (<= 1 (pw:totp-seconds-remaining) 30)))

  ;; 4. JSON metadata-only projection & zero secret leakage into presentations/agent packets
  (let* ((st-unauth (pw:parse-bw-status-json "{\"serverUrl\":null,\"status\":\"unauthenticated\"}"))
         (st-locked (pw:parse-bw-status-json "{\"serverUrl\":\"https://vault.example.com\",\"userEmail\":\"simon@example.com\",\"status\":\"locked\"}"))
         (folders (pw:parse-bw-folders-json "[{\"id\":\"fld-2\",\"name\":\"Finance\"},{\"id\":\"fld-1\",\"name\":\"Work\"}]"))
         (fmap (let ((h (make-hash-table :test #'equal)))
                 (dolist (f folders h) (setf (gethash (pw:vault-folder-id f) h) (pw:vault-folder-name f)))))
         (entries (pw:parse-bw-items-metadata-json (%fake-bw-items-json) :folder-map fmap))
         (gh (find "item-1" entries :key #'pw:vault-entry-id :test #'string=))
         (card (find "item-2" entries :key #'pw:vault-entry-id :test #'string=))
         (pkt (ag:serialize-for-agent gh))
         (printed (format nil "~S ~A ~S" gh (nth-value 1 (present-object gh)) pkt)))
    (check "parse-bw-status-json and parse-bw-folders-json normalize status and sort folders"
      (and (eq :unauthenticated (pw:vault-status-state st-unauth))
           (eq :locked (pw:vault-status-state st-locked))
           (string= "simon@example.com" (pw:vault-status-user-email st-locked))
           (= 2 (length folders))
           (string= "Finance" (pw:vault-folder-name (first folders)))))

    (check "parse-bw-items-metadata-json keeps ONLY metadata (card last4 only) and leaks zero secrets"
      (and gh card
           (eq :login (pw:vault-entry-kind gh))
           (string= "Work" (pw:vault-entry-folder-name gh))
           (string= "github.com" (pw:vault-entry-primary-host gh))
           (pw:vault-entry-has-password-p gh)
           (pw:vault-entry-has-totp-p gh)
           (pw:vault-entry-has-notes-p gh)
           (string= "Visa" (pw:vault-entry-card-brand card))
           (string= "4242" (pw:vault-entry-card-last4 card))
           ;; Zero secret strings in printed presentation or agent context packet!
           (not (search "SUPER-SECRET-PASS-999" printed))
           (not (search "SUPER-SECRET-NOTE-999" printed))
           (not (search "JBSWY3DPEHPK3PXP" printed))
           (not (search "411111111111" (format nil "~S" (ag:serialize-for-agent card)))))))

  ;; 5. Hermetic Bitwarden CLI wrapper protocol verification (no secrets in argv!)
  (let* ((calls '())
         (session-token "BW-SESSION-SECRET-XYZ-777")
         (master-pass "MyMasterPassphrase!2026")
         (fake-runner
           (lambda (argv &key extra-env &allow-other-keys)
             (push (list :argv (copy-list argv)
                         :extra-env (mapcar (lambda (p) (cons (car p) (and (cdr p) (copy-seq (cdr p)))))
                                            extra-env))
                   calls)
             (let ((sub (second argv))
                   (arg2 (third argv))
                   (env-session (cdr (assoc "BW_SESSION" extra-env :test #'string=)))
                   (env-master (cdr (assoc "GENERIX_BW_MASTER" extra-env :test #'string=))))
               (cond
                 ((string= sub "status")
                  (values (if (equal env-session session-token)
                              "{\"status\":\"unlocked\",\"userEmail\":\"simon@watson.lan\"}"
                              "{\"status\":\"locked\",\"userEmail\":\"simon@watson.lan\"}")
                          "" 0))
                 ((string= sub "unlock")
                  (if (equal env-master master-pass)
                      (values (concatenate 'string session-token (string #\Newline)) "" 0)
                      (values "" "Invalid master password." 1)))
                 ((string= sub "lock")
                  (values "Your vault is locked." "" 0))
                 ((string= sub "sync")
                  (if (equal env-session session-token)
                      (values "Syncing complete." "" 0)
                      (values "" "Vault is locked." 1)))
                 ((and (string= sub "list") (string= arg2 "folders"))
                  (values (copy-seq "[{\"id\":\"fld-1\",\"name\":\"Work\"}]") "" 0))
                 ((and (string= sub "list") (string= arg2 "items"))
                  (values (copy-seq (%fake-bw-items-json)) "" 0))
                 ((and (string= sub "get") (string= arg2 "password"))
                  (if (equal env-session session-token)
                      (values (format nil "SUPER-SECRET-PASS-999~%") "" 0)
                      (values "" "Locked" 1)))
                 ((and (string= sub "get") (string= arg2 "totp"))
                  (if (equal env-session session-token)
                      (values (format nil "654321~%") "" 0)
                      (values "" "Locked" 1)))
                 (t (values "" "Unexpected subcommand" 1))))))
         (bw (make-instance 'pw:bitwarden-cli-backend :cli-path "bw" :runner fake-runner)))
    (check "Bitwarden backend starts locked and reports status cleanly"
      (and (not (pw:vault-backend-unlocked-p bw))
           (eq :locked (pw:vault-status-state (pw:vault-status bw)))))

    (multiple-value-bind (ok-bad msg-bad) (pw:vault-unlock bw "wrong-pass")
      (declare (ignore msg-bad))
      (check "Bitwarden backend rejects wrong master passphrase"
        (and (not ok-bad) (not (pw:vault-backend-unlocked-p bw)))))

    (multiple-value-bind (ok-good msg-good) (pw:vault-unlock bw master-pass)
      (declare (ignore msg-good))
      (let* ((folders (pw:vault-list-folders bw))
             (entries (pw:vault-list-entries bw))
             (pw-val (pw:vault-get-secret bw "item-1" :password))
             (totp-val (pw:vault-get-secret bw "item-1" :totp))
             (backend-str (format nil "~S ~S" bw (ag:serialize-for-agent bw))))
        (check "Bitwarden backend unlocks, lists metadata, fetches password/TOTP, and hides BW_SESSION"
          (and ok-good
               (pw:vault-backend-unlocked-p bw)
               (= 1 (length folders))
               (= 2 (length entries))
               (string= "SUPER-SECRET-PASS-999" pw-val)
               (string= "654321" totp-val)
               (not (search session-token backend-str))))
        (pw:scrub-string pw-val)
        (pw:scrub-string totp-val)))

    (pw:vault-lock bw)
    (check "Bitwarden backend locks cleanly, wipes session, and never puts secrets or --session in argv"
      (and (not (pw:vault-backend-unlocked-p bw))
           (every (lambda (call)
                    (let ((argv (getf call :argv)))
                      (and (not (member "--session" argv :test #'string=))
                           (not (member session-token argv :test #'string=))
                           (not (member master-pass argv :test #'string=))
                           (not (member "serve" argv :test #'string=))
                           (not (member "create" argv :test #'string=))
                           (not (member "edit" argv :test #'string=))
                           (not (member "delete" argv :test #'string=)))))
                  calls))))

  ;; 6. Protocol registration, desktop menu, icon & exported docstrings
  (check "vault-protocol, passwords application, icon, and desktop menu entry are registered"
    (and (find-protocol 'pw:vault-protocol)
         (find-application 'pw:passwords)
         (find-command 'generix.front-panel::open-passwords)
         (find-command 'generix.front-panel::lock-passwords)
         (dm::jewel-icon-known-p :passwords)
         (let ((ic (icons:find-icon :passwords)))
           (and ic (= 32 (icons:icon-width ic) (icons:icon-height ic))))))

  ;; Real installed official `bw` smoke probe (read-only `bw status --nointeraction`)
  (let ((bw-exe (pw:resolve-bw-executable)))
    (when bw-exe
      (let* ((live (make-instance 'pw:bitwarden-cli-backend :cli-path bw-exe))
             (st (pw:vault-status live)))
        (format t "~&Live official `bw` probe (~A): state=~S~%" bw-exe (pw:vault-status-state st))
        (check "Live official Bitwarden CLI binary responds to read-only `bw status`"
          (member (pw:vault-status-state st) '(:unauthenticated :locked :unlocked))))))

  (let ((missing (generix.workbench:audit-exported-docstrings '(:generix.passwords))))
    (when missing
      (format t "~&Missing docstrings in :generix.passwords: ~S~%" missing))
    (check "Every exported symbol in :generix.passwords carries a docstring"
      (null missing))))

;;; ---------------------------------------------------------------------------
;;; 2. Headless Compositor, UI, Clipboard Auto-Clear, Palette & 0 B Idle Gate
;;; ---------------------------------------------------------------------------

(defun %maybe-capture (session path)
  (when (equal (sb-ext:posix-getenv "GENERIX_PASSWORDS_CAPTURE") "1")
    (ensure-directories-exist path)
    (capture-session-png session path)
    (format t "~&Captured ~A~%" path)))

(defun compositor-tests (s)
  (let* ((eng (session-engine s))
         (hal (engine-backend eng))
         (mock (make-instance 'pw:mock-vault-backend :passphrase "demo"))
         (win (pw:open-passwords :backend mock :sync-p t :width 1020 :height 660))
         (app (native-window-app win)))
    (pump s 4)
    (check "Passwords window opens cleanly on the Locked gate with mock backend"
      (and (native-window-live-p win)
           (typep app 'pw:passwords-app)
           (eq :locked (pw:pwd-app-state app))
           (null (pw:vault-palette-candidates))))

    (%maybe-capture s "build/passwords-locked.png")

    ;; Wrong passphrase fails cleanly without unlocking
    (setf (ui-value (pw::%w-gate-input app)) "wrong")
    (pw:pwd-app-unlock app)
    (pump s 2)
    (check "Wrong passphrase keeps vault locked and scrubs ui-secret-input"
      (and (eq :locked (pw:pwd-app-state app))
           (zerop (ui-secret-length (pw::%w-gate-input app)))
           (plusp (length (ui-label-text (pw::%w-gate-error app))))))

    ;; Unlock via ui-secret-input + Return key
    (setf (ui-value (pw::%w-gate-input app)) "demo")
    (app-handle-key app win eng 0 #xff0d 0 1) ; Return
    (pump s 4)
    (check "Unlocking with 'demo' loads metadata entries and scrubs secret input"
      (and (eq :unlocked (pw:pwd-app-state app))
           (zerop (ui-secret-length (pw::%w-gate-input app)))
           (= 7 (length (pw:pwd-app-entries app)))
           (not (null (pw:pwd-app-selected-entry app)))))

    (%maybe-capture s "build/passwords-unlocked.png")

    ;; Category filters, folder filter, and live search
    (pw:pwd-app-select-category app :totp)
    (pump s 2)
    (let ((totp-count (length (pw:pwd-app-filtered-entries app))))
      (pw:pwd-app-select-category app :all)
      (pw:pwd-app-set-search app "github")
      (pump s 2)
      (let ((gh-only (pw:pwd-app-filtered-entries app)))
        (pw:pwd-app-set-search app "")
        (pump s 2)
        (check "Category filter (:TOTP) and live metadata search filter entries accurately"
          (and (= 3 totp-count)
               (= 1 (length gh-only))
               (string= "GitHub" (pw:vault-entry-name (first gh-only)))))))

    ;; Select GitHub, copy password, verify Wayland clipboard + ownership-checked auto-clear
    (let ((gh (find "item-github" (pw:pwd-app-entries app) :key #'pw:vault-entry-id :test #'string=)))
      (pw:pwd-app-select-entry app gh)
      (pump s 2)
      (app-handle-key app win eng 0 #x63 0 1) ; 'c' -> Copy Password
      (pump s 2)
      (let ((copied (backend-clipboard-get hal))
            (banner-vis (ui-visible-p (pw::%w-clip-banner app))))
        ;; If user copies something else to clipboard, auto-clear MUST NOT clobber it!
        (backend-clipboard-set hal "user-unrelated-clipboard-text")
        (pw:pwd-app-clear-clipboard app)
        (let ((preserved (backend-clipboard-get hal)))
          ;; Now copy again and expire timer -> clipboard MUST clear!
          (pw:pwd-app-copy-field app :password)
          (pump s 2)
          (%maybe-capture s "build/passwords-clipboard-banner.png")
          (setf (pw::%pwd-clip-deadline app) (- (get-internal-real-time) 1))
          (pump s 2)
          (let ((cleared (backend-clipboard-get hal)))
            (check "Password copy sets clipboard, preserves unrelated user clipboard, and auto-clears matching secret on timeout"
              (and (string= "gh-mock-p@ss-9841" copied)
                   banner-vis
                   (string= "user-unrelated-clipboard-text" preserved)
                   (or (null cleared) (zerop (length cleared)))
                   (not (pw:pwd-app-clipboard-active-p app))))))))

    ;; Ephemeral Reveal + auto-hide on timeout & scrub
    (app-handle-key app win eng 0 #x72 0 1) ; 'r' -> Reveal Password
    (pump s 2)
    (let* ((revealed-p (pw:pwd-app-reveal-active-p app))
           (shown-buf (pw::%pwd-reveal-secret app))
           (shown-matched-p (string= "gh-mock-p@ss-9841" (ui-label-text (pw::%w-reveal-val app)))))
      (%maybe-capture s "build/passwords-revealed.png")
      (setf (pw::%pwd-reveal-deadline app) (- (get-internal-real-time) 1))
      (pump s 2)
      (check "Reveal shows password transiently and auto-hides & scrubs on timeout"
        (and revealed-p
             shown-matched-p
             (every (lambda (ch) (char= ch #\Nul)) shown-buf)
             (not (pw:pwd-app-reveal-active-p app))
             (null (pw::%pwd-reveal-secret app))
             (not (search "gh-mock-p@ss-9841" (ui-label-text (pw::%w-reveal-val app)))))))

    ;; Command Palette quick-copy integration (zero secrets in candidates!)
    (let* ((items (pw:vault-palette-candidates))
           (gh-pw-item (find "Copy Password: GitHub" items :key #'pal:palette-item-label :test #'string=))
           (gh-totp-item (find "Copy TOTP: GitHub" items :key #'pal:palette-item-label :test #'string=))
           (all-text (format nil "~{~A ~A~^ | ~}"
                             (loop for it in items
                                   collect (pal:palette-item-label it)
                                   collect (pal:palette-item-detail it)))))
      (funcall (pal:palette-item-action-fn gh-totp-item))
      (pump s 2)
      (let ((totp-clip (backend-clipboard-get hal)))
        (pw:pwd-app-clear-clipboard app)
        (generix.notifications:dismiss-notification :all)
        (pump s 2)
        (check "Command Palette surfaces metadata-only [VAULT] quick-copy actions without secret leakage"
          (and gh-pw-item gh-totp-item
               (string= "[VAULT]" (pal:candidate-badge (pal:palette-item-kind gh-pw-item)))
               (not (search "gh-mock-p@ss-9841" all-text))
               (not (search "482917" all-text))
               (string= "482917" totp-clip)))))

    ;; Meta-Run integration: one [VAULT] row per entry, Enter -> Password, Shift+Enter -> Username, Ctrl+Enter -> TOTP
    (let* ((mr-win (pal:meta-run-open-with-prefix "github" s))
           (mr-app (and mr-win (native-window-app mr-win))))
      (pump s 3)
      (let* ((res (pal:meta-run-results mr-app))
             (top (first res))
             (hint (pal::chooser-hint mr-app))
             (mr-all-text (format nil "~{~A ~A~^ | ~}"
                                  (loop for it in (pw:vault-meta-run-candidates)
                                        collect (pal:palette-item-label it)
                                        collect (pal:palette-item-detail it)))))
        (%maybe-capture s "build/passwords-meta-run.png")
        ;; Plain Enter -> copies password to clipboard and closes Meta-Run
        (app-handle-key mr-app mr-win eng 0 #xff0d 0 1)
        (pump s 3)
        (let ((pw-clip (backend-clipboard-get hal))
              (pw-armed (pw:pwd-app-clipboard-active-p app))
              (closed-1 (not (native-window-live-p mr-win))))
          ;; Re-open Meta-Run, match github, Shift+Enter -> copies username to clipboard (never runs raw shell!)
          (let* ((mr-win2 (pal:meta-run-open-with-prefix "github" s))
                 (mr-app2 (and mr-win2 (native-window-app mr-win2))))
            (pump s 2)
            (app-handle-key mr-app2 mr-win2 eng 0 #xff0d #x01 1) ; Shift+Return
            (pump s 3)
            (let ((user-clip (backend-clipboard-get hal))
                  (closed-2 (not (native-window-live-p mr-win2))))
              ;; Re-open Meta-Run, match github, Ctrl+Enter -> copies TOTP to clipboard
              (let* ((mr-win3 (pal:meta-run-open-with-prefix "github" s))
                     (mr-app3 (and mr-win3 (native-window-app mr-win3))))
                (pump s 2)
                (app-handle-key mr-app3 mr-win3 eng 0 #xff0d #x04 1) ; Ctrl+Return
                (pump s 3)
                (let ((totp-clip (backend-clipboard-get hal))
                      (closed-3 (not (native-window-live-p mr-win3))))
                  (pw:pwd-app-clear-clipboard app)
                  (generix.notifications:dismiss-notification :all)
                  (pump s 2)
                  (check "Meta-Run matches unlocked vault entries: Enter copies password, Shift+Enter copies username, Ctrl+Enter copies TOTP"
                    (and top
                         (eq :vault (pal:palette-item-kind top))
                         (string= "GitHub" (pal:palette-item-label top))
                         (search "Copy Password" hint)
                         (search "Shift+Enter  Copy Username" hint)
                         (search "Ctrl+Enter  Copy TOTP" hint)
                         (not (search "gh-mock-p@ss-9841" mr-all-text))
                         (not (search "482917" mr-all-text))
                         closed-1 (string= "gh-mock-p@ss-9841" pw-clip) pw-armed
                         closed-2 (string= "swatson" user-clip)
                         closed-3 (string= "482917" totp-clip))))))))))

    ;; Light theme readability capture (Chroma Lithograph Warm Stone)
    (when (equal (sb-ext:posix-getenv "GENERIX_PASSWORDS_CAPTURE") "1")
      (let ((orig (generix.theme:active-theme)))
        (unwind-protect
             (progn
               (generix.theme:set-active-theme :litho-stone)
               (pump s 4)
               (%maybe-capture s "build/passwords-light-theme.png"))
          (generix.theme:set-active-theme (generix.theme:theme-name orig))
          (pump s 4))))

    ;; Strict 0 B steady-state idle allocation gate (unlocked vault, no active timers)
    (pw:pwd-app-clear-clipboard app)
    (pw:pwd-app-hide-reveal app)
    (generix.notifications:dismiss-notification :all)
    (sb-ext:gc :full t)
    (pump s 12)
    (dotimes (i 60) (session-step s :timeout-ms 0))
    (let* ((root (ui-app-root app))
           (paints-before (ui-paint-count root))
           (bytes-before (settled-heap-bytes)))
      (dotimes (i 4096) (session-step s :timeout-ms 0))
      (let ((bytes (- (settled-heap-bytes) bytes-before)))
        (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
        (check "4096 idle session-step calls allocate 0 B with 0 repaints"
          (and (zerop bytes) (= paints-before (ui-paint-count root))))))

    ;; Generix screen lock immediately auto-locks the vault and wipes clipboard/entries
    (pw:pwd-app-copy-field app :password)
    (pump s 2)
    (invoke-command 'lock-session nil)
    (pump s 2)
    (let ((locked-after-screen (eq :locked (pw:pwd-app-state app)))
          (entries-cleared (null (pw:pwd-app-entries app)))
          (clip-cleared (let ((c (backend-clipboard-get hal))) (or (null c) (zerop (length c))))))
      (invoke-command 'unlock-session nil)
      (pump s 2)
      (check "Generix lock-session immediately auto-locks vault, clears metadata, and clears clipboard"
        (and locked-after-screen entries-cleared clip-cleared
             (null (pw:vault-palette-candidates)))))

    ;; Closing window unregisters poller and cleans up
    (invoke-command 'close-window (window-entry win))
    (pump s 3)
    (check "Closing Passwords window cleans up active app list and singleton window ref"
      (and (null pw::*active-passwords-apps*)
           (null pw::*passwords-window*)))))

(ensure-directories-exist "build/")
(with-checks ("Read-Only Passwords Vault (generix/passwords)")
  (passwords-unit-tests)
  (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
    (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
  (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                   :width 1360 :height 780 :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect (compositor-tests s) (destroy-desktop-session s))))
(format t "~&Passwords checks passed.~%")
