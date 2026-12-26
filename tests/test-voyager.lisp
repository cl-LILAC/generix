;;;; tests/test-voyager.lisp — End-to-end verification of Voyager (M1 + M2 + M3)
;;;;
;;;; Covers:
;;;;   1. Zero HAL/Wayland entanglement (libhal_kms.so zero Wayland, voyager-wpe zero GTK/HAL)
;;;;   2. 100% exported docstring audit (generix.voyager + new generix.tier1 symbols)
;;;;   3. Declarative Desktop vs Reform policy, URL rewrites, native DFA JSON rules, persistence
;;;;   4. Persistent vertical tab groups surviving reboot (restored :HIBERNATED at 0 MB WebKit RAM)
;;;;   5. Reform LRU live-tab budget enforcement (pinning mail.google.com keep-alive)
;;;;   6. :gpu-ui prefix-free link hints, Spacemacs leader keymap, keyboard grab arbitration
;;;;   7. Meta-Run candidates, Object Shelf clipping, Detach-to-BSP & Absorb
;;;;   8. LIVE out-of-process voyager-wpe daemon over DIRECT ZERO-WAYLAND GXBR into headless
;;;;      libhal_kms.so: real WPE 2.54.6 rendering, nonce-authenticated embedded surface claiming,
;;;;      JS-markup blocking + isolated "voyager-chrome" link-hint scanning, live :gpu-ui hint &
;;;;      leader HUD PNG visual captures, synchronous OAuth popup (related-view), SIGKILL fault
;;;;      isolation, and strict 0 B steady-state idle allocation across 4,096 steps!

(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/voyager"))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-voyager
  (:use #:cl #:generix.voyager #:generix.ui #:generix.windows #:generix.protocol
        #:generix.session #:generix.hal #:generix.tier1 #:generix.canvas
        #:generix.theme #:generix.settings #:generix.test-helpers)
  (:local-nicknames (#:shelf #:generix.shelf)
                    (#:notify #:generix.notifications)))
(in-package #:generix.test-voyager)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (cond fmt &rest args)
  (if cond
      (progn (incf *pass*) (format t "  [PASS] ~?~%" fmt args))
      (progn (incf *fail*) (format t "  [FAIL] ~?~%" fmt args))))

(defun run-shell-stdout (program args)
  (with-output-to-string (s)
    (sb-ext:run-program program args :search t :output s :error nil)))

(defun pump (session &optional (n 8) (ms 12))
  (dotimes (i n)
    (session-step session :timeout-ms ms)))

(defun reset-voyager-globals ()
  (voyager-stop-engine)
  (setf *voyager-windows* nil
        *voyager-groups* nil
        *voyager-bookmarks* nil
        *voyager-history* nil
        *voyager-downloads* nil
        *voyager-closed-tabs* nil))

(format t "~&=== Generix Voyager Full Verification Suite (M1 + M2 + M3) ===~%")

;;; ---------------------------------------------------------------------------
;;; 1. Zero HAL / Kernel Entanglement Checks
;;; ---------------------------------------------------------------------------
(let* ((kms-ldd (run-shell-stdout "ldd" '("build/libhal_kms.so")))
       (wpe-bin (if (probe-file "build/voyager-wpe") "build/voyager-wpe" "apps/voyager/c/voyager-wpe"))
       (wpe-ldd (run-shell-stdout "ldd" (list wpe-bin))))
  (check (and (plusp (length kms-ldd))
              (not (search "wayland" kms-ldd :test #'char-equal))
              (not (search "webkit" kms-ldd :test #'char-equal)))
         "build/libhal_kms.so links ZERO libwayland and ZERO WebKit libraries")
  (check (and (plusp (length wpe-ldd))
              (search "libWPEWebKit-2.0" wpe-ldd)
              (not (search "libgtk" wpe-ldd :test #'char-equal))
              (not (search "libhal_" wpe-ldd :test #'char-equal)))
         "~A links WPEWebKit-2.0 with ZERO GTK and ZERO libhal_*" wpe-bin))

;;; ---------------------------------------------------------------------------
;;; 2. Exported Docstring Audit
;;; ---------------------------------------------------------------------------
(let ((missing nil))
  (do-external-symbols (s :generix.voyager)
    (unless (or (documentation s 'function)
                (documentation s 'variable)
                (documentation s 'type))
      (push s missing)))
  (dolist (s '(generix.tier1:surface-entry-embedded-foreign-id
               generix.tier1:surface-entry-embedded-foreign-rect
               generix.tier1:surface-entry-attach-foreign-surface
               generix.tier1:surface-entry-detach-foreign-surface
               generix.tier1:*embedded-surface-claimers*
               generix.tier1:register-embedded-surface-claimer
               generix.tier1:unregister-embedded-surface-claimer
               generix.tier1:report-desktop-event))
    (unless (or (documentation s 'function) (documentation s 'variable))
      (push s missing)))
  (check (null missing) "100%% of exported Voyager & Tier-1 embedded-surface symbols have docstrings (missing=~S)" missing))

;;; ---------------------------------------------------------------------------
;;; 3. Policy Engine, Reform Resource Diet & Persistence
;;; ---------------------------------------------------------------------------
(with-temp-dir (state-dir "voyager-unit-" :in "build/")
  (let ((*voyager-state-dir* (namestring state-dir))
        (*voyager-site-rules* (copy-list *voyager-site-rules*)))
    (check (string= "old.reddit.com" (voyager-url-host "https://old.reddit.com/r/lisp"))
           "voyager-url-host extracts lowercased host")
    (check (string= "https://github.com/cl-LILAC" (voyager-resolve-input-url "github.com/cl-LILAC"))
           "voyager-resolve-input-url promotes bare domain to https://")
    (check (search "common+lisp" (voyager-resolve-input-url "common lisp"))
           "voyager-resolve-input-url turns multi-word query into search URL")

    ;; Reform profile defaults JS OFF on unknown hosts, ON on allowlist, rewrites www.reddit -> old.reddit
    (multiple-value-bind (pol url) (resolve-site-policy "https://example.org/post" :reform-p t)
      (check (and (not (web-policy-js-p pol)) (not (web-policy-webfonts-p pol))
                  (string= url "https://example.org/post"))
             "Reform profile defaults unknown domains to JS=OFF, webfonts=OFF"))
    (multiple-value-bind (pol url) (resolve-site-policy "https://www.reddit.com/r/lisp" :reform-p t)
      (check (and (web-policy-js-p pol) (string= url "https://old.reddit.com/r/lisp"))
             "Reform profile enables JS on reddit and rewrites www.reddit.com -> old.reddit.com"))
    (multiple-value-bind (pol url) (resolve-site-policy "https://mail.google.com/mail/u/0/" :reform-p t)
      (declare (ignore url))
      (check (and (web-policy-js-p pol) (web-policy-keep-alive-p pol))
             "mail.google.com gets JS=ON and keep-alive=T"))
    (multiple-value-bind (pol url) (resolve-site-policy "https://example.org/post" :reform-p nil)
      (declare (ignore url))
      (check (and (web-policy-js-p pol) (web-policy-webfonts-p pol))
             "Desktop profile defaults unknown domains to JS=ON, webfonts=ON"))

    ;; Native Safari JSON content filter rules
    (let ((d-json (voyager-default-content-filter-json :reform-p nil))
          (r-json (voyager-default-content-filter-json :reform-p t)))
      (check (and (search "doubleclick" d-json) (not (search "\"font\"" d-json)))
             "Desktop DFA filter blocks ad/tracker networks without blocking webfonts")
      (check (and (search "doubleclick" r-json) (search "\"font\"" r-json))
             "Reform DFA filter blocks ad/tracker networks AND third-party webfonts"))

    ;; Persist & reload policy overrides
    (define-site-rule "news.ycombinator.com" :js-p nil)
    (voyager-save-policy-overrides)
    (setf *voyager-site-rules* nil)
    (check (voyager-load-policy-overrides) "Policy overrides loaded from policy.sexp")
    (multiple-value-bind (pol url) (resolve-site-policy "https://news.ycombinator.com/" :reform-p nil)
      (declare (ignore url))
      (check (not (web-policy-js-p pol)) "Persisted per-site JS=OFF rule survives reload"))

    ;;; -------------------------------------------------------------------------
    ;;; 4. Persistent Vertical Tab Groups & Reboot Survival (0 MB RAM on Boot)
    ;;; -------------------------------------------------------------------------
    (reset-voyager-globals)
    (let* ((g1 (voyager-create-group "Inbox & Daily" :color-role :accent))
           (g2 (voyager-create-group "LILAC Research" :color-role :ok :collapsed-p t))
           (eng (voyager-make-mock-engine))
           (app (voyager-open-window))
           (t1 (web-open "https://mail.google.com/" :window app :group g1))
           (t2 (web-open "https://github.com/cl-LILAC" :window app :group g2))
           (t3 (web-open "https://example.org/notes" :window app :group g2)))
      (declare (ignore eng t3))
      (setf (web-tab-scroll-y t2) 420
            (web-tab-title t1) "Gmail Inbox"
            (web-tab-title t2) "cl-LILAC GitHub")
      (voyager-save-session :active-tab-id (web-tab-id t2))
      ;; Simulate full reboot: wipe all in-memory state
      (reset-voyager-globals)
      (multiple-value-bind (ok active-id) (voyager-load-session)
        (check (and ok (eql active-id (web-tab-id t2)))
               "Persistent tab groups reload cleanly after reboot (active-id=~S)" active-id)
        (check (= (length *voyager-groups*) 2)
               "Restored exact 2 persistent tab groups (~D)" (length *voyager-groups*))
        (let ((rg2 (voyager-find-group "LILAC Research"))
              (rt2 (voyager-find-tab (web-tab-id t2))))
          (check (and rg2 (web-tab-group-collapsed-p rg2))
                 "Group collapsed state survives reboot")
          (check (and rt2 (eq (web-tab-lifecycle rt2) :hibernated)
                      (= (web-tab-scroll-y rt2) 420)
                      (string= (web-tab-title rt2) "cl-LILAC GitHub"))
                 "Restored tabs start :HIBERNATED (0 MB WebKit RAM) with scroll-y & title intact")
          (check (every (lambda (x) (eq (web-tab-lifecycle x) :hibernated)) (voyager-all-tabs))
                 "All restored tabs across all groups boot hibernated")))

      ;;; -----------------------------------------------------------------------
      ;;; 5. Reform LRU Live-Tab Budget Enforcement
      ;;; -----------------------------------------------------------------------
      (let ((*voyager-profile-mode* :reform))
        (voyager-make-mock-engine)
        (let* ((app2 (voyager-open-window))
               (gmail (find "Gmail Inbox" (voyager-all-tabs) :key #'web-tab-title :test #'string=))
               (gh    (find "cl-LILAC GitHub" (voyager-all-tabs) :key #'web-tab-title :test #'string=))
               (ex    (find "https://example.org/notes" (voyager-all-tabs) :key #'web-tab-url :test #'string=))
               (t4    (web-open "https://old.reddit.com/" :window app2)))
          (setf (web-tab-keep-alive-p gmail) t)
          (web-select-tab gmail :window app2)
          (web-select-tab gh :window app2)
          (web-select-tab ex :window app2)
          (web-select-tab t4 :window app2)
          (check (eq (web-tab-lifecycle gmail) :live)
                 "Keep-alive Gmail tab is protected from Reform LRU hibernation")
          (check (eq (web-tab-lifecycle t4) :live)
                 "Active tab stays :LIVE under Reform budget")
          (check (<= (count :live (voyager-all-tabs) :key #'web-tab-lifecycle) 2)
                 "Reform LRU budget caps live WebProcesses at <= 2 (actual=~D)"
                 (count :live (voyager-all-tabs) :key #'web-tab-lifecycle))

          ;;; -------------------------------------------------------------------
          ;;; 6. Prefix-Free :gpu-ui Link Hints & Spacemacs Leader Key
          ;;; -------------------------------------------------------------------
          (dolist (cnt '(5 9 25 120))
            (let* ((lbls (voyager-generate-hint-labels cnt))
                   (uniq (= (length lbls) (length (remove-duplicates lbls :test #'string=))))
                   (prefix-free
                     (loop for a in lbls
                           always (loop for b in lbls
                                        never (and (not (eq a b))
                                                   (<= (length a) (length b))
                                                   (string= a b :end2 (length a)))))))
              (check (and (= (length lbls) cnt) uniq prefix-free)
                     "Hint labels for ~D links are unique and strictly prefix-free" cnt)))
          (let ((parsed (voyager-parse-hint-targets
                         "[{\"id\":0,\"x\":10,\"y\":20,\"w\":80,\"h\":24},{\"id\":1,\"x\":120,\"y\":20,\"w\":60,\"h\":24}]")))
            (check (= (length parsed) 2)
                   "voyager-parse-hint-targets parses JSON scanner payload into labeled rects"))

          ;; Spacemacs Leader key (Ctrl+Space -> 'z' toggles Zen mode!)
          (check (not (voyager-leader-active-p app2)) "Leader starts inactive")
          (app-handle-key app2 nil nil 0 #x20 4 +hal-key-pressed+)
          (check (voyager-leader-active-p app2) "Ctrl+Space activates Spacemacs leader HUD")
          (check (app-wants-keyboard-grab-p app2) "Leader HUD grabs keyboard focus from webpage")
          (app-handle-key app2 nil nil 0 (char-code #\z) 0 +hal-key-pressed+)
          (check (and (not (voyager-leader-active-p app2))
                      (slot-value app2 'generix.voyager::zen-p))
                 "Leader 'z' toggles Zen mode and cleanly closes leader HUD")
          ;; Toggle Zen back off via leader
          (app-handle-key app2 nil nil 0 #x20 4 +hal-key-pressed+)
          (app-handle-key app2 nil nil 0 (char-code #\z) 0 +hal-key-pressed+)

          ;; Keyboard grab arbitration: live tab with bound surface + chrome unfocused -> NIL!
          (setf (web-tab-surface-id t4) 999
                (slot-value app2 'generix.voyager::chrome-focus-p) nil)
          (check (not (app-wants-keyboard-grab-p app2))
                 "Focused live webpage releases keyboard grab so bare keys reach Gmail/Reddit")
          (setf (slot-value app2 'generix.voyager::chrome-focus-p) t)
          (check (app-wants-keyboard-grab-p app2)
                 "Focused Voyager chrome re-acquires keyboard grab for omnibox/leader")

          ;; Meta-Run candidates cover live + hibernated tabs + bookmarks
          (voyager-add-bookmark "https://cl-lilac.org/" "LILAC OS")
          (let ((cands (voyager-palette-candidates)))
            (check (>= (length cands) 4)
                   "Meta-Run voyager-palette-candidates returns tabs (live+hibernated) & bookmarks (~D)"
                   (length cands))))))))

;;; ---------------------------------------------------------------------------
;;; 8. LIVE Out-of-Process voyager-wpe Daemon + Direct ZERO-WAYLAND GXBR
;;;    on Headless libhal_kms.so + Visual PNG Captures + 0 B Idle Gate!
;;; ---------------------------------------------------------------------------
(format t "~&--- Live End-to-End Test: voyager-wpe -> Direct GXBR -> libhal_kms.so (ZERO Wayland) ---~%")
(reset-voyager-globals)

(with-temp-dir (home "voyager-kms-e2e-" :in "build/")
  (let* ((*voyager-state-dir* (namestring (merge-pathnames "voyager-state/" home)))
         (*voyager-profile-mode* :desktop)
         (session (make-workspace-session :backend :kms
                                          :nested-p nil
                                          :headless-p t
                                          :width 1280 :height 800
                                          :launch-listener-p nil
                                          :launch-inspector-p nil)))
    (unwind-protect
         (let* ((be (session-backend session))
                (eng (session-engine session))
                (gxbr-sock (backend-bridge-socket be)))
           (switch-theme :litho-stone)
           (setf (setting-value :gpu-ui) t
                 generix.gpu-ui:*gpu-ui-enabled-p* t
                 (setting-value :gpu-ui-materials) :rich)
           (pump session 6 8)

           ;; Create organized persistent tab groups before launching engine
           (let* ((g-daily (voyager-create-group "Daily" :color-role :accent))
                  (g-dev   (voyager-create-group "LILAC Dev" :color-role :ok))
                  (app     (voyager-open-window))
                  (veng    (voyager-start-engine :display-mode :gxbr
                                                 :gxbr-sock gxbr-sock
                                                 :shm-p t
                                                 :reform-p nil
                                                 :event-handler #'generix.voyager::%voyager-on-engine-event)))
             (check (and veng (web-engine-connected-p veng))
                    "Real voyager-wpe daemon started & connected via VYGR v1 (version=~S mode=~S)"
                    (and veng (web-engine-version veng))
                    (and veng (web-engine-mode veng)))
             (check (eq (web-engine-mode veng) :gxbr)
                    "voyager-wpe is running in DIRECT ZERO-WAYLAND :GXBR mode (0 Wayland sockets!)")

             ;; Open a self-contained HTML test page with:
             ;;  - bright unmistakable coral/teal hero banner (visually verifiable in PNG!)
             ;;  - inline <script> that would flip banner text if page JS ran
             ;;  - multiple clickable links/buttons for :gpu-ui link hints!
             (let* ((html-page
                      "data:text/html,<html><head><title>Voyager%20KMS%20Live</title></head><body style='margin:0;background:%23183044;color:%23f4efe6;font-family:sans-serif;padding:36px'><div style='background:%23c84b31;padding:24px;border-radius:8px'><h1 id='hdr' style='margin:0'>VOYAGER%20LIVE%20ON%20GXBR%20KMS</h1><p id='js-flag'>PAGE-JS-BLOCKED</p></div><div style='margin-top:24px;display:flex;gap:16px'><a href='%23a' style='background:%232d6a4f;color:white;padding:12px%2020px;text-decoration:none'>Alpha%20Link</a><button style='background:%23e9c46a;color:%23111;padding:12px%2020px;border:none'>Beta%20Button</button><a href='%23c' style='background:%23457b9d;color:white;padding:12px%2020px;text-decoration:none'>Gamma%20Action</a></div><script>document.getElementById('js-flag').textContent='PAGE-JS-RAN';</script></body></html>")
                    ;; Pin JS=OFF on this data: test tab to prove enable-javascript-markup=FALSE
                    ;; blocks inline <script> while voyager-chrome hints STILL work!
                    (tab1 (generix.voyager::%allocate-tab-record
                           :url html-page :title "Voyager KMS Live" :group g-daily
                           :js-enabled-p nil :lifecycle :hibernated))
                    (tab2 (generix.voyager::%allocate-tab-record
                           :url "https://github.com/cl-LILAC" :title "cl-LILAC (Hibernated)"
                           :group g-dev :lifecycle :hibernated)))
               (declare (ignore tab2))
               (web-select-tab tab1 :window app)

               ;; Wait for GXBR surface map + claim + WPE load + frame commit!
               (loop repeat 120
                     do (session-step session :timeout-ms 16)
                     until (and (> (web-tab-surface-id tab1) 0)
                                (string= (web-tab-title tab1) "Voyager KMS Live")))
               (pump session 20 16)

               (check (> (web-tab-surface-id tab1) 0)
                      "GXBR tab surface mapped and securely claimed via session nonce (sid=~D)"
                      (web-tab-surface-id tab1))
               (check (= (length (engine-list-active-surfaces eng)) 1)
                      "Claimed Voyager viewport is hidden from BSP tiling (active top-level windows=~D)"
                      (length (engine-list-active-surfaces eng)))
               (let ((nw (generix.voyager::%voyager-find-native-window app)))
                 (check (and nw (= (surface-entry-embedded-foreign-id (window-entry nw))
                                   (web-tab-surface-id tab1)))
                        "Native Voyager window attached WPE foreign surface into its viewport slot"))

               ;; Verify inline <script> was BLOCKED (js-flag == PAGE-JS-BLOCKED) while
               ;; isolated "voyager-chrome" eval_js STILL executes cleanly!
               (let ((flag-val nil)
                     (flag-done nil))
                 (web-eval-js tab1 "document.getElementById('js-flag').textContent"
                              :callback (lambda (ok val err)
                                          (declare (ignore err))
                                          (setf flag-val (and ok val) flag-done t)))
                 (loop repeat 60 do (session-step session :timeout-ms 16) until flag-done)
                 (check (string= (or flag-val "") "PAGE-JS-BLOCKED")
                        "Page <script> blocked by enable-javascript-markup=FALSE while voyager-chrome JS works (flag=~S)"
                        flag-val))

               ;; Visual Capture 1: Live WPE webpage embedded inside Voyager vertical-tab Litho chrome!
               (capture-session-png session "build/voyager-kms-gxbr.png")
               ;; Verify rendered WPE pixels inside viewport show the unmistakable coral hero banner!
               (let* ((nw (generix.voyager::%voyager-find-native-window app))
                      (ent (window-entry nw)))
                 (multiple-value-bind (efid efx efy efw efh) (surface-entry-embedded-foreign-rect ent)
                   (declare (ignore efid efw efh))
                   (multiple-value-bind (buf w h) (backend-capture-rgba be (engine-output-id eng))
                     (let* ((sx (min (1- w) (+ (surface-entry-x ent) (truncate efx) 100)))
                            (sy (min (1- h) (+ (surface-entry-y ent) (truncate efy) 60)))
                            (off (* 4 (+ sx (* sy w))))
                            (r (aref buf off)) (g (aref buf (+ off 1))) (b (aref buf (+ off 2))))
                       (check (and (> r 150) (< g 110) (< b 80))
                              "Live WPE WebKit coral banner pixels composited 1:1 inside Voyager viewport (RGB=~D,~D,~D at ~D,~D)"
                              r g b sx sy)))))

               ;; Visual Capture 2: Full :gpu-ui Link Hints painted directly ON TOP of WPE viewport!
               (voyager-enter-hints app)
               (loop repeat 60
                     do (session-step session :timeout-ms 16)
                     until (plusp (length (slot-value app 'generix.voyager::hint-targets))))
               (pump session 6 12)
               (check (>= (length (slot-value app 'generix.voyager::hint-targets)) 3)
                      ":gpu-ui Link Hints discovered ~D clickable targets even with page JS=OFF!"
                      (length (slot-value app 'generix.voyager::hint-targets)))
               (capture-session-png session "build/voyager-gpu-hints.png")
               (voyager-exit-hints app)

               ;; Visual Capture 3: Spacemacs Which-Key Leader HUD over live WPE viewport!
               (voyager-enter-leader app)
               (pump session 6 12)
               (capture-session-png session "build/voyager-leader-hud.png")
               (voyager-exit-leader app)
               (pump session 4 10)

               ;; Live OAuth related-view popup test (with JS=ON)
               (let ((pop-tab (web-open
                               "data:text/html,<html><head><title>OAuth%20Parent</title></head><body><button id='go' onclick=\"window.open('data:text/html,<title>OAuth%20Popup</title><h1>OK</h1>')\">Login</button></body></html>"
                               :window app)))
                 (loop repeat 80
                       do (session-step session :timeout-ms 16)
                       until (string= (web-tab-title pop-tab) "OAuth Parent"))
                 (let ((before-count (length (voyager-all-tabs))))
                   (web-eval-js pop-tab "document.getElementById('go').click()")
                   (loop repeat 60
                         do (session-step session :timeout-ms 16)
                         until (> (length (voyager-all-tabs)) before-count))
                   (check (> (length (voyager-all-tabs)) before-count)
                          "Synchronous WebKitWebView::create (related-view) OAuth popup opened child tab (~D -> ~D tabs)"
                          before-count (length (voyager-all-tabs)))))

               ;; Detach tab -> BSP tile & Absorb back
               (let ((win-before (length *voyager-windows*))
                     (detached (web-detach-tab tab1)))
                 (pump session 6 10)
                 (check (= (length *voyager-windows*) (1+ win-before))
                        "web-detach-tab popped tab into its own BSP Voyager window")
                 (web-absorb-window detached)
                 (pump session 6 10)
                 (check (= (length *voyager-windows*) win-before)
                        "web-absorb-window merged detached tile back cleanly"))

               ;; Super+/ Contextual Keymap Cheat-Sheet integration
               (multiple-value-bind (km-title km-rows)
                   (generix.keymap-overlay:contextual-keymap-entries app)
                 (check (and (stringp km-title) (search "Voyager" km-title)
                             (find "Ctrl+W" km-rows :key #'generix.keymap-overlay:keymap-row-chord :test #'string=)
                             (find "C-Spc t d" km-rows :key #'generix.keymap-overlay:keymap-row-chord :test #'string=)
                             (find "C-Spc g x" km-rows :key #'generix.keymap-overlay:keymap-row-chord :test #'string=)
                             (find "C-Spc g d" km-rows :key #'generix.keymap-overlay:keymap-row-chord :test #'string=))
                        "Super+/ contextual-keymap-entries publishes Voyager chords & group close/delete (~D rows)"
                        (length km-rows)))

               ;; Close group (hide + unload + keep URLs) & Reopen & Delete group (purge records)
               (let* ((cg (voyager-create-group "ArchiveMe"))
                      (ct (generix.voyager::%allocate-tab-record
                           :url "https://example.org/kept" :title "Kept URL" :group cg :lifecycle :live)))
                 (voyager-close-group cg :hibernate-fn #'web-hibernate-tab)
                 (check (and (web-tab-group-closed-p cg)
                             (eq (web-tab-lifecycle ct) :hibernated)
                             (null (member cg (voyager-open-groups)))
                             (member cg (voyager-closed-groups))
                             (string= "https://example.org/kept" (web-tab-url (first (web-tab-group-tabs cg)))))
                        "voyager-close-group hides group, unloads tabs to :HIBERNATED, and preserves URLs")
                 (voyager-reopen-group cg)
                 (check (and (not (web-tab-group-closed-p cg))
                             (member cg (voyager-open-groups))
                             (eq (web-tab-lifecycle ct) :hibernated))
                        "voyager-reopen-group restores closed group with tabs kept :HIBERNATED")
                 (voyager-delete-group cg)
                 (check (and (null (voyager-find-group "ArchiveMe"))
                             (null (voyager-find-tab (web-tab-id ct))))
                        "voyager-delete-group unloads tabs and permanently removes group & tab records"))

               ;; Reform fast env verification
               (let ((env (generix.voyager::%build-daemon-env t t)))
                 (check (and (member "WEBKIT_DISABLE_DMABUF_RENDERER=1" env :test #'string=)
                             (member "WEBKIT_DISABLE_COMPOSITING_MODE=1" env :test #'string=)
                             (member "WEBKIT_USE_SINGLE_WEB_PROCESS=1" env :test #'string=))
                        "Reform fast daemon env sets DMABUF=0, COMPOSITING=0, SINGLE_WEB_PROCESS=1"))

               ;; Object Shelf clip
               (web-clip-to-shelf tab1 :kind :url)
               (check (plusp (length (shelf:shelf-items (shelf:session-shelf session))))
                      "web-clip-to-shelf pinned Voyager tab URL onto Generix Object Shelf")

               ;; Live self-signed HTTPS TLS certificate exception round-trip!
               (let* ((cert-file (namestring (merge-pathnames "self-signed.crt" home)))
                      (key-file  (namestring (merge-pathnames "self-signed.key" home)))
                      (srv-py    (namestring (merge-pathnames "tls-srv.py" home)))
                      (port-file (namestring (merge-pathnames "tls-port.txt" home))))
                 (sb-ext:run-program "openssl"
                                     (list "req" "-x509" "-newkey" "rsa:2048" "-nodes"
                                           "-keyout" key-file "-out" cert-file
                                           "-days" "1" "-subj" "/CN=127.0.0.1"
                                           "-addext" "subjectAltName=IP:127.0.0.1")
                                     :search t :output nil :error nil :wait t)
                 (with-open-file (out srv-py :direction :output :if-exists :supersede)
                   (write-string
                    "import http.server, ssl, sys
class H(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        body = b'<!doctype html><html><head><title>VOYAGER-SELF-SIGNED-OK</title></head><body><h1>TLS OK</h1></body></html>'
        self.send_response(200)
        self.send_header('Content-Type', 'text/html')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)
    def log_message(self, *a): pass
srv = http.server.HTTPServer(('127.0.0.1', 0), H)
ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
ctx.load_cert_chain(sys.argv[1], sys.argv[2])
srv.socket = ctx.wrap_socket(srv.socket, server_side=True)
open(sys.argv[3], 'w').write(str(srv.server_address[1]))
srv.serve_forever()
" out))
                 (let ((srv (sb-ext:run-program "python3" (list srv-py cert-file key-file port-file)
                                                :search t :wait nil :output nil :error nil)))
                   (unwind-protect
                        (progn
                          (loop repeat 40 until (probe-file port-file) do (sleep 0.05))
                          (let* ((port (and (probe-file port-file)
                                            (string-trim '(#\Space #\Newline #\Return)
                                                         (uiop:read-file-string port-file))))
                                 (tls-url (format nil "https://127.0.0.1:~A/" port))
                                 (tls-tab (web-open tls-url :window app)))
                            (loop repeat 120
                                  do (session-step session :timeout-ms 25)
                                  until (web-tab-tls-error tls-tab))
                            (let ((te (web-tab-tls-error tls-tab)))
                              (check (and te (string= "127.0.0.1" (getf te :host))
                                          (stringp (getf te :errors))
                                          (plusp (length (getf te :errors))))
                                     "Self-signed HTTPS triggers :tab-tls-error with host & reason (got ~S)" te)
                              (let ((nw (generix.voyager::%voyager-find-native-window app)))
                                (check (and nw (zerop (surface-entry-embedded-foreign-id (window-entry nw))))
                                       "Embedded surface detaches cleanly while native TLS warning card is shown")))
                            ;; Click/invoke Trust Certificate & Continue
                            (web-allow-tls tls-tab)
                            (loop repeat 160
                                  do (session-step session :timeout-ms 25)
                                  until (string= "VOYAGER-SELF-SIGNED-OK" (web-tab-title tls-tab)))
                            (check (and (null (web-tab-tls-error tls-tab))
                                        (string= "VOYAGER-SELF-SIGNED-OK" (web-tab-title tls-tab)))
                                   "web-allow-tls trusts exact cert+host and loads self-signed HTTPS page (title=~S)"
                                   (web-tab-title tls-tab))
                            (web-close-tab tls-tab)))
                     (ignore-errors (sb-ext:process-kill srv 15))
                     (ignore-errors (sb-ext:process-wait srv)))))

               ;; Strict 0 B steady-state idle gate across 4,096 steps!
               (web-select-tab tab1 :window app)
               (notify:dismiss-notification :all)
               (pump session 40 12)
               (sb-ext:gc :full t)
               (let ((b0 (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096)
                   (session-step session :timeout-ms 0))
                 (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                   (check (zerop delta)
                          "Strict 0 B idle gate with live voyager-wpe GXBR connected across 4,096 steps (consed=~D B)"
                          delta)))

               ;; Fault-isolation & crash-recovery test: SIGKILL (-9) voyager-wpe while live!
               (let ((proc (generix.voyager::web-engine-process veng))
                     (log-path (generix.voyager::%daemon-log-path)))
                 (check (not (null (probe-file log-path)))
                        "voyager-wpe stderr log file created at ~A" log-path)
                 (when (and proc (sb-ext:process-alive-p proc))
                   (sb-ext:process-kill proc 9)
                   (sb-ext:process-wait proc))
                 (pump session 12 10)
                 (check (not (web-engine-connected-p veng))
                        "SIGKILL (-9) on voyager-wpe detected cleanly; Generix & libhal_kms.so 100%% alive")
                 (check (and (eq (web-tab-lifecycle tab1) :crashed)
                             (eq (generix.voyager::web-tab-crash-reason tab1) :engine-exit)
                             (stringp *voyager-last-engine-error*)
                             (search "9" *voyager-last-engine-error*))
                        "SIGKILL transitions active tab to :CRASHED (:ENGINE-EXIT) with crash reason (~S)"
                        *voyager-last-engine-error*)
                 (let ((nw (generix.voyager::%voyager-find-native-window app)))
                   (check (and nw (zerop (surface-entry-embedded-foreign-id (window-entry nw))))
                          "Embedded foreign surface auto-detached after voyager-wpe SIGKILL"))
                 ;; Reloading the crashed tab must respawn voyager-wpe and re-bind the live surface!
                 (web-reload tab1)
                 (loop repeat 140
                       do (session-step session :timeout-ms 25)
                       until (and *voyager-engine*
                                  (web-engine-connected-p *voyager-engine*)
                                  (eq (web-tab-lifecycle tab1) :live)
                                  (/= (web-tab-surface-id tab1) +hal-handle-null+)))
                 (check (and *voyager-engine*
                             (web-engine-connected-p *voyager-engine*)
                             (eq (web-tab-lifecycle tab1) :live)
                             (/= (web-tab-surface-id tab1) +hal-handle-null+))
                        "web-reload after daemon crash cleanly respawned voyager-wpe & restored live tab")))))
      (voyager-stop-engine)
      (destroy-desktop-session session))))

(format t "~&=== Voyager Suite: ~D passed, ~D failed ===~%" *pass* *fail*)
(when (> *fail* 0) (sb-ext:exit :code 1))
