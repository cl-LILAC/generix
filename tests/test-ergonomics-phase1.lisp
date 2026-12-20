;;;; Phase 1 Ergonomics Wave test suite:
;;;;   1. Open Meta-Run Provider Protocol (CLOS descriptor, registry, priority,
;;;;      live redefinition, custom categories/prefixes/badges, error isolation, removal)
;;;;   2. Backwards compatibility (built-in categories, Shadow Realm, context ranking,
;;;;      Litho Target Lighting, vault & web provider integration)
;;;;   3. Expanded define-generix-plugin lifecycle (:command, :meta-run-provider,
;;;;      :keybind with core-binding restore, :application; load, reload, rollback, unload)
;;;;   4. Exported docstrings audit + 0 B steady-state idle allocation (4,096 ticks)

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.ergonomics-phase1-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.theme
        #:generix.windows #:generix.ui #:generix.palette #:generix.plugins
        #:generix.session #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:pw #:generix.passwords)
                    (#:ff #:generix.firefox-bridge)))
(in-package #:generix.ergonomics-phase1-tests)

(defun pump (session &optional (n 4))
  (dotimes (i n)
    (engine-tick (session-engine session))
    (session-sync-workspace session)))

(defun fixture-file (dir relative source)
  (let ((path (merge-pathnames relative dir)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string source out))
    (truename path)))

;;; Dynamic symbol collector for live redefinition testing
(defun dynamic-test-collector (engine &key editor-app)
  (declare (ignore engine editor-app))
  (list (make-instance 'palette-item :kind :track :label "V1 Track" :detail "Initial version")))

(defvar *plugin-cmd-calls* nil)

(defun test-provider-protocol ()
  (let ((builtins '(:native-apps :menu-commands :windows :buffers :commands :desktop-apps
                    :firefox :nyxt :vault :project-files :home-files :docs :discovery
                    :path-executables)))
    (run-check "All 14 built-in Meta-Run sources are registered as CLOS META-RUN-PROVIDER descriptors"
      (and (every (lambda (id)
                    (let ((p (find-meta-run-provider id)))
                      (and (typep p 'meta-run-provider)
                           (typep p 'standard-object)
                           (meta-run-provider-source-location p)
                           (plusp (length (meta-run-provider-documentation p))))))
                  builtins)
           (equal builtins
                  (remove-if-not (lambda (id) (member id builtins))
                                 (mapcar #'meta-run-provider-id (list-meta-run-providers))))))

    (run-check "META-RUN-PROVIDER implements PRESENT-OBJECT"
      (multiple-value-bind (ptype label) (present-object (find-meta-run-provider :native-apps))
        (and (eq ptype 'presentation-object) (stringp label) (search "NATIVE-APPS" label))))

    (unwind-protect
         (let ((app (make-instance 'meta-run-app)))
           ;; Priority ordering + deterministic ID tie-breaking
           (define-meta-run-provider :test-tie-z
             :category :music :category-label "Music" :prefix #\~ :badge "[MUS]" :priority 55
             :collector (lambda (eng &key editor-app)
                          (declare (ignore eng editor-app))
                          (list (make-instance 'palette-item :kind :track :label "Zeta Sonata" :detail "Album Z")))
             :documentation "Tie-break test Z.")
           (define-meta-run-provider :test-tie-a
             :category :music :badge "[MUS]" :priority 55
             :collector 'dynamic-test-collector
             :documentation "Tie-break test A.")
           (define-meta-run-provider :test-prefixless
             :category :notes-custom :category-label "Scratch" :prefix nil :badge "[SCR]" :priority 56
             :collector (lambda (eng &key editor-app)
                          (declare (ignore eng editor-app))
                          (list (make-instance 'palette-item :kind :scratch :label "Scratch Idea" :detail "Local note")))
             :documentation "Prefixless custom category provider.")
           (define-meta-run-provider :test-hijack
             :category :hijack-cat :category-label "Hijack" :prefix #\! :badge "[HJ]" :priority 57
             :collector (lambda (eng &key editor-app)
                          (declare (ignore eng editor-app))
                          (list (make-instance 'palette-item :kind :hj :label "Hijack Item" :detail "Should not steal !")))
             :documentation "Attempts to reuse built-in ! prefix.")
           (define-meta-run-provider :test-boom
             :category :music :priority 54
             :collector (lambda (eng &key editor-app)
                          (declare (ignore eng editor-app))
                          (error "simulated provider failure"))
             :documentation "Always throws to verify error isolation.")

           (let* ((ordered-ids (mapcar #'meta-run-provider-id (list-meta-run-providers)))
                  (pos-boom (position :test-boom ordered-ids))
                  (pos-a (position :test-tie-a ordered-ids))
                  (pos-z (position :test-tie-z ordered-ids))
                  (pos-pl (position :test-prefixless ordered-ids)))
             (run-check "Providers sort by numeric priority with deterministic ID tie-break"
               (and pos-boom pos-a pos-z pos-pl
                    (< pos-boom pos-a pos-z pos-pl))))

           ;; Refresh with error isolation, custom categories, prefixes, badges
           (meta-run-refresh-candidates app nil :query "")
           (run-check "Throwing provider is isolated and records last-error without breaking Meta-Run"
             (let ((boom (find-meta-run-provider :test-boom)))
               (and (search "simulated provider failure" (or (meta-run-provider-last-error boom) ""))
                    (find "V1 Track" (generix.palette::%meta-run-all-items app)
                          :key #'palette-item-label :test #'string=)
                    (find "Zeta Sonata" (generix.palette::%meta-run-all-items app)
                          :key #'palette-item-label :test #'string=))))

           ;; Live symbol collector redefinition without re-registering provider
           (setf (fdefinition 'dynamic-test-collector)
                 (lambda (engine &key editor-app)
                   (declare (ignore engine editor-app))
                   (list (make-instance 'palette-item :kind :track :label "V2 Track Live" :detail "Hot-redefined"))))
           (meta-run-refresh-candidates app nil :query "~")
           (run-check "Symbol collector live-redefinition takes effect immediately and ~ filters custom category"
             (and (eq :music (meta-run-category app))
                  (equal '(:music "bach") (multiple-value-list (meta-run-parse-query "~bach")))
                  (equal '("V2 Track Live" "Zeta Sonata")
                         (mapcar #'palette-item-label (meta-run-results app)))
                  (every (lambda (it) (string= "[MUS]" (palette-item-badge it)))
                         (meta-run-results app))))

           ;; Custom badge reaches rendered UI candidate-row widgets
           (let ((row (first (ui-children (generix.palette::chooser-rows app)))))
             (run-check "Custom provider :BADGE is displayed on candidate-row widgets"
               (and row (string= "[MUS]" (chooser-row-badge row)))))

           ;; Built-in ! prefix is NOT hijacked by custom provider
           (run-check "Built-in prefixes (! > # @ % ?) remain protected from custom provider collisions"
             (and (equal '(:apps "sbcl") (multiple-value-list (meta-run-parse-query "!sbcl")))
                  (equal '(:cmds "quit") (multiple-value-list (meta-run-parse-query ">quit")))
                  (equal '(:wins "sh") (multiple-value-list (meta-run-parse-query "#sh")))
                  (equal '(:files "tier1") (multiple-value-list (meta-run-parse-query "@tier1")))
                  (equal '(:nyxt "lisp") (multiple-value-list (meta-run-parse-query "%lisp")))
                  (equal '(:docs "theme") (multiple-value-list (meta-run-parse-query "?theme")))))

           ;; Dynamic chips include custom categories and prefixless custom category works via set/cycle
           (run-check "Dynamic category chips include custom categories and prefixless category filters cleanly"
             (let ((chip-cats (mapcar #'generix.palette::chip-category (generix.palette::%meta-run-chips app))))
               (meta-run-set-category app :notes-custom)
               (let ((cat-after (meta-run-category app))
                     (labels-after (mapcar #'palette-item-label (meta-run-results app))))
                 (meta-run-cycle-category app)
                 (let ((cycled-cat (meta-run-category app)))
                   (meta-run-set-category app :all)
                   (and (member :music chip-cats)
                        (member :notes-custom chip-cats)
                        (eq :notes-custom cat-after)
                        (equal '("Scratch Idea") labels-after)
                        (not (eq :notes-custom cycled-cat))
                        (eq :all (meta-run-category app)))))))

           ;; Redefinition replaces in-place cleanly
           (define-meta-run-provider :test-tie-z
             :category :music :category-label "Tunes" :prefix #\~ :badge "[TUNE]" :priority 55
             :collector (lambda (eng &key editor-app)
                          (declare (ignore eng editor-app))
                          (list (make-instance 'palette-item :kind :track :label "Redefined Tune" :detail "V2")))
             :documentation "Redefined provider Z.")
           (meta-run-refresh-candidates app nil :query "~redefined tune")
           (run-check "Provider redefinition updates descriptor, label, and candidate badges without duplicates"
             (and (= 1 (count :test-tie-z (list-meta-run-providers) :key #'meta-run-provider-id))
                  (equal "Tunes" (second (assoc :music (meta-run-categories))))
                  (equal '("Redefined Tune") (mapcar #'palette-item-label (meta-run-results app)))
                  (string= "[TUNE]" (palette-item-badge (first (meta-run-results app))))))

           ;; Removal cleans up registry, categories, and live app chips
           (dolist (id '(:test-boom :test-tie-a :test-tie-z :test-prefixless :test-hijack))
             (remove-meta-run-provider id))
           (meta-run-refresh-candidates app nil :query "")
           (run-check "Removing custom providers restores exact 7 built-in chips and category list"
             (and (null (find-meta-run-provider :test-tie-z))
                  (= 7 (length (meta-run-categories)))
                  (= 7 (length (generix.palette::%meta-run-chips app)))
                  (equal '(:all :apps :cmds :wins :files :nyxt :docs)
                         (mapcar #'first (meta-run-categories)))
                  (equal '(:all "~bach") (multiple-value-list (meta-run-parse-query "~bach"))))))
      ;; Cleanup even on test failure
      (dolist (id '(:test-boom :test-tie-a :test-tie-z :test-prefixless :test-hijack))
        (remove-meta-run-provider id)))))

(defun test-plugin-lifecycle ()
  (with-temp-dir (dir "ergonomics-p1-plugins")
    (let* ((km (find-keymap :global-wm))
           (orig-p-cmd nil)
           (orig-p-arg nil)
           (orig-p-found nil))
      (multiple-value-setq (orig-p-cmd orig-p-arg orig-p-found)
        (lookup-key km #x40 (char-code #\p)))
      (run-check "Baseline :global-wm Super+p binding exists before plugin tests"
        (and km orig-p-found orig-p-cmd))

      (unwind-protect
           (progn
             ;; 1. Imperative plugin registering :command, :meta-run-provider, :keybind (new + override), :application
             (setf *plugin-cmd-calls* nil)
             (define-generix-plugin :p1-imperative
               :version "1.0" :author "Test"
               :on-load (lambda ()
                          (define-command p1-imp-cmd ((obj presentation-object))
                              (:keybinding "Super+F12")
                            "Test imperative plugin command."
                            (push (list :imp-v1 obj) *plugin-cmd-calls*)
                            :imp-v1)
                          (define-meta-run-provider :p1-imp-prov
                            :category :p1-cat :category-label "P1" :prefix #\$ :badge "[P1]" :priority 85
                            :collector (lambda (eng &key editor-app)
                                         (declare (ignore eng editor-app))
                                         (list (make-instance 'palette-item :kind :p1 :label "P1 Item")))
                            :documentation "Imperative plugin provider.")
                          (bind-key :global-wm #x40 #xFFC9 'p1-imp-cmd :new-arg)
                          (bind-key :global-wm #x40 #\p 'p1-imp-cmd :override-arg)
                          (define-application p1-imp-app (:title "P1 Imperative App" :default-activity :dev)
                            "Test imperative plugin app."
                            (make-instance 'meta-run-app))))

             (run-check "Imperative plugin registers command, provider, new+overridden keybinds, and application"
               (and (eq :loaded (plugin-status (find-generix-plugin :p1-imperative)))
                    (find-command 'p1-imp-cmd)
                    (eq :imp-v1 (invoke-command 'p1-imp-cmd :x))
                    (find-meta-run-provider :p1-imp-prov)
                    (assoc :p1-cat (meta-run-categories))
                    (find-application 'p1-imp-app)
                    (equal '(p1-imp-cmd :new-arg t)
                           (multiple-value-list (lookup-key :global-wm #x40 #xFFC9)))
                    (equal '(p1-imp-cmd :override-arg t)
                           (multiple-value-list (lookup-key :global-wm #x40 (char-code #\p))))))

             ;; Reload imperative plugin with new versions
             (define-generix-plugin :p1-imperative
               :version "2.0" :author "Test"
               :on-load (lambda ()
                          (define-command p1-imp-cmd ((obj presentation-object))
                              (:keybinding "Super+F12")
                            "Test imperative plugin command v2."
                            (push (list :imp-v2 obj) *plugin-cmd-calls*)
                            :imp-v2)
                          (define-meta-run-provider :p1-imp-prov
                            :category :p1-cat :category-label "P1" :prefix #\$ :badge "[P1V2]" :priority 85
                            :collector (lambda (eng &key editor-app)
                                         (declare (ignore eng editor-app))
                                         (list (make-instance 'palette-item :kind :p1 :label "P1 Item V2")))
                            :documentation "Imperative plugin provider v2.")
                          (bind-key :global-wm #x40 #xFFC9 'p1-imp-cmd :v2-arg)
                          (bind-key :global-wm #x40 #\p 'p1-imp-cmd :override-v2)
                          (define-application p1-imp-app (:title "P1 App V2" :default-activity :dev)
                            "Test imperative plugin app v2."
                            (make-instance 'meta-run-app))))

             (run-check "Hot-reloading plugin updates all 4 contribution kinds cleanly"
               (and (eq :loaded (plugin-status (find-generix-plugin :p1-imperative)))
                    (eq :imp-v2 (invoke-command 'p1-imp-cmd :y))
                    (string= "[P1V2]" (meta-run-provider-badge (find-meta-run-provider :p1-imp-prov)))
                    (string= "P1 App V2" (application-title (find-application 'p1-imp-app)))
                    (equal '(p1-imp-cmd :v2-arg t)
                           (multiple-value-list (lookup-key :global-wm #x40 #xFFC9)))
                    (equal '(p1-imp-cmd :override-v2 t)
                           (multiple-value-list (lookup-key :global-wm #x40 (char-code #\p))))))

             ;; Unload imperative plugin -> zero stale entries AND core Super+p restored!
             (unload-generix-plugin :p1-imperative)
             (run-check "Unloading plugin removes all 4 kinds cleanly and restores overridden core keybind"
               (and (null (find-generix-plugin :p1-imperative))
                    (null (find-command 'p1-imp-cmd))
                    (null (find-meta-run-provider :p1-imp-prov))
                    (null (assoc :p1-cat (meta-run-categories)))
                    (null (find-application 'p1-imp-app))
                    (equal '(nil nil nil)
                           (multiple-value-list (lookup-key :global-wm #x40 #xFFC9)))
                    (equal (list orig-p-cmd orig-p-arg t)
                           (multiple-value-list (lookup-key :global-wm #x40 (char-code #\p))))))

             ;; 2. Declarative specs for :commands, :meta-run-providers, :keybinds, :applications
             (define-generix-plugin :p1-declarative
               :version "1.0"
               :commands `((p1-decl-cmd :function ,(lambda (obj) (list :decl-v1 obj))
                                        :args ((obj presentation-object))
                                        :documentation "Declarative command."))
               :meta-run-providers `((:p1-decl-prov :category :decl-cat :category-label "Decl"
                                      :prefix #\& :badge "[DCL]" :priority 88
                                      :collector ,(lambda (eng &key editor-app)
                                                    (declare (ignore eng editor-app))
                                                    (list (make-instance 'palette-item :kind :dcl :label "Decl Row")))
                                      :documentation "Declarative provider."))
               :keybinds `((:global-wm #x40 #xFFC8 p1-decl-cmd :f11)
                           (:keymap :global-wm :mods #x40 :keysym #\p :command p1-decl-cmd :arg :plist-override))
               :applications `((p1-decl-app :title "Decl App" :documentation "Declarative app."
                                            :constructor ,(lambda () (make-instance 'meta-run-app)))))

             (run-check "Declarative plugin specs install command, provider, keybinds (positional + plist), and app"
               (and (eq :loaded (plugin-status (find-generix-plugin :p1-declarative)))
                    (equal '(:decl-v1 42) (invoke-command 'p1-decl-cmd 42))
                    (find-meta-run-provider :p1-decl-prov)
                    (equal '(:decl-cat "row") (multiple-value-list (meta-run-parse-query "&row")))
                    (find-application 'p1-decl-app)
                    (equal '(p1-decl-cmd :f11 t)
                           (multiple-value-list (lookup-key :global-wm #x40 #xFFC8)))
                    (equal '(p1-decl-cmd :plist-override t)
                           (multiple-value-list (lookup-key :global-wm #x40 (char-code #\p))))))

             ;; External rebind protection: if another caller rebinds Super+F11, unloading plugin leaves it alone
             (bind-key :global-wm #x40 #xFFC8 'open-meta-run :external)
             (unload-generix-plugin :p1-declarative)
             (run-check "Declarative plugin unload cleans owned entries, restores core keybind, and respects external rebinds"
               (and (null (find-command 'p1-decl-cmd))
                    (null (find-meta-run-provider :p1-decl-prov))
                    (null (find-application 'p1-decl-app))
                    (equal (list orig-p-cmd orig-p-arg t)
                           (multiple-value-list (lookup-key :global-wm #x40 (char-code #\p))))
                    (equal '(open-meta-run :external t)
                           (multiple-value-list (lookup-key :global-wm #x40 #xFFC8)))))
             (unbind-key :global-wm #x40 #xFFC8)

             ;; 3. Failed-load rollback (in-memory on-load failure)
             (define-generix-plugin :p1-rollback
               :on-load (lambda ()
                          (define-command p1-bad-cmd ((x presentation-object)) () "Should roll back." x)
                          (define-meta-run-provider :p1-bad-prov
                            :category :bad-cat :prefix #\^ :badge "[BAD]" :priority 99
                            :collector (lambda (eng &key editor-app)
                                         (declare (ignore eng editor-app)) nil)
                            :documentation "Should roll back.")
                          (bind-key :global-wm #x40 #xFFC7 'p1-bad-cmd)
                          (bind-key :global-wm #x40 #\p 'p1-bad-cmd)
                          (define-application p1-bad-app (:title "Bad App") "Should roll back."
                            (make-instance 'meta-run-app))
                          (error "simulated init failure")))

             (run-check "Failed plugin on-load rolls back command, provider, keybinds (incl. core restore), and app"
               (let ((p (find-generix-plugin :p1-rollback)))
                 (and p (eq :failed (plugin-status p))
                      (search "simulated init failure" (plugin-error p))
                      (null (find-command 'p1-bad-cmd))
                      (null (find-meta-run-provider :p1-bad-prov))
                      (null (assoc :bad-cat (meta-run-categories)))
                      (null (find-application 'p1-bad-app))
                      (equal '(nil nil nil)
                             (multiple-value-list (lookup-key :global-wm #x40 #xFFC7)))
                      (equal (list orig-p-cmd orig-p-arg t)
                             (multiple-value-list (lookup-key :global-wm #x40 (char-code #\p)))))))

             ;; 4. Failed file load rollback (top-level registrations before error)
             (let ((bad-file (fixture-file dir "bad-p1-file.lisp"
                               "(in-package :generix.ergonomics-phase1-tests)
                                (define-command p1-file-cmd ((x presentation-object)) () \"File cmd\" x)
                                (define-meta-run-provider :p1-file-prov
                                  :category :file-bad-cat :prefix #\\* :collector (lambda (e &key editor-app) (declare (ignore e editor-app)) nil)
                                  :documentation \"File prov\")
                                (bind-key :global-wm #x40 #xFFC6 'p1-file-cmd)
                                (bind-key :global-wm #x40 #\\p 'p1-file-cmd)
                                (define-application p1-file-app (:title \"File App\") \"File app\" (make-instance 'meta-run-app))
                                (error \"top-level file crash\")")))
               (let ((res (load-generix-plugin-file bad-file)))
                 (run-check "Failed plugin file load rolls back top-level command, provider, keybinds, and app"
                   (and (eq :failed (plugin-status res))
                        (search "top-level file crash" (plugin-error res))
                        (null (find-command 'p1-file-cmd))
                        (null (find-meta-run-provider :p1-file-prov))
                        (null (find-application 'p1-file-app))
                        (equal '(nil nil nil)
                               (multiple-value-list (lookup-key :global-wm #x40 #xFFC6)))
                        (equal (list orig-p-cmd orig-p-arg t)
                               (multiple-value-list (lookup-key :global-wm #x40 (char-code #\p)))))))))
        ;; Restore clean state
        (dolist (p (list-generix-plugins))
          (unload-generix-plugin (plugin-name p)))
        (unbind-key :global-wm #x40 #xFFC9)
        (unbind-key :global-wm #x40 #xFFC8)
        (unbind-key :global-wm #x40 #xFFC7)
        (unbind-key :global-wm #x40 #xFFC6)
        (when orig-p-found
          (bind-key :global-wm #x40 (char-code #\p) orig-p-cmd orig-p-arg))))))

(defun test-docstrings ()
  (let* ((p1-symbols '(*meta-run-providers* meta-run-provider
                       meta-run-provider-id meta-run-provider-category
                       meta-run-provider-category-label meta-run-provider-prefix
                       meta-run-provider-badge meta-run-provider-priority
                       meta-run-provider-collector meta-run-provider-documentation
                       meta-run-provider-source-location meta-run-provider-last-error
                       register-meta-run-provider define-meta-run-provider
                       remove-meta-run-provider find-meta-run-provider list-meta-run-providers
                       meta-run-categories
                       palette-item-provider-id palette-item-category palette-item-badge))
         (proto-missing (wb:audit-exported-docstrings '(:generix.protocol)))
         (pal-missing (wb:audit-exported-docstrings '(:generix.palette)))
         (plug-missing (wb:audit-exported-docstrings '(:generix.plugins)))
         (p1-missing (remove-if-not (lambda (row) (member (second row) p1-symbols))
                                    (append proto-missing pal-missing))))
    (when p1-missing
      (format t "~&Missing Phase 1 docstrings: ~S~%" p1-missing))
    (when plug-missing
      (format t "~&Missing :generix.plugins docstrings: ~S~%" plug-missing))
    (run-check "All Phase 1 exported symbols and all :generix.plugins exports pass audit-exported-docstrings"
      (and (null p1-missing) (null plug-missing)))))

(defun test-compositor-compat-and-idle ()
  (let* ((s (make-workspace-session :library "build/libhal_wlroots.so"
                                    :nested-p nil :headless-p t
                                    :width 1280 :height 720 :refresh-hz 60
                                    :launch-listener-p nil :launch-inspector-p nil))
         (eng (session-engine s))
         (orig-theme (theme-name (active-theme))))
    (unwind-protect
         (progn
           (pump s 4)
           ;; Launch a window and park a second window in Shadow Realm
           (let* ((swin (launch-application 'generix.shell:lisp-shell eng))
                  (pwin (launch-application 'generix.settings:wm-settings eng)))
             (push swin (session-native-windows s))
             (push pwin (session-native-windows s))
             (setf (surface-entry-app-id (window-entry pwin)) "silverbullet"
                   (surface-entry-title (window-entry pwin)) "SilverBullet Notes")
             (engine-park-window eng (surface-entry-id (window-entry pwin)))
             (invoke-command 'focus-window (window-entry swin))
             (pump s 3)

             ;; Register a custom provider while Meta-Run runs in real compositor
             (define-meta-run-provider :p1-live-custom
               :category :hosts :category-label "Hosts" :prefix #\$ :badge "[HOST]" :priority 75
               :collector (lambda (e &key editor-app)
                            (declare (ignore e editor-app))
                            (list (make-instance 'palette-item
                                                 :kind :host :label "chungus2" :detail "192.168.1.104")))
               :documentation "Live compositor test provider.")

             ;; Switch to Litho theme to verify Target Lighting + context ranking
             (set-active-theme :litho-charcoal)
             (pump s 2)

             (let* ((mr-win (meta-run-open-with-prefix "" s))
                    (mr-app (and mr-win (native-window-app mr-win))))
               (pump s 3)
               (run-check "Meta-Run opens with built-in + custom provider, captures window context, and shows custom chip"
                 (and mr-win mr-app
                      (eq 'desktop-window (meta-run-context-ptype mr-app))
                      (= 8 (length (generix.palette::%meta-run-chips mr-app)))
                      (find "chungus2" (generix.palette::%meta-run-all-items mr-app)
                            :key #'palette-item-label :test #'string=)))

               ;; #shadow realm parked window works via migrated :windows provider
               (generix.palette::edit-query mr-app "#silverbullet")
               (pump s 2)
               (run-check "Shadow Realm parked window still surfaces under # Wins"
                 (let ((top (first (meta-run-results mr-app))))
                   (and top
                        (generix.palette::parked-window-candidate-p top)
                        (search "Shadow Realm" (palette-item-detail top)))))

               ;; >close-window triggers Litho Target Lighting on the live shell window
               (generix.palette::edit-query mr-app ">close-window")
               (pump s 2)
               (run-check "Litho Target Lighting still illuminates live windows for typed commands"
                 (and (eq 'desktop-window (meta-run-target-ptype mr-app))
                      (plusp (meta-run-lit-target-count mr-app))))

               ;; Custom $ prefix filters strictly to :hosts
               (generix.palette::edit-query mr-app "$chungus")
               (pump s 2)
               (run-check "Custom $ prefix filters to custom provider items with [HOST] badge"
                 (and (eq :hosts (meta-run-category mr-app))
                      (equal '("chungus2") (mapcar #'palette-item-label (meta-run-results mr-app)))
                      (string= "[HOST]" (palette-item-badge (first (meta-run-results mr-app))))))

               ;; 0 B steady-state idle gate WITH Meta-Run open and custom provider registered!
               (generix.notifications:dismiss-notification :all)
               (dotimes (i 64) (session-step s :timeout-ms 0))
               (sb-ext:gc :full t)
               (let ((before (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096) (session-step s :timeout-ms 0))
                 (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                   (format t "~&  4096 idle ticks (Meta-Run open + custom provider): ~D B~%" bytes)
                   (run-check "0 B steady-state idle allocation across 4,096 ticks with Meta-Run open"
                     (zerop bytes))))

               ;; Dismiss Meta-Run and re-check 0 B idle allocation
               (meta-run-close-if-open mr-app)
               (pump s 3)
               (generix.notifications:dismiss-notification :all)
               (dotimes (i 64) (session-step s :timeout-ms 0))
               (sb-ext:gc :full t)
               (let ((before (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096) (session-step s :timeout-ms 0))
                 (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                   (format t "~&  4096 idle ticks (Meta-Run closed): ~D B~%" bytes)
                   (run-check "0 B steady-state idle allocation across 4,096 ticks after Meta-Run close"
                     (zerop bytes)))))))
      (remove-meta-run-provider :p1-live-custom)
      (set-active-theme orig-theme)
      (destroy-desktop-session s))))

(with-checks ("Generix Ergonomics Wave — Phase 1")
  (test-provider-protocol)
  (test-plugin-lifecycle)
  (test-docstrings)
  (test-compositor-compat-and-idle))
(format t "~&Ergonomics Phase 1 checks passed.~%")
