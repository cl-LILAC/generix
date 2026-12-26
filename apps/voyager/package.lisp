;;;; Generix Voyager — Native Lisp-driven WPE WebKit 2.54+ browser.
;;;; Zero HAL/kernel entanglement: communicates with the standalone out-of-process
;;;; voyager-wpe daemon via engine-agnostic VYGR v1 S-expr RPC and composites
;;;; active viewports via Tier 1's generic embedded HAL_OP_FOREIGN_SURFACE slot.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  (require :sb-posix))

(defpackage #:generix.voyager
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:sock #:sb-bsd-sockets)
                    (#:hal #:generix.hal)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:wm #:generix.tier1)
                    (#:shelf #:generix.shelf)
                    (#:pal #:generix.palette)
                    (#:json #:generix.json)
                    (#:notify #:generix.notifications))
  (:export
   ;; Configuration & profiles
   #:*voyager-state-dir*
   #:*voyager-daemon-binary*
   #:*voyager-search-engine-url*
   #:*voyager-leader-key*
   #:*voyager-profile-mode*
   #:*voyager-site-rules*
   #:*before-navigate-hooks*
   #:*after-load-hooks*
   #:*download-policy-fn*
   #:*popup-policy-fn*
   #:*script-dialog-handler*
   #:*file-chooser-handler*
   #:*voyager-tls-pins*
   #:voyager-reform-profile-p
   ;; Policy & URL handling
   #:web-policy
   #:make-web-policy
   #:web-policy-js-p
   #:web-policy-images-p
   #:web-policy-autoplay-p
   #:web-policy-webfonts-p
   #:web-policy-keep-alive-p
   #:web-policy-user-agent
   #:web-policy-rewrite-url
   #:define-site-rule
   #:remove-site-rule
   #:resolve-site-policy
   #:voyager-resolve-input-url
   #:voyager-url-host
   #:voyager-default-content-filter-json
   #:voyager-save-policy-overrides
   #:voyager-load-policy-overrides
   ;; CLOS browser model
   #:web-engine
   #:web-engine-connected-p
   #:web-engine-mode
   #:web-engine-version
   #:web-engine-surface-token
   #:web-engine-mock-p
   #:web-profile
   #:web-profile-id
   #:web-profile-ephemeral-p
   #:web-tab-group
   #:web-tab-group-id
   #:web-tab-group-name
   #:web-tab-group-color-role
   #:web-tab-group-collapsed-p
   #:web-tab-group-closed-p
   #:web-tab-group-tabs
   #:web-tab
   #:web-tab-id
   #:web-tab-group-ref
   #:web-tab-profile
   #:web-tab-url
   #:web-tab-title
   #:web-tab-loading-p
   #:web-tab-progress
   #:web-tab-can-back-p
   #:web-tab-can-fwd-p
   #:web-tab-audible-p
   #:web-tab-muted-p
   #:web-tab-zoom
   #:web-tab-scroll-y
   #:web-tab-js-enabled-p
   #:web-tab-keep-alive-p
   #:web-tab-lifecycle
   #:web-tab-surface-tag
   #:web-tab-surface-id
   #:web-tab-last-active-ms
   #:web-tab-hover-url
   #:web-tab-tls-error
   #:web-tab-load-error
   #:web-tab-find-count
   #:web-tab-pending-dialog
   #:web-tab-pending-file-chooser
   #:web-download
   #:web-download-id
   #:web-download-url
   #:web-download-filename
   #:web-download-dest
   #:web-download-progress
   #:web-download-state
   #:web-bookmark
   #:web-bookmark-url
   #:web-bookmark-title
   #:web-bookmark-group
   #:web-history-entry
   #:web-history-url
   #:web-history-title
   ;; Session store, tab groups & LRU hibernation
   #:*voyager-groups*
   #:*voyager-bookmarks*
   #:*voyager-history*
   #:*voyager-downloads*
   #:*voyager-closed-tabs*
   #:*voyager-windows*
   #:voyager-all-tabs
   #:voyager-find-tab
   #:voyager-find-group
   #:voyager-open-groups
   #:voyager-closed-groups
   #:voyager-create-group
   #:voyager-rename-group
   #:voyager-toggle-group-collapsed
   #:voyager-close-group
   #:voyager-reopen-group
   #:voyager-delete-group
   #:voyager-move-tab-to-group
   #:voyager-save-session
   #:voyager-load-session
   #:voyager-save-bookmarks
   #:voyager-load-bookmarks
   #:voyager-add-bookmark
   #:voyager-load-tls-pins
   #:voyager-save-tls-pins
   #:voyager-trust-tls-pin
   #:voyager-revoke-tls-pin
   #:voyager-enforce-live-tab-budget
   ;; Engine transport (VYGR v1)
   #:*voyager-engine*
   #:*voyager-last-engine-error*
   #:*voyager-force-shm-p*
   #:*voyager-reform-fast-env*
   #:voyager-prefer-shm-p
   #:voyager-start-engine
   #:voyager-stop-engine
   #:voyager-poll-engine
   #:voyager-send-command
   #:voyager-make-mock-engine
   ;; Browser actions & REPL API
   #:voyager-app
   #:voyager-active-window
   #:voyager-active-tab
   #:open-voyager
   #:voyager-open-window
   #:voyager-open-url
   #:web-open
   #:web-navigate
   #:web-reload
   #:web-stop
   #:web-back
   #:web-forward
   #:web-close-tab
   #:web-reopen-closed-tab
   #:web-select-tab
   #:web-hibernate-tab
   #:web-wake-tab
   #:web-toggle-js
   #:web-toggle-zen
   #:web-toggle-rail
   #:web-detach-tab
   #:web-absorb-window
   #:web-eval-js
   #:web-find
   #:web-find-clear
   #:web-set-zoom
   #:web-zoom-in
   #:web-zoom-out
   #:web-zoom-reset
   #:web-allow-tls
   #:web-reply-script-dialog
   #:web-reply-file-chooser
   #:web-sync-scroll
   ;; GPU-UI Link Hints & Spacemacs Leader
   #:*voyager-hint-alphabet*
   #:voyager-generate-hint-labels
   #:voyager-parse-hint-targets
   #:voyager-enter-hints
   #:voyager-exit-hints
   #:voyager-leader-active-p
   #:voyager-enter-leader
   #:voyager-exit-leader
   #:voyager-leader-bindings
   ;; Desktop integrations
   #:web-read-in-folio
   #:web-clip-to-shelf
   #:web-fill-password
   #:voyager-palette-candidates
   #:voyager-register-integrations
   #:voyager-sync-theme
   #:voyager-package-version
   #:voyager-package-self-check))
