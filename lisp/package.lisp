(defpackage #:lisp-de.protocol
  (:use #:cl)
  (:export
   ;; Registry descriptors
   #:protocol-descriptor
   #:protocol-name
   #:protocol-documentation
   #:protocol-operations
   #:protocol-source-location
   #:command-descriptor
   #:command-name
   #:command-documentation
   #:command-arg-specs
   #:command-keybinding-hint
   #:command-function
   #:command-source-location
   #:presentation-type-descriptor
   #:presentation-type-name
   #:presentation-type-supertype
   #:presentation-type-documentation
   #:presentation-type-source-location
   #:setting-descriptor
   #:setting-name
   #:setting-value-type
   #:setting-default-value
   #:setting-documentation
   #:setting-modified-by
   #:setting-source-location
   ;; Self-registering defining macros
   #:define-protocol
   #:define-command
   #:define-presentation-type
   #:define-setting
   ;; Base presentation types
   #:presentation-object
   #:desktop-window
   #:desktop-output
   #:desktop-setting
   #:desktop-protocol
   #:desktop-command
   #:worker-handle
   #:worker-result
   ;; Live discovery & introspection
   #:find-protocol
   #:list-protocols
   #:find-command
   #:list-commands
   #:find-presentation-type
   #:list-presentation-types
   #:find-setting
   #:list-settings
   #:setting-value
   #:register-setting-observer
   #:presentation-subtypep
   #:find-commands-for-type
   #:invoke-command
   #:protocol-compliance-report))

(defpackage #:lisp-de.isolation
  (:use #:cl)
  (:export
   #:guarded-hook
   #:make-guarded-hook
   #:guarded-hook-name
   #:guarded-hook-active-fn
   #:guarded-hook-fallback-fn
   #:guarded-hook-last-good-fn
   #:guarded-hook-fault-count
   #:guarded-hook-tripped-p
   #:guarded-hook-last-condition
   #:guarded-hook-last-condition-type
   #:guarded-hook-last-condition-message
   #:guarded-hook-max-budget-ns
   #:update-guarded-hook
   #:reset-guarded-hook
   #:invoke-guarded-hook-2
   #:*fault-observer*))

(defpackage #:lisp-de.hal
  (:use #:cl #:lisp-de.protocol)
  (:export
   ;; Constants
   #:+hal-abi-version+
   #:+hal-magic+
   #:+hal-handle-null+
   #:+hal-event-ring-capacity+
   #:+hal-event-ring-mask+
   #:+hal-ev-none+
   #:+hal-ev-output-added+
   #:+hal-ev-output-changed+
   #:+hal-ev-output-removed+
   #:+hal-ev-frame-tick+
   #:+hal-ev-key+
   #:+hal-ev-pointer-motion+
   #:+hal-ev-pointer-button+
   #:+hal-ev-pointer-axis+
   #:+hal-ev-surface-map+
   #:+hal-ev-surface-unmap+
   #:+hal-ev-surface-commit+
   #:+hal-ev-surface-meta+
   #:+hal-ev-surface-request+
   #:+hal-ev-emergency-reset+
   #:+hal-key-released+
   #:+hal-key-pressed+
   #:+hal-key-repeat+
   #:+hal-op-clear+
   #:+hal-op-push-clip+
   #:+hal-op-pop-clip+
   #:+hal-op-rect+
   #:+hal-op-textured-quad+
   #:+hal-op-glyph-run+
   #:+hal-op-foreign-surface+
   #:+hal-grab-none+
   #:+hal-grab-keyboard+
   #:+hal-grab-pointer+
   ;; Display backend protocol
   #:display-backend
   #:backend-start
   #:backend-stop
   #:backend-wait-events
   #:backend-drain-events
   #:backend-begin-frame
   #:backend-commit-frame
   #:backend-configure-surface
   #:backend-focus-surface
   #:backend-close-surface
   #:backend-create-texture
   #:backend-upload-texture
   #:backend-destroy-texture
   #:backend-display-name
   #:backend-capture-rgba
   #:backend-set-emergency-chord
   #:backend-set-input-grab
   ;; C11 HAL adapter
   #:c-hal-backend
   #:load-hal-library
   #:make-c-hal-backend
   #:destroy-c-hal-backend
   #:c-hal-backend-ctx
   #:c-hal-backend-layout
   #:verify-hal-abi
   ;; Zero-cons event & draw-op helpers
   #:event-kind
   #:event-flags
   #:event-time-ns
   #:event-target
   #:event-output-width
   #:event-output-height
   #:event-output-refresh-mhz
   #:event-frame-seq
   #:event-key-keycode
   #:event-key-keysym
   #:event-key-modifiers
   #:event-key-state
   #:event-pointer-dx
   #:event-pointer-dy
   #:event-pointer-abs-x
   #:event-pointer-abs-y
   #:event-pointer-button
   #:event-pointer-button-state
   #:event-pointer-button-modifiers
   #:event-surface-map-init-w
   #:event-surface-map-init-h
   #:event-surface-map-app-id-off
   #:event-surface-map-app-id-len
   #:event-surface-map-title-off
   #:event-surface-map-title-len
   #:event-surface-meta-title-off
   #:event-surface-meta-title-len
   #:event-surface-meta-app-id-off
   #:event-surface-meta-app-id-len
   #:ring-decode-utf8
   #:frame-buffer-op-count
   #:frame-buffer-emit-clear
   #:frame-buffer-emit-rect
   #:frame-buffer-emit-textured-quad
   #:frame-buffer-emit-foreign-surface
   ;; Mock injection helpers for testing
   #:hal-mock-inject-surface-map
   #:hal-mock-inject-key
   #:hal-mock-get-scanout-count
   #:hal-mock-get-last-op-count
   #:hal-inject-pointer-motion
   #:hal-inject-pointer-button
   #:hal-inject-key))

(defpackage #:lisp-de.tier1
  (:use #:cl #:lisp-de.protocol #:lisp-de.isolation #:lisp-de.hal)
  (:export
   #:surface-entry
   #:surface-entry-id
   #:surface-entry-x
   #:surface-entry-y
   #:surface-entry-width
   #:surface-entry-height
   #:surface-entry-active-p
   #:surface-entry-app-id
   #:surface-entry-title
   #:tier1-engine
   #:make-tier1-engine
   #:destroy-tier1-engine
   #:engine-backend
   #:engine-arena
   #:engine-layout-hook
   #:engine-frame-count
   #:engine-last-gc-bytes
   #:engine-last-arena-bytes
   #:engine-emergency-triggered-p
   #:engine-output-id
   #:engine-output-width
   #:engine-output-height
   #:engine-surface-count
   #:engine-surface-at
   #:engine-list-active-surfaces
   #:engine-surface-at-point
   #:engine-overlay-texture
   #:engine-overlay-rect
   #:engine-highlighted-surface-id
   #:engine-focused-surface-id
   #:engine-layout-mode
   #:engine-window-gap
   #:engine-set-window-gap
   #:engine-pointer-x
   #:engine-pointer-y
   #:engine-input-callback
   #:engine-set-layout-mode
   #:engine-tick
   #:default-tiled-layout
   #:master-stack-layout))

(defpackage #:lisp-de.worker
  (:use #:cl #:lisp-de.protocol)
  (:export
   #:sbcl-worker
   #:worker-id
   #:worker-name
   #:worker-pid
   #:worker-status
   #:worker-memory-mb
   #:worker-job-count
   #:worker-last-result
   #:worker-eval-result
   #:worker-eval-result-worker-name
   #:worker-eval-result-expr
   #:worker-eval-result-ok-p
   #:worker-eval-result-value-str
   #:worker-eval-result-elapsed-ms
   #:spawn-worker
   #:worker-eval-async
   #:worker-poll-result
   #:worker-eval-sync
   #:kill-worker
   #:destroy-worker
   #:list-workers
   #:*workers*))

(defpackage #:lisp-de.overlay
  (:use #:cl #:lisp-de.protocol #:lisp-de.isolation #:lisp-de.hal
        #:lisp-de.tier1 #:lisp-de.worker)
  (:export
   #:load-font-library
   #:ensure-fonts-loaded
   #:rgba-canvas
   #:make-rgba-canvas
   #:destroy-rgba-canvas
   #:canvas-width
   #:canvas-height
   #:canvas-sap
   #:canvas-clear
   #:canvas-fill-rect
   #:canvas-stroke-rect
   #:canvas-draw-text
   #:presentation-box
   #:presentation-box-x
   #:presentation-box-y
   #:presentation-box-w
   #:presentation-box-h
   #:presentation-box-object
   #:presentation-box-ptype
   #:presentation-box-label
   #:listener-entry
   #:listener-entry-input
   #:listener-entry-output-label
   #:listener-entry-objects
   #:listener-entry-error-p
   #:hud-state
   #:make-hud-state
   #:hud-hit-boxes
   #:hud-hovered-box
   #:hud-inspected-object
   #:hud-inspected-type
   #:hud-right-tab
   #:hud-probe-mode-p
   #:hud-listener-focused-p
   #:hud-input-buffer
   #:hud-history
   #:hud-last-action
   #:hud-dirty-p
   #:hud-draw-cursor-p
   #:hud-hit-test
   #:hud-handle-pointer-motion
   #:hud-handle-click
   #:hud-find-box-for-object
   #:hud-find-box-by-label
   #:hud-push-history
   #:hud-splice-presentation
   #:render-genera-hud))

(defpackage #:lisp-de.session
  (:use #:cl #:lisp-de.protocol #:lisp-de.isolation #:lisp-de.hal
        #:lisp-de.tier1 #:lisp-de.worker #:lisp-de.overlay)
  (:export
   #:*active-session*
   #:desktop-session
   #:session-backend
   #:session-engine
   #:session-hud
   #:session-canvas
   #:session-running-p
   #:make-desktop-session
   #:destroy-desktop-session
   #:session-step
   #:session-sync-hud
   #:session-eval-listener-input
   #:session-start-repl-server
   #:run-nested-session
   #:run-standalone-session
   #:focus-window
   #:close-window
   #:inspect-anything
   #:switch-layout-mode
   #:reset-layout-hook
   #:toggle-probe-mode))

(defpackage #:lisp-de-user
  (:use #:cl #:lisp-de.protocol)
  (:documentation "Curated high-level Common Lisp surface for interactive desktop users."))
