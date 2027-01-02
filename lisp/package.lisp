(defpackage #:generix.json
  (:use #:cl)
  (:export #:parse-json #:json-field #:json-records
           #:encode-json #:json-object #:json-array #:json-bool #:json-truthy-p))

(defpackage #:generix.async
  (:use #:cl)
  (:export #:run-bounded-command #:make-async-channel #:channel-post #:channel-drain #:submit-async-job
           #:desktop-only-settings))

(defpackage #:generix.protocol
  (:use #:cl)
  (:export
   #:build-finished #:desktop-event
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
   #:application-descriptor
   #:application-name
   #:application-title
   #:application-default-activity
   #:application-documentation
   #:application-constructor
   #:application-source-location
   #:keymap-descriptor
   #:keymap-name
   #:keymap-documentation
   #:keymap-bindings
   ;; Open Meta-Run provider protocol
   #:*meta-run-providers*
   #:meta-run-provider
   #:meta-run-provider-id
   #:meta-run-provider-category
   #:meta-run-provider-category-label
   #:meta-run-provider-prefix
   #:meta-run-provider-badge
   #:meta-run-provider-priority
   #:meta-run-provider-collector
   #:meta-run-provider-documentation
   #:meta-run-provider-source-location
   #:meta-run-provider-last-error
   #:register-meta-run-provider
   #:define-meta-run-provider
   #:remove-meta-run-provider
   #:find-meta-run-provider
   #:list-meta-run-providers
   ;; Self-registering defining macros
   #:define-protocol
   #:define-command
   #:define-presentation-type
   #:define-setting
   #:define-application
   #:define-keymap
   #:bind-key
   #:bind-prefix
   #:unbind-key
   #:lookup-key
   #:format-key-chord
   #:find-keymap
   #:list-keymaps
   ;; Open CLOS Presentation & Inspection generics
   #:present-object
   #:inspect-object
   ;; Base presentation types
   #:presentation-object
   #:desktop-window
   #:desktop-activity
   #:desktop-application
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
   #:find-application
   #:list-applications
   #:setting-value
   #:sensitive-setting-p
   #:setting-display-value
   #:register-setting-observer
   #:presentation-subtypep
   #:find-commands-for-type
   #:invoke-command
   #:protocol-compliance-report
   ;; Shared canonical desktop command symbols (usable across apps & session)
   #:focus-window
   #:close-window
   #:park-in-shadow-realm #:close-window-without-parking
   #:inspect-anything
   #:inspect-table
   #:eval-listener
   #:switch-layout-mode
   #:switch-activity
   #:move-window-to-activity
   #:move-focused-to-activity
   #:promote-master
   #:toggle-floating
   #:snap-window
   #:toggle-fullscreen
   #:volume-up
   #:volume-down
   #:volume-mute
   #:*media-command-fn*
   #:dispatch-media-command
   #:media-play-pause
   #:media-pause
   #:media-stop
   #:media-next
   #:media-prev
   #:*now-playing-provider*
   #:*now-playing-open-fn*
   #:lock-session
   #:unlock-session
   #:notify-user
   #:raise-window
   #:focus-next-window
   #:focus-prev-window
   #:reset-layout-hook
   #:toggle-probe-mode
   #:toggle-keymap-cheatsheet
   #:launch-docs-window
   #:open-handbook
   #:open-editor
   #:open-workbench
   #:open-side2-mission-control
   #:open-side2-cleanup
   #:detach-side2-host
   #:detach-side2-space
   #:detach-side2-tab
   #:detach-side2-agent
   #:open-shell
   #:open-palette
   #:open-launcher
   #:open-listener
   #:open-inspector
   #:open-settings
   #:edit-source
   #:spawn-terminal
   #:quit-session
   #:screenshot-region-overlay
   #:screenshot-active-window
   #:screenshot-full-screen
   ;; Distro-agnostic executable, terminal & browser discovery
   #:find-executable-in-path
   #:resolve-terminal-command
   #:terminal-command-argv
   #:default-browser-preference
   #:resolve-browser-command
   #:browser-command-argv
   #:*setting-change-hook*
   #:keymap-default-bindings))

(defpackage #:generix.isolation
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

(defpackage #:generix.hal
  (:use #:cl #:generix.protocol)
  (:export
   #:+hal-ev-gesture-swipe+ #:+hal-ev-gesture-pinch+ #:+hal-gesture-begin+ #:+hal-gesture-update+
   #:+hal-gesture-end+ #:hal-inject-gesture-swipe #:hal-ev-gesture-phase #:hal-ev-gesture-fingers
   #:hal-ev-gesture-cancelled #:hal-ev-gesture-dx #:hal-ev-gesture-dy #:hal-ev-gesture-scale
   #:hal-ev-gesture-rotation #:backend-set-touchpad-tap #:backend-get-touchpad-tap
   #:backend-set-xwayland-scale #:backend-get-xwayland-scale #:hal-wake
   #:+hal-hide-popups+ #:backend-probe-outputs #:backend-apply-output-config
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
   #:+hal-req-move+
   #:+hal-req-resize+
   #:+hal-req-maximize+
   #:+hal-req-fullscreen+
   #:+hal-req-close+
   #:+hal-req-activate+
   #:+hal-cursor-default+
   #:+hal-cursor-pointer+
   #:+hal-cursor-text+
   #:+hal-cursor-probe+
   #:+hal-cursor-resize+
   #:+hal-cursor-hidden+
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
   #:+hal-tex-fmt-rgba8888+
   #:+hal-tex-fmt-bgra8888-premul+
   ;; Display backend protocol
   #:display-backend
   #:backend-start
   #:backend-stop
   #:backend-wait-events #:backend-wait-io
   #:backend-drain-events
   #:backend-begin-frame
   #:backend-commit-frame
   #:backend-configure-surface
   #:backend-focus-surface #:backend-tap-navigation-key
   #:backend-close-surface
   #:backend-create-texture
   #:backend-upload-texture
   #:backend-destroy-texture
   #:backend-display-name
   #:backend-xwayland-display
   #:backend-bridge-socket
   #:backend-capture-rgba
   #:backend-set-emergency-chord
   #:backend-set-input-grab
   #:backend-commit-count
   #:backend-fbuf-off-ops
   #:backend-clipboard-set
   #:copy-clipboard-text
   #:backend-watch-external-clipboard #:backend-take-external-clipboard
   #:backend-clipboard-get
   #:backend-clipboard-set-data
   #:backend-clipboard-get-data
   #:backend-set-cursor-shape
   #:backend-set-xkb-options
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
   #:event-output-x
   #:event-output-y
   #:event-output-width
   #:event-output-height
   #:event-output-refresh-mhz
   #:event-output-scale-fp
   #:event-frame-seq
   #:event-key-keycode
   #:event-key-keysym
   #:keysym-character
   #:event-key-modifiers
   #:event-key-state
   #:event-pointer-dx
   #:event-pointer-dy
   #:event-pointer-abs-x
   #:event-pointer-abs-y
   #:event-pointer-button
   #:event-pointer-button-state
   #:event-pointer-button-modifiers
   #:event-pointer-axis-dx
   #:event-pointer-axis-dy
   #:event-pointer-axis-discrete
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
   #:event-surface-request-kind
   #:event-surface-request-edges
   #:ring-decode-utf8
   #:frame-buffer-op-count
   #:frame-buffer-emit-clear
   #:frame-buffer-emit-rect
   #:frame-buffer-emit-textured-quad
   #:frame-buffer-emit-foreign-surface
   ;; Mock & synthetic input helpers
   #:hal-mock-inject-surface-map
   #:hal-mock-inject-key
   #:hal-mock-get-scanout-count
   #:hal-mock-get-last-op-count
   #:hal-inject-pointer-motion
   #:hal-inject-pointer-button
   #:hal-inject-key))

(defpackage #:generix.tier1
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal)
  (:export
   #:normalize-layout-mode #:activity-last-focused-id #:engine-bsp-swap-windows
   #:engine-bsp-rotate-position #:engine-bsp-move-to-corner
   #:surface-client-decorated-p #:surface-shaded-p #:surface-visible-height #:bsp-layout
   #:engine-set-bsp-ratio #:surface-entry-output-id #:engine-focused-output-id
   #:engine-panel-output-id #:engine-find-output #:engine-panel-output #:engine-move-to-output
   #:engine-output-layout-override #:engine-output-layout-mode #:engine-focused-layout-mode
   #:engine-set-output-layout-mode #:engine-surface-presented-p
   #:engine-output-ready-p #:fullscreen-at-point #:activity-descriptor #:activity-name
   #:activity-layout #:engine-find-activity #:engine-create-activity #:engine-rename-activity
   #:engine-delete-activity #:*window-mapped-hook* #:engine-bsp-move-window
   #:surface-entry
   #:surface-entry-id
   #:surface-entry-kind
   #:surface-entry-texture-id
   #:surface-entry-chrome-texture-id
   #:surface-entry-chrome-canvas
   #:surface-entry-chrome-w
   #:surface-entry-chrome-h
   #:surface-entry-chrome-dirty-p
   #:surface-entry-extra-bottom-inset
   #:surface-entry-activity
   #:surface-entry-peer
   #:surface-entry-x
   #:surface-entry-y
   #:surface-entry-width
   #:surface-entry-height
   #:surface-entry-floating-p
   #:surface-entry-z-order
   #:surface-entry-float-x
   #:surface-entry-float-y
   #:surface-entry-float-width
   #:surface-entry-float-height
   #:surface-entry-active-p
   #:surface-entry-app-id
   #:surface-entry-title
   #:surface-entry-ext
   #:gpu-sub-quad
   #:make-gpu-sub-quad
   #:gpu-sub-quad-p
   #:gpu-sub-quad-owner
   #:gpu-sub-quad-texture-id
   #:gpu-sub-quad-x
   #:gpu-sub-quad-y
   #:gpu-sub-quad-w
   #:gpu-sub-quad-h
   #:gpu-sub-quad-visible-p
   #:surface-entry-gpu-quads
   #:surface-entry-upsert-gpu-quad
   #:surface-entry-remove-gpu-quad
   #:surface-entry-clear-gpu-quads
   #:surface-entry-embedded-foreign-id
   #:surface-entry-embedded-foreign-rect
   #:surface-entry-attach-foreign-surface
   #:surface-entry-detach-foreign-surface
   #:*embedded-surface-claimers*
   #:register-embedded-surface-claimer
   #:unregister-embedded-surface-claimer
   #:report-desktop-event
   #:engine-ext
   #:tier1-engine
   #:make-tier1-engine
   #:destroy-tier1-engine
   #:engine-backend
   #:engine-arena
   #:engine-layout-hook
   #:engine-frame-count
   #:engine-last-gc-bytes
   #:engine-last-arena-bytes
   #:engine-scene-dirty-p
   #:engine-mark-dirty
   #:engine-emergency-triggered-p
   #:output-entry
   #:output-entry-id
   #:output-entry-x
   #:output-entry-y
   #:output-entry-width
   #:output-entry-height
   #:output-entry-scale-fp
   #:output-entry-active-p
   #:output-entry-ext
   #:engine-output-id
   #:engine-output-width
   #:engine-output-height
   #:engine-list-outputs
   #:engine-surface-count
   #:engine-surface-at
   #:engine-list-active-surfaces
   #:engine-list-all-active-surfaces
   #:surface-parked-p #:surface-park-on-close-p
   #:surface-entry-hidden-p #:engine-set-surface-hidden
   #:engine-park-window #:engine-unpark-window
   #:engine-surface-at-point
   #:engine-register-native-window
   #:engine-unregister-window
   #:engine-active-activity
   #:engine-activities
   #:engine-set-activity
   #:engine-move-surface-to-activity
   #:engine-focus-next
   #:engine-focus-prev
   #:engine-promote-to-master
   #:engine-set-floating
   #:engine-toggle-floating
   #:engine-fullscreen-surface-id
   #:engine-set-fullscreen
   #:engine-toggle-fullscreen
   #:engine-raise-window
   #:engine-move-floating
   #:engine-resize-floating
   #:engine-top-bar-texture
   #:engine-top-bar-rect
   #:engine-backdrop-texture
   #:engine-front-panel-texture
   #:engine-front-panel-rect
   #:engine-subpanel-texture
   #:engine-subpanel-rect
   #:engine-overlay-texture
   #:engine-overlay-rect
   #:engine-toast-texture
   #:engine-toast-rect
   #:engine-lock-texture
   #:engine-locked-p
   #:engine-foreign-inset-x
   #:engine-foreign-inset-top
   #:engine-foreign-inset-bottom
   #:engine-clear-rgba
   #:engine-highlighted-surface-id
   #:engine-focused-surface-id
   #:engine-layout-mode
   #:engine-window-gap
   #:engine-set-window-gap
   #:engine-pointer-x
   #:engine-pointer-y
   #:engine-input-callback
   #:engine-set-layout-mode
   #:engine-reconfigure-surfaces
   #:engine-tick
   #:default-tiled-layout
   #:master-stack-layout
   #:monocle-layout
   #:tabbed-layout
   #:floating-layout
   #:engine-snap-window
   #:+tab-bar-height+
   #:engine-set-tab-bar-quad
   #:*floating-shadow-params-fn*))

(defpackage #:generix.worker
  (:use #:cl #:generix.protocol)
  (:export
   #:sbcl-worker
   #:worker-id
   #:worker-name
   #:worker-pid
   #:worker-status
   #:worker-mode
   #:worker-memory-mb
   #:worker-job-count
   #:worker-last-result
   #:worker-eval-result
   #:make-worker-eval-result
   #:worker-eval-result-worker-name
   #:worker-eval-result-expr
   #:worker-eval-result-ok-p
   #:worker-eval-result-value-str
   #:worker-eval-result-elapsed-ms
   #:spawn-worker
   #:worker-eval-async
   #:worker-eval-in-package-async
   #:worker-poll-result
   #:worker-eval-sync
   #:worker-eval-in-package-sync
   #:kill-worker
   #:destroy-worker
   #:list-workers
   #:*workers*))

(defpackage #:generix.canvas
  (:use #:cl)
  (:export
   #:load-font-library
   #:ensure-fonts-loaded
   #:reload-fonts
   #:active-font-paths
   #:mono-font-handle
   #:ui-font-handle
   #:*ui-font-size*
   #:set-ui-font-size
   #:font-metrics
   #:*ui-font-use-mono-p*
   #:rgba-canvas
   #:make-rgba-canvas
   #:destroy-rgba-canvas
   #:canvas-width
   #:canvas-height
   #:canvas-sap
   #:with-canvas-clip
   #:canvas-clear
   #:canvas-fill-rect
   #:canvas-stroke-rect
   #:canvas-fill-bevel-rect
   #:canvas-fill-hard-shadow
   #:canvas-fill-stipple-rect
   #:canvas-draw-groove
   #:canvas-draw-triangle
   #:canvas-draw-line
   #:canvas-fill-disc
   #:canvas-draw-scrollbar
   #:canvas-draw-sparkline
   #:canvas-draw-bar-meter
   #:canvas-draw-text
   #:canvas-blit-rgba
   #:canvas-blit-bgra-canvas
   #:measure-text
   #:canvas-scale-fp
   #:measure-text-at-scale
   #:canvas-measure-text
   #:truncate-text
   #:presentation-box
   #:make-presentation-box
   #:presentation-box-x
   #:presentation-box-y
   #:presentation-box-w
   #:presentation-box-h
   #:presentation-box-object
   #:presentation-box-ptype
   #:presentation-box-label
   #:presentation-box-action-fn
   #:listener-entry
   #:make-listener-entry
   #:listener-entry-input
   #:listener-entry-output-label
   #:listener-entry-objects
   #:listener-entry-error-p))

(defpackage #:generix.theme
  (:use #:cl #:generix.protocol #:generix.canvas)
  (:export
   ;; Protocol & generics
   #:theme-protocol
   #:theme-name
   #:theme-chrome-ramp
   #:theme-active-ramp
   #:theme-backdrop-base
   #:theme-well-base
   #:theme-backdrop-pattern
   #:theme-backdrop-contrast
   #:frame-content-geometry
   #:draw-window-frame
   #:*show-window-titlebars*
   #:*force-draw-window-titlebar*
   #:*minimal-session-p*
   #:show-window-titlebars-p
   #:set-show-window-titlebars
   #:render-backdrop-canvas
   #:describe-pointer-actions
   ;; Parametric color ramp math
   #:bevel-ramp
   #:bevel-ramp-base
   #:bevel-ramp-hi
   #:bevel-ramp-lo
   #:bevel-ramp-sel
   #:bevel-ramp-fg
   #:adjust-rgba-luma
   #:mix-rgba
   #:rgba-relative-luminance
   #:auto-contrast-fg
   #:compute-bevel-ramp
   #:theme-semantic-fg
   #:theme-ansi-palette
   #:theme-paint-bevel
   ;; Motif theme CLOS class & accessors
   #:motif-theme
   #:theme-documentation
   #:theme-active-base
   #:theme-chrome-base
   #:theme-frame-border-w
   #:theme-titlebar-h
   #:theme-well-light-p
   #:theme-chrome-light-p
   #:theme-well-fg
   #:theme-well-dim-bg
   #:theme-gutter-bg
   #:theme-cur-line-bg
   #:theme-muted-fg
   #:theme-syn-def
   #:theme-syn-kw
   #:theme-syn-str
   #:theme-syn-com
   #:theme-syn-num
   #:theme-search-bg
   #:theme-search-border
   #:theme-ok-fg
   #:theme-warn-fg
   #:theme-err-fg
   #:theme-chrome-muted-fg
   #:theme-chrome-ok-fg
   #:theme-chrome-warn-fg
   #:theme-chrome-err-fg
   #:theme-chrome-accent-fg
   #:theme-ok-bg
   #:theme-warn-bg
   #:theme-err-bg
   #:theme-diff-add-bg
   #:theme-diff-add-fg
   #:theme-diff-add-word-bg
   #:theme-diff-del-bg
   #:theme-diff-del-fg
   #:theme-diff-del-word-bg
   #:theme-diff-hunk-bg
   #:theme-diff-hunk-fg
   #:theme-hairline
   ;; Chroma Lithograph theme CLOS class, tokens & presentation accents
   #:litho-theme
   #:litho-theme-p
   #:theme-signal-accent
   #:theme-rule-muted
   #:theme-shadow-rgba
   #:theme-inactive-flag-bg
   #:theme-inactive-flag-fg
   #:theme-wholine-bg
   #:theme-wholine-fg
   #:theme-wholine-dim
   #:theme-disabled-fg
   #:theme-surface-0
   #:theme-surface-2
   #:theme-presentation-accent
   ;; Monochrome LCD / E-Ink theme CLOS class & tokens
   #:mono-theme
   #:mono-theme-p
   #:mono-allow-content-color-p
   #:theme-mono-ink
   #:theme-mono-ground
   #:theme-mono-surface
   #:theme-mono-muted
   ;; Registry & live active theme
   #:*themes*
   #:*active-theme*
   #:define-theme
   #:find-theme
   #:list-themes
   #:active-theme
   #:set-active-theme
   #:theme-generation))

(defpackage #:generix.overlay
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.worker #:generix.canvas #:generix.theme)
  (:export
   ;; Re-export canvas primitives for backwards compatibility with earlier tests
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
   #:make-presentation-box
   #:presentation-box-x
   #:presentation-box-y
   #:presentation-box-w
   #:presentation-box-h
   #:presentation-box-object
   #:presentation-box-ptype
   #:presentation-box-label
   #:presentation-box-action-fn
   #:listener-entry
   #:make-listener-entry
   #:listener-entry-input
   #:listener-entry-output-label
   #:listener-entry-objects
   #:listener-entry-error-p
   ;; Legacy M1 bottom-HUD exports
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
   #:hud-splice-table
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

(defpackage #:generix.screenshot-overlay
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.canvas #:generix.theme)
  (:export
   ;; Presentation domain object
   #:screenshot-selection
   #:make-screenshot-selection
   #:selection-x
   #:selection-y
   #:selection-width
   #:selection-height
   #:selection-mode
   #:selection-screenshot
   #:selection-png-bytes
   #:selection-copied-p
   #:selection-saved-path
   ;; Overlay state & lifecycle
   #:screenshot-overlay-state
   #:make-screenshot-overlay-state
   #:screenshot-overlay-phase
   #:screenshot-overlay-active-p
   #:screenshot-overlay-dirty-p
   #:screenshot-overlay-selection
   #:screenshot-overlay-selection-rect
   #:screenshot-overlay-pill-rect
   #:screenshot-overlay-pill-buttons
   #:screenshot-overlay-hovered-button
   #:screenshot-overlay-output-rect
   #:screenshot-overlay-open
   #:screenshot-overlay-close
   #:screenshot-overlay-cancel
   ;; Rendering & input
   #:screenshot-overlay-render
   #:screenshot-overlay-handle-pointer-motion
   #:screenshot-overlay-handle-pointer-button
   #:screenshot-overlay-handle-key
   #:screenshot-overlay-pill-button-rect
   ;; Capture & action helpers
   #:capture-compositor-rgba #:*capture-output-id* #:capture-window-screenshot #:screenshot-pixel-rect
   #:build-screenshot-object
   #:copy-png-to-clipboard
   #:copy-image-png-to-clipboard
   #:write-screenshot-png
   #:save-selection-png
   #:open-selection-in-studio
   #:publish-selection-switchyard
   #:present-selection-to-agent
   #:capture-active-window-direct
   #:capture-full-screen-direct))

(defpackage #:generix.windows
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.theme)
  (:export
   ;; Protocols
   #:window-protocol
   #:window-title
   #:window-geometry
   #:window-activity
   #:window-close-request
   #:window-render-content
   #:window-handle-key
   #:window-handle-click
   #:window-handle-pointer-motion #:window-handle-pointer-button
   #:app-pointer-motion #:app-pointer-button #:app-wants-keyboard-grab-p
   #:app-capturing-chords-p #:app-repeat-target #:app-repeatable-key-p
   #:app-content-uploaded #:app-window-closing
   #:window-handle-hover
   #:window-handle-scroll
   #:application-protocol
   #:app-title
   #:app-render
   #:app-handle-key
   #:app-handle-click
   #:app-handle-scroll
   ;; Unified CLOS window classes
   #:desktop-window-base
   #:window-entry
   #:foreign-wayland-window
   #:native-lisp-window
   #:native-window-app
   #:native-window-canvas
   #:native-window-hit-boxes
   #:native-window-dirty-p
   #:native-window-scroll-offset
   #:native-window-scroll-by
   #:normalize-scroll-steps
   #:pane-draw-scrollbar
   #:make-native-lisp-window
   #:destroy-native-lisp-window
   #:native-window-live-p
   #:native-window-sync
   #:native-window-hit-test
   #:native-window-fault-count
   #:native-window-render-faulted-p
   #:native-window-last-fault-message
   #:reset-native-window-faults
   #:launch-application
   ;; Minimal Reusable Pane Toolkit
   #:pane-ctx
   #:pane-ctx-canvas
   #:pane-ctx-width
   #:pane-ctx-height
   #:pane-ctx-cursor-y
   #:pane-ctx-window
   #:pane-ctx-engine
   #:pane-ctx-content-x
   #:pane-ctx-content-y
   #:pane-ctx-content-w
   #:pane-ctx-content-h
   #:pane-begin
   #:pane-end
   #:pane-header
   #:pane-text-line
   #:pane-divider
   #:pane-pill
   #:pane-pill-row
   #:pane-record-box
   #:pane-input-box
   #:pane-scroll-list))

(defpackage #:generix.ui
  (:use #:cl #:generix.protocol #:generix.canvas #:generix.windows #:generix.theme
        #:generix.hal #:generix.tier1)
  (:export #:ui-widget-protocol #:ui-node #:ui-container #:ui-root #:ui-window-app
           #:ui-app-root #:ui-parent #:ui-children #:ui-id #:ui-object #:ui-object-bound-p
           #:ui-ptype #:ui-label-text #:ui-visible-p #:ui-enabled-p #:ui-focusable-p
           #:ui-x #:ui-y #:ui-w #:ui-h #:ui-min-w #:ui-min-h #:ui-weight
           #:ui-root-of #:ui-invalidate #:ui-attach #:ui-detach #:ui-rebuild-children
           #:ui-focus #:ui-focused-node #:ui-hovered-node #:ui-layout-count
           #:ui-paint-count #:ui-upload-count #:ui-measure #:ui-layout #:ui-render
           #:ui-hit-test #:ui-handle-key #:ui-handle-pointer #:ui-handle-scroll
           #:ui-mouse-doc #:ui-pointer-action #:ui-repeatable-key-p #:ui-active-children
           #:ui-vstack #:ui-hstack #:ui-split-pane #:split-collapsed-p #:ui-tab-view #:ui-scroll-view
           #:ui-label #:ui-divider #:ui-button #:ui-toggle #:ui-radio-group #:ui-slider
           #:ui-text-input #:ui-secret-input #:ui-clear-secret #:ui-take-secret #:ui-secret-length
           #:ui-readline-input #:readline-edit-text
           #:ui-chooser-chip #:ui-chooser-header #:ui-chooser-viewport
           #:ui-chooser-row #:ui-chooser-panel
           #:chooser-row-badge #:chooser-row-badge-color #:chooser-row-detail
           #:chooser-row-selected-p #:chooser-panel-input #:chooser-panel-rows
           #:chooser-panel-viewport #:chooser-panel-count-label #:chooser-panel-hint-label
           #:chooser-panel-chips #:chooser-panel-badge
           #:ui-presentation-chip #:ui-tree #:ui-table #:ui-sparkline
           #:ui-bar-meter #:meter-maximum #:meter-readout #:meter-color-role
           #:ui-secondary-samples #:spark-minimum #:spark-maximum
           #:spark-secondary-minimum #:spark-secondary-maximum
           #:spark-title #:spark-readout #:spark-color-role #:spark-secondary-role
           #:table-headers #:table-column-weights #:table-sort-keys #:table-sort-key
           #:table-sort-ascending #:table-on-sort #:tree-expanded #:table-move-selection
           #:table-column-widths #:table-column-aligns #:table-column-specs
           #:table-sticky-header-p #:table-resizable-columns-p #:table-row-height
           #:table-selected-column #:table-on-cell-select #:table-on-row-activate
           #:table-cell-renderer #:table-set-indexed-source #:table-auto-fit-column
           #:table-row-count #:table-row-object-at #:table-find-row-index
           #:label-font #:label-color-role #:theme-role-color
           #:ui-image-viewport #:viewport-image #:viewport-fit-p #:viewport-zoom
           #:viewport-pan-x #:viewport-pan-y #:viewport-grid-p #:viewport-loupe-p
           #:viewport-mode #:viewport-crop-rect #:viewport-annotations
           #:viewport-annotation-color #:viewport-on-hover #:viewport-on-pick
           #:viewport-on-change #:viewport-hover-pixel #:viewport-effective-zoom
           #:viewport-zoom-step #:viewport-fit #:viewport-actual-size
           #:viewport-clear-crop #:viewport-undo-annotation
           #:ui-breadcrumb-bar #:ui-confirm-banner #:banner-input #:banner-open #:banner-close
           #:ui-icon-grid #:icon-tile #:grid-on-activate #:grid-columns #:grid-move-selection
           #:calendar-date #:make-calendar-date #:calendar-date-year #:calendar-date-month
           #:calendar-date-day #:calendar-date-iso #:calendar-date-key #:calendar-date-equal
           #:calendar-date-today #:calendar-date-shift #:calendar-date-diff
           #:calendar-leap-year-p #:calendar-days-in-month #:calendar-day-of-week
           #:ui-calendar-grid #:calendar-day-cell #:calendar-year #:calendar-month
           #:calendar-today #:calendar-week-start #:calendar-day-markers
           #:calendar-on-activate #:calendar-select-date #:calendar-step-month
           #:calendar-step-days #:calendar-go-today #:calendar-set-day-markers
           #:calendar-refresh
           #:ui-value #:ui-action #:ui-selected-index #:ui-sash-position
           #:ui-scroll-x #:ui-scroll-y #:ui-rows #:ui-samples #:ui-draw-x #:ui-draw-y
           ;; Wave U1+U2 toolkit exports & promoted primitives
           #:paint-bevel #:draw-icon #:draw-reticle #:play-sound #:ui-play-sound
           #:with-widget-clip #:ui-control-height #:ui-repair-root #:ui-find-node
           #:ui-widget #:ui-register-widget
           #:ui-pressed-p #:ui-button-latched-p #:ui-button-primary-p
           #:ui-button-hint #:ui-button-active-fn #:ui-button-font #:ui-button-align
           #:ui-split-orientation #:ui-scroll-to
           #:ui-text-insert #:ui-text-set-caret
           #:*ui-well-context-p*
           #:ui-badge #:ui-badge-caption #:ui-badge-surface #:ui-badge-color-role #:ui-badge-led-role #:ui-badge-hint #:ui-badge-tint
           #:ui-status-led #:led-state #:led-shape
           #:ui-rich-text #:map-text-runs #:ui-article-image #:article-image #:ui-wrapped-label #:ui-segmented-bar #:segmented-options
           #:ui-deck #:ui-section-card #:ui-readout-strip #:ui-cycle-button #:cycle-options
           #:ui-row #:ui-col #:ui-scroll #:ui-well #:ui-toolbar #:ui-status-bar
           #:ui-btn #:ui-lbl
           ;; Reusable syntax-highlighted unified & side-by-side diff viewer (0 B idle render)
           #:ui-diff-view #:ui-diff-coerce-file
           #:diff-view-files #:diff-view-set-unified-text
           #:diff-view-mode #:diff-view-toggle-mode
           #:diff-view-cursor-row #:diff-view-row-count
           #:diff-view-visual-p #:diff-view-clear-visual
           #:diff-view-selected-hunk-and-lines
           #:diff-view-toggle-hunk #:diff-view-toggle-all-hunks
           #:diff-view-jump-hunk
           #:diff-view-on-activate #:diff-view-on-stage
           #:diff-view-on-unstage #:diff-view-on-discard
           #:diff-view-on-cursor-change #:diff-view-empty-text
           ;; Reusable Magit-style docked transient command bar (0 B idle render)
           #:ui-transient-bar #:transient-open #:transient-close
           #:transient-open-p #:transient-active-flags
           #:transient-toggle-flag #:transient-trigger-action
           #:transient-title))

(defpackage #:generix.apps
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.worker #:generix.canvas #:generix.theme
        #:generix.windows #:generix.ui)
  (:export
   #:presentation-listener
   #:object-inspector
   #:document-examiner
   #:presentation-listener-app
   #:listener-app-input-buffer
   #:listener-app-history
   #:listener-app-last-action
   #:listener-app-focused-p
   #:listener-app-splice-table
   #:listener-app-splice-object
   #:listener-app-push-history
   #:object-inspector-app
   #:inspector-app-target
   #:inspector-app-target-type
   #:document-examiner-app
   #:examiner-app-section
   #:render-top-status-bar
   #:*top-bar-hit-boxes*))

(defpackage #:generix.editor
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.worker #:generix.canvas #:generix.theme #:generix.windows)
  (:export
   #:*editor-line-wrap* #:editor-line-wrap-p #:*editor-multi-click-ms* #:*wrap-marker*
   #:buffer-syntax #:buffer-mark #:buffer-scroll-row #:buffer-extra-row-line #:buffer-redo
   #:buffer-selection-bounds #:buffer-selection-text #:buffer-delete-selection
   #:buffer-clear-selection #:buffer-select-word #:buffer-select-line #:buffer-word-left
   #:buffer-word-right #:buffer-kill-word-backward #:buffer-kill-word-forward
   #:buffer-kill-word-rubout #:buffer-kill-to-eol #:buffer-kill-to-bol #:line-wrap-starts
   #:buffer-line-rows #:buffer-display-rows #:buffer-cursor-row #:buffer-row-position
   #:buffer-reveal-cursor #:buffer-scroll-by #:editor-core #:editor-handle-key #:editor-chords-p
   #:editor-host-action #:editor-ex-command #:editor-selection-range #:editor-copy #:editor-cut
   #:editor-paste #:editor-pointer-press #:editor-pointer-drag #:editor-pointer-release
   #:editor-dragging-p #:editor-mode-label #:editor-minibuffer-prompt #:editor-wrap-cols
   #:editor-buffer
   #:buffer-revision
   #:buffer-move
   #:buffer-insert-char
   #:buffer-insert-text
   #:buffer-newline
   #:buffer-backspace
   #:buffer-delete-char
   #:buffer-delete-line
   #:buffer-undo
   #:buffer-replace-text
   #:buffer-syntax-spans
   #:buffer-matching-paren
   #:buffer-form-at-point
   #:buffer-definition-line
   #:buffer-source-location
   #:make-editor-buffer
   #:buffer-name
   #:buffer-pathname
   #:buffer-lines
   #:buffer-cursor-line
   #:buffer-cursor-col
   #:buffer-scroll-line
   #:buffer-scroll-col
   #:buffer-modified-p
   #:buffer-package-name
   #:buffer-sandbox-mode
   #:buffer-text
   #:buffer-save
   #:lisp-editor
   #:lisp-editor-app
   #:editor-buffers
   #:editor-current-buffer
   #:editor-mode
   #:editor-minibuffer-active-p
   #:editor-minibuffer-text
   #:editor-search-pattern
   #:editor-yank-register
   #:editor-status-message
   #:editor-last-eval-result
   #:editor-last-promoted-object
   #:editor-pending-form
   #:ui-editor-view
   #:editor-view-buffer
   #:editor-view-read-only-p
   #:editor-view-on-save
   #:editor-view-on-status
   #:editor-sandbox-worker
   #:editor-open-file
   #:editor-open-scratch
   #:editor-switch-buffer
   #:editor-jump-to-line
   #:editor-jump-to-symbol
   #:editor-project-grep
   #:editor-sandbox-eval-form
   #:editor-sandbox-eval-buffer
   #:editor-promote-pending
   #:editor-toggle-sandbox-mode
   #:editor-poll-sandbox))

(defpackage #:generix.shell
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.theme #:generix.windows #:generix.ui)
  (:export
   #:shell-dispose
   #:load-pty-library
   #:source-reference
   #:make-source-reference
   #:source-reference-path
   #:source-reference-line
   #:source-reference-label
   #:shell-job
   #:shell-job-command
   #:shell-job-pid
   #:shell-job-cwd
   #:shell-job-status
   #:shell-job-exit-code
   #:lisp-shell
   #:lisp-shell-app
   #:shell-app-cwd
   #:shell-app-input-buffer
   #:shell-app-lines
   #:shell-app-jobs
   #:shell-app-active-job
   #:shell-app-history
   #:shell-run-command
   #:shell-poll-output
   #:shell-interrupt-job
   #:shell-tab-complete
   #:*shell-program*
   #:resolve-shell-program
   #:*shell-font-size*
   #:shell-set-font-size
   #:*visual-commands*))

(defpackage #:generix.terminal
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.canvas #:generix.theme #:generix.windows #:generix.ui)
  (:export
   #:load-terminal-library
   #:terminal-library-available-p
   #:ui-terminal-view
   #:terminal-handle
   #:terminal-spawn
   #:terminal-feed
   #:terminal-write-string
   #:terminal-poll
   #:terminal-resize
   #:terminal-clear
   #:terminal-signal
   #:terminal-close-pty
   #:terminal-destroy
   #:terminal-cols
   #:terminal-rows
   #:terminal-cursor-col
   #:terminal-cursor-row
   #:terminal-scroll-offset
   #:terminal-scrollback-count
   #:terminal-child-pid
   #:terminal-alive-p
   #:terminal-exit-code
   #:terminal-modes
   #:terminal-kitty-flags
   #:terminal-title
   #:terminal-cwd
   #:terminal-osc7502
   #:terminal-osc133-exit-code
   #:terminal-remote-host
   #:terminal-probe-remote
   #:terminal-remote-host-from-argv
   #:terminal-remote-accent
   #:terminal-host-accent
   #:terminal-extract-text
   #:terminal-screen-text
   #:terminal-font-size
   #:terminal-set-font-size
   #:terminal-zoom-in
   #:terminal-zoom-out
   #:terminal-zoom-reset
   #:terminal-encode-key
   #:terminal-copy-selection
   #:terminal-paste-text
   #:terminal-on-meta
   #:terminal-on-exit
   #:terminal-on-zoom
   #:terminal-on-open-path
   #:terminal-path-at-cell
   #:find-glish-executable
   #:default-system-shell
   #:*glish-executable-override*
   #:terminal-typing-juice-mode
   #:terminal-juice-active-p
   #:terminal-juice-particle-count
   #:terminal-juice-burst
   #:terminal-juice-clear
   #:terminal-juice-step
   #:terminal-dirty-row-count
   #:native-terminal-app
   #:native-terminal-view
   #:native-terminal-poll
   #:launch-native-terminal
   #:generix-terminal))

(defpackage #:generix.palette
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.theme #:generix.windows #:generix.ui
        #:generix.editor)
  (:export
   #:meta-run #:meta-run-app #:meta-run-query #:meta-run-results #:meta-run-selected-index
   #:meta-run-category #:meta-run-categories #:meta-run-set-category #:meta-run-cycle-category #:meta-run-parse-query
   #:meta-run-refresh-candidates #:meta-run-execute-selected #:meta-run-window #:open-meta-run
   #:open-meta-run-picker #:update-meta-run-picker #:pull-window-here
   #:meta-run-open-with-prefix #:open-command-palette #:open-run-launcher #:*meta-run-categories*
   #:*meta-run-result-limit* #:candidate-badge #:readline-edit #:list-home-files
   #:refresh-home-files
   #:*meta-run-providers* #:meta-run-provider #:meta-run-provider-id #:meta-run-provider-category
   #:meta-run-provider-category-label #:meta-run-provider-prefix #:meta-run-provider-badge
   #:meta-run-provider-priority #:meta-run-provider-collector #:meta-run-provider-documentation
   #:meta-run-provider-source-location #:meta-run-provider-last-error
   #:register-meta-run-provider #:define-meta-run-provider #:remove-meta-run-provider
   #:find-meta-run-provider #:list-meta-run-providers
   #:meta-run-lit-target-count #:meta-run-target-ptype
   #:meta-run-context-object #:meta-run-context-ptype
   #:meta-run-update-target-lighting #:meta-run-clear-target-lighting
   #:target-pick-candidate #:target-pick-candidate-x #:target-pick-candidate-y
   #:target-pick-candidate-w #:target-pick-candidate-h #:target-pick-candidate-object
   #:target-pick-candidate-ptype #:target-pick-candidate-label
   #:target-pick-state #:target-pick-active-p #:target-pick-command
   #:target-pick-ptype #:target-pick-candidates #:target-pick-hovered
   #:collect-matching-presentation-targets #:meta-run-target-pick-state
   #:meta-run-target-pick-active-p #:meta-run-enter-target-pick
   #:meta-run-cancel-target-pick #:meta-run-target-pick-hit-test
   #:meta-run-target-pick-handle-pointer-motion #:meta-run-target-pick-handle-button
   #:meta-run-target-pick-handle-key
   #:palette-item
   #:palette-item-kind
   #:palette-item-label
   #:palette-item-detail
   #:palette-item-object
   #:palette-item-action-fn
   #:palette-item-shift-action-fn
   #:palette-item-ctrl-action-fn
   #:palette-item-provider-id
   #:palette-item-category
   #:palette-item-badge
   #:command-palette
   #:command-palette-app
   #:palette-query
   #:palette-results
   #:palette-selected-index
   #:palette-refresh-candidates
   #:palette-execute-selected
   #:desktop-app-entry
   #:desktop-app-name
   #:desktop-app-exec
   #:desktop-app-comment
   #:desktop-app-terminal-p
   #:desktop-app-path
   #:list-desktop-apps
   #:refresh-desktop-apps
   #:launch-desktop-app
   #:*xwayland-scale-env*
   #:build-desktop-env-args
   #:list-path-executables
   #:refresh-path-executables
   #:run-launcher
   #:run-launcher-app
   #:launcher-query
   #:launcher-results
   #:launcher-selected-index
   #:launcher-refresh-candidates
   #:launcher-execute-selected))

(defpackage #:generix.settings
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.theme #:generix.windows #:generix.ui)
  (:export
   #:wm-settings
   #:wm-settings-app
   #:settings-app-tab
   #:settings-app-keymap-name
   #:settings-app-filter
   #:settings-capturing-p
   #:settings-capture-target
   #:settings-app-status
   #:settings-default-config-path
   #:settings-startup-path
   #:config-write-blocked-p
   #:*auto-save-config-p*
   #:*suppress-config-autosave*
   #:auto-save-user-config
   #:export-user-config
   #:load-user-config))

(defpackage #:generix.side2
  (:use #:cl #:generix.protocol #:generix.windows)
  (:documentation "Passive side2d companion client: interned object model, commands.")
  (:export
   ;; Client and protocol
   #:side2-available-p #:side2-protocol-info #:default-socket-path
   ;; Connections
   #:side2-endpoint #:side2-forwarded-endpoint #:endpoint-name #:endpoint-label
   #:endpoint-socket-path #:endpoint-remote-host #:endpoint-remote-socket
   #:endpoint-mode #:endpoint-resize-policy #:endpoint-may-publish-editor-context-p
   #:endpoint-state #:endpoint-message #:endpoint-attempt #:endpoint-retry-ms
   #:endpoint-synced-p #:endpoint-daemon #:endpoint-counters
   #:side2-connect #:side2-disconnect #:side2-disconnect-all #:side2-endpoints
   #:side2-poll #:side2-wait-events #:side2-model-generation #:*side2-event-hook*
   ;; Object model
   #:side2-object #:side2-object-daemon #:side2-object-id
   #:side2-daemon #:side2-daemon-id #:side2-daemon-endpoint #:side2-daemon-version
   #:side2-daemon-workspace-rev #:side2-daemon-active-space-id #:side2-daemon-spaces
   #:side2-daemon-terminals #:side2-daemon-buffers #:side2-daemon-agents
   #:side2-daemon-prompts #:side2-daemon-live-p #:side2-daemons
   #:side2-space #:side2-space-name #:side2-space-cwd #:side2-space-active-tab-id
   #:side2-space-tabs #:side2-space-labels
   #:side2-tab #:side2-tab-space #:side2-tab-title #:side2-tab-pinned-p #:side2-tab-panes
   #:side2-tab-labels
   #:side2-pane #:side2-pane-tab #:side2-pane-index #:side2-pane-kind #:side2-pane-terminal
   #:side2-pane-buffer #:side2-pane-name #:side2-pane-harness #:side2-pane-cwd
   #:side2-pane-active-p #:side2-pane-label
   #:side2-terminal #:side2-terminal-cols #:side2-terminal-rows #:side2-terminal-alive-p
   #:side2-terminal-exit-status #:side2-terminal-attention-p #:side2-terminal-unread-p
   #:side2-terminal-agent #:side2-terminal-pane #:side2-find-terminal
   #:side2-buffer #:side2-buffer-path #:side2-buffer-revision #:side2-buffer-dirty-p
   #:side2-agent #:side2-agent-state #:side2-agent-harness #:side2-agent-detail
   #:side2-agent-source #:side2-agent-external-session-id #:side2-agent-seq
   #:side2-agent-terminal #:side2-agent-name #:side2-find-agent #:side2-all-agents
   #:side2-agent-summary #:agent-state-label #:side2-session-display-state #:side2-session-prompt
   #:side2-prompt #:side2-prompt-epoch #:side2-prompt-session-id #:side2-prompt-question
   #:side2-prompt-options #:side2-prompt-status #:side2-prompt-choice #:side2-prompt-agent
   #:side2-prompt-open-p #:side2-open-prompts #:side2-send-prompt-answer
   #:display-text
   ;; Commands
   #:side2-answer-prompt #:side2-cancel-prompt #:side2-reconnect #:side2-refresh))

(defpackage #:generix.front-panel
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.worker #:generix.canvas #:generix.theme #:generix.windows
        #:generix.editor #:generix.shell)
  (:export
   #:panel-instrument-protocol
   #:panel-instrument
   #:instrument-name
   #:instrument-width
   #:instrument-render
   #:instrument-handle-click
   #:define-panel-instrument
   #:list-panel-instruments
   #:find-panel-instrument
   #:front-panel-state
   #:make-front-panel-state
   #:front-panel-open-drawer
   #:front-panel-drawer-anchor-x
   #:front-panel-drawer-anchor-y
   #:front-panel-drawer-anchor-zone
   #:drawer-dimensions
   #:drawer-builder
   #:drawer-title
   #:front-panel-hit-boxes
   #:front-panel-subpanel-hit-boxes
   #:front-panel-dirty-p
   #:front-panel-hovered-obj
   #:front-panel-mouse-doc-obj
   #:front-panel-mouse-doc-left
   #:front-panel-mouse-doc-mid
   #:front-panel-mouse-doc-right
   #:front-panel-set-mouse-doc
   #:front-panel-sample-telemetry
   #:front-panel-toggle-drawer
   #:front-panel-close-drawers
   #:front-panel-hit-test
   #:front-panel-subpanel-hit-test
   #:render-motif-front-panel
   #:render-front-panel-subpanel
   #:*clock-click-fn*
   #:*tab-bar-hit-boxes*
   #:render-motif-tab-bar
   #:audio-get-state
   #:audio-adjust-volume
   #:audio-toggle-mute
   #:*now-playing-provider*
   #:*now-playing-open-fn*
   #:network-get-state
   #:battery-get-state))

(defpackage #:generix.notifications
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.canvas #:generix.theme #:generix.overlay)
  (:export
   #:desktop-notification
   #:notification-id
   #:notification-app-name
   #:notification-summary
   #:notification-body
   #:notification-urgency
   #:notification-timeout-ms
   #:list-notifications
   #:notifications-dirty-p
   #:mark-notifications-clean
   #:push-notification
   #:copy-text-or-notify
   #:dismiss-notification
   #:expire-notifications
   #:toast-hit-test
   #:start-dbus-notification-bridge
   #:stop-dbus-notification-bridge
   #:poll-dbus-notifications
   #:render-notification-toasts
   #:render-lock-screen))

(defpackage #:generix.workbench-eval
  (:use #:cl)
  (:local-nicknames (#:worker #:generix.worker))
  (:export #:make-evaluator #:submit-evaluation #:job-id #:job-target #:job-snapshot #:job-changed-p #:desktop-commands-pending-p
           #:resume-job #:cancel-job #:close-evaluator #:reset-sandbox #:expire-evaluations
           #:queue-desktop-command #:drain-desktop-commands #:command-snapshot
           #:capture-incident #:with-incident-capture))

(defpackage #:generix.workbench-tour
  (:use #:cl)
  (:local-nicknames (#:editor #:generix.editor) (#:ev #:generix.workbench-eval)
                    (#:registry #:generix.protocol))
  (:export #:tour-cards #:card-id #:card-title #:card-prompt #:card-source #:card-target
           #:card-targets #:card-revert-scope #:open-lesson #:lesson-buffer #:lesson-evaluator
           #:run-lesson #:submit-lesson-source #:revert-lesson #:close-lesson
           #:explorer-rows #:inspector-rows #:object-preview #:row-label #:row-value
           #:row-bound-p #:row-preview #:make-inspector #:inspector-object
           #:inspect-row #:inspector-back #:inspector-breadcrumbs))

(defpackage #:generix.workbench
  (:use #:cl #:generix.ui #:generix.protocol #:generix.windows #:generix.canvas #:generix.theme)
  (:local-nicknames (#:ed #:generix.editor) (#:ev #:generix.workbench-eval)
                    (#:tour #:generix.workbench-tour) (#:term #:generix.terminal))
  (:export
   #:switch-workbench-buffer #:find-workbench-file
   #:open-workbench-docs #:open-workbench-inspector #:open-workbench-shell #:define-workbench-mode
   #:open-workbench-notes #:open-workbench-lisp-shell #:open-workbench-terminal
   #:open-workbench-logs #:open-workbench-settings #:open-shader-playground
   #:ui-shader-preview #:shader-preview-canvas #:shader-preview-backend
   #:close-shader-playground #:toggle-super-workbench #:pop-out-super-workbench
   #:dock-super-workbench #:sync-super-workbench-activity #:workbench-mode #:select-mode
   #:drawer-open-p #:toggle-drawer #:rail-open-p #:toggle-rail
   #:rail-mode #:toggle-slim-rail #:cycle-rail-mode
   #:notes-sidebar-open-p #:toggle-notes-sidebar
   #:zen-mode-p #:toggle-zen-mode
   #:set-mode-led #:mode-led-rgba
   #:list-workbench-pins #:pin-workbench-item #:unpin-workbench-item
   #:pin-current-context #:activate-workbench-pin #:workbench-pin-p
   #:*workbench-pins-path* #:*workbench-state-path*
   #:*notes-prose-max-width* #:*workbench-sparks-enabled-p*
   #:*lisp-shell-default-font-size* #:*terminal-default-font-size*
   #:workbench-set-font-size #:workbench-apply-font-scale #:workbench-reset-settings
   #:quick-jump-open-p #:toggle-quick-jump #:open-quick-jump #:open-command-palette
   #:*workbench-workspace-root* #:workbench-workspace-root #:set-workbench-workspace-root
   #:refresh-workspace-file-index #:*workbench-recent-files* #:record-recent-file
   #:build-attention-strip #:refresh-attention-strip #:attention-strip-visible-p
   #:workbench-mcp-socket-path #:start-workbench-mcp-server #:stop-workbench-mcp-server
   #:workbench-mcp-running-p #:register-workbench-mcp-tool #:list-workbench-mcp-tools
   #:dispatch-workbench-mcp-request #:handle-workbench-mcp-json-line
   #:save-workbench-state #:restore-workbench-state
   #:send-to-lisp-shell #:open-file-at-line
   #:*notes-dir* #:*notes-outbox-dir* #:*logd-socket-path*
   #:*switchyard-notes-provider* #:*notes-idle-sync-ms* #:*notes-max-sync-ms*
   #:*notes-clock-fn* #:make-page #:page #:page-kind #:page-id #:page-title #:page-revision
   #:page-description #:lisp-workbench #:workbench-app #:ui-code-view #:code-buffer #:workbench-code
           #:workbench-sync #:workbench-evaluate #:refresh-explorer #:result-object))

(defpackage #:generix.side2-ui
  (:use #:cl #:generix.ui #:generix.protocol #:generix.windows #:generix.canvas #:generix.theme
        #:generix.notifications #:generix.side2)
  (:documentation "Side2 Mission Control window and the desktop toasts for waiting agents.")
  (:export #:side2-mission-control #:mission-control-app #:mission-control-sync
           #:side2-flush-attention #:ensure-side2-connection #:*side2-auto-connect*
           #:open-side2-cleanup
           #:detach-side2-host #:detach-side2-space #:detach-side2-tab #:detach-side2-agent
           #:side2-toggle-sidebar-only #:side2-detach-scope #:side2-sidebar-only-p
           #:set-side2-sidebar-only #:make-side2-detach-scope
           #:open-detached-side2-window #:find-detached-side2-window
           #:side2-app-may-claim-terminal-p))

(defpackage #:generix.world
  (:use #:cl #:generix.ui #:generix.protocol)
  (:local-nicknames (#:wb #:generix.workbench) (#:ed #:generix.editor)
                    (#:async #:generix.async))
  (:export #:prepare-image #:packaged-p #:generation-id #:generation-root #:working-root
           #:resolve-source #:reload-sources #:install-world-tools #:poll-world-jobs
           #:report-trial-ready #:open-workbench-world #:world-fork #:world-status
           #:save-world #:world-trial #:world-rollback #:world-confirm
           #:review-world-definition #:record-world-definition #:open-world-journal))

(defpackage #:generix.session
  (:local-nicknames (#:fp #:generix.front-panel))
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.worker #:generix.canvas #:generix.theme
        #:generix.overlay #:generix.windows #:generix.apps
        #:generix.editor #:generix.shell #:generix.palette #:generix.settings
        #:generix.front-panel #:generix.notifications)
  (:export
   #:*inspection-mode-p* #:toggle-inspection-mode #:open-window-menu #:focus-next-output
   #:move-window-to-next-output #:send-window-to-display #:activity-descriptor #:activity-name #:activity-layout
   #:list-activities #:create-activity #:rename-activity #:delete-activity #:define-window-rule
   #:list-window-rules #:remove-window-rule #:match-window-rules #:save-workspace-session
   #:restore-workspace-session #:move-window-left #:move-window-right #:move-window-up
   #:move-window-down #:rename-current-activity #:session-handle-gesture-swipe
   #:toggle-front-panel-reveal #:toggle-shade-window #:register-session-poller
   #:session-desktop-menu #:session-presentation-menu #:open-object-shelf #:toggle-shelf-history #:open-presentation-menu #:close-presentation-menu
   #:session-keymap-overlay #:open-keymap-overlay #:close-keymap-overlay #:toggle-keymap-cheatsheet
   #:*screensaver-renderer* #:session-screensaver-active-p #:start-screensaver #:limit-session-wait
   #:session-overview #:toggle-mission-control
   #:session-screenshot-overlay #:screenshot-region-overlay
   #:sync-session-xwayland-scaling
   #:screenshot-active-window #:screenshot-full-screen
   #:bsp-rotate-window #:bsp-move-to-corner #:bsp-swap-windows
   #:bsp-flip-split #:bsp-flip-parent-split #:bsp-toggle-split-axis
   #:bsp-rotate-tree #:bsp-resize-split-grow #:bsp-resize-split-shrink #:bsp-equalize
   #:brightness-up #:brightness-down #:cycle-layout-mode
   #:unregister-session-poller #:*session-step-pollers* #:*panel-pollers* #:open-session-tool #:reveal-window
   #:register-session-high-rate-hook #:unregister-session-high-rate-hook
   #:*session-high-rate-hooks* #:session-high-rate-active-p
   #:register-foreign-strip-provider #:unregister-foreign-strip-provider
   #:ensure-overlay-surface #:upload-overlay-surface
   #:draw-panel-text
   #:*active-session*
   #:*global-keymap*
   #:default-hal-library
   #:start-wl-bridge
   #:stop-wl-bridge
   #:wl-bridge-running-p
   #:toggle-wl-bridge
   #:desktop-session
   #:session-backend
   #:session-engine
   #:session-hud
   #:session-canvas
   #:session-top-bar-canvas
   #:session-front-panel
   #:session-native-windows
   #:session-listener-win
   #:session-inspector-win
   #:session-editor-win
   #:session-workbench-win
   #:session-side2-win
   #:session-side2-detached-windows
   #:session-minimal-p
   #:session-pure-kms-p
   #:session-cadrlet-app-id
   #:*cadrlet-launch-command*
   #:cadrlet-command-argv
   #:cadrlet-native-argv
   #:focus-or-spawn-cadrlet
   #:session-incidents
   #:session-shell-win
   #:session-palette-win
   #:session-launcher-win
   #:session-settings-win
   #:session-workspace-mode
   #:session-running-p
   #:make-desktop-session
   #:make-workspace-session
   #:destroy-desktop-session
   #:session-step
   #:session-step-guarded
   #:session-fault-count
   #:session-fault-suppressed-count
   #:session-last-fault
   #:reload-generix
   #:session-sync-hud
   #:session-sync-workspace
   #:session-eval-listener-input
   #:session-start-repl-server
   #:run-nested-session
   #:run-standalone-session
   #:focus-window
   #:close-window
   #:park-in-shadow-realm #:close-window-without-parking
   #:inspect-anything
   #:inspect-table
   #:eval-listener
   #:switch-layout-mode
   #:switch-activity
   #:move-window-to-activity
   #:move-focused-to-activity
   #:promote-master
   #:toggle-floating
   #:snap-window
   #:toggle-fullscreen
   #:volume-up
   #:volume-down
   #:volume-mute
   #:*media-command-fn*
   #:dispatch-media-command
   #:media-play-pause
   #:media-pause
   #:media-stop
   #:media-next
   #:media-prev
   #:*now-playing-provider*
   #:*now-playing-open-fn*
   #:lock-session
   #:unlock-session
   #:notify-user
   #:raise-window
   #:focus-next-window
   #:focus-prev-window
   #:reset-layout-hook
   #:toggle-probe-mode
   #:toggle-keymap-cheatsheet
   #:launch-docs-window
   #:open-handbook
   #:open-editor
   #:open-workbench
   #:open-side2-mission-control
   #:open-side2-cleanup
   #:detach-side2-host
   #:detach-side2-space
   #:detach-side2-tab
   #:detach-side2-agent
   #:open-shell
   #:open-palette
   #:open-launcher
   #:open-listener
   #:open-inspector
   #:open-settings
   #:edit-source
   #:spawn-terminal
   #:quit-session
   #:screenshot-region-overlay
   #:screenshot-active-window
   #:screenshot-full-screen
   ;; Distro-agnostic executable, terminal & browser discovery
   #:find-executable-in-path
   #:resolve-terminal-command
   #:terminal-command-argv
   #:default-browser-preference
   #:resolve-browser-command
   #:browser-command-argv
   #:*setting-change-hook*
   #:keymap-default-bindings
   ;; Procedural CL -> GLSL shader desktop backdrop controls
   #:*shader-backdrop-backend*
   #:*shader-backdrop-animate-p*
   #:set-backdrop-shader
   #:cycle-backdrop-shader
   #:toggle-gpu-ui
   #:blank-displays
   #:wake-displays))

(defpackage #:generix-user
  (:nicknames #:gx)
  (:use #:cl)
  (:shadow #:inspect)
  (:documentation "Curated high-level Common Lisp scripting facade (:GX) for interactive Generix desktop users.")
  (:export
   ;; Windows & Activities
   #:focused-window
   #:windows
   #:activities
   #:current-activity
   #:switch-activity
   #:focus-window
   #:float-window
   #:park-window
   #:recall-window
   ;; Apps & UI
   #:open-app
   #:notify
   #:set-theme
   #:set-backdrop-shader
   #:reload-desktop
   ;; Presentations & REPL
   #:inspect
   #:splice
   #:clip
   #:paste
   #:present-to-agent
   ;; Customization & Blueprints
   #:bind-key
   #:remap-key #:define-keyboard-macro
   #:set-setting
   #:get-setting
   #:define-activity-blueprint
   #:apply-blueprint
   #:save-session-state
   #:restore-session-state))

;; Preserve installed panel callbacks when an H1 image upgrades the legacy
;; package name to the shared session registry. Fresh images have no old cell.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (let* ((package (find-package :generix.ai-quota))
         (old (and package (find-symbol "*PANEL-POLLERS*" package))))
    (when (and old (boundp old) (not (eq old 'generix.session:*panel-pollers*)))
      (setf (symbol-value 'generix.session:*panel-pollers*) (symbol-value old)))))

;; Displays also uses the legacy poller symbol when loaded without the quota app.
(defpackage #:generix.ai-quota
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:fp #:generix.front-panel))
  (:shadowing-import-from #:generix.session #:*panel-pollers*)
  (:export #:*ai-quota-state-dir* #:*stale-seconds* #:parse-json #:json-field
           #:ai-quota-app #:ai-quota-provider #:ai-quota-bucket #:open-ai-quota
           #:quota-providers #:provider-buckets #:quota-name #:quota-state
           #:remaining-percent #:refresh-quota))
