;;;; Generix Model Lab — Package definition for the unified local AI workbench
;;;; (Text Lab, Image Lab, Multimodal Director, Voice Lab, Fleet model-ctl).

(defpackage #:generix.model-lab
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme #:generix.image)
  (:local-nicknames (#:agent #:generix.agentic)
                    (#:async #:generix.async)
                    (#:json #:generix.json)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:notif #:generix.notifications)
                    (#:shelf #:generix.shelf)
                    (#:imgstudio #:generix.image-studio))
  (:export
   ;; Package metadata & Tier 2 self-check
   #:model-lab-package-version
   #:model-lab-package-self-check
   ;; Pure-CL codecs
   #:ml-json-encode
   #:ml-pretty-json
   #:ml-base64-encode
   #:ml-base64-decode
   ;; Self-teaching parameter registry & guardrails
   #:param-spec
   #:make-param-spec
   #:param-spec-key
   #:param-spec-label
   #:param-spec-tier
   #:param-spec-kind
   #:param-spec-min
   #:param-spec-max
   #:param-spec-step
   #:param-spec-choices
   #:param-spec-default
   #:param-spec-title
   #:param-spec-guide
   #:*llm-param-specs*
   #:*image-param-specs*
   #:find-param-spec
   #:default-llm-params
   #:default-image-params
   #:diffusion-family-guardrail
   #:prompt-chip
   #:make-prompt-chip
   #:chip-category
   #:chip-text
   #:chip-enabled-p
   #:default-prompt-chips
   #:compile-prompt-chips
   #:build-llm-wire-payload
   #:build-image-wire-payload
   ;; Fleet model-ctl & inference backends
   #:*model-ctl-url*
   #:*default-llm-router-url*
   #:*default-chungus2-llm-url*
   #:*default-cachy-llm-url*
   #:*default-ollama-openai-url*
   #:*model-lab-notes-dir*
   #:*model-lab-cache-dir*
   #:model-lab-backend
   #:live-model-lab-backend
   #:mock-model-lab-backend
   #:*default-model-lab-backend*
   #:ml-fetch-fleet-status
   #:ml-fetch-fleet-models
   #:ml-fetch-fleet-endpoints
   #:ml-request-switch
   #:ml-poll-switch-job
   #:ml-run-llm-completion
   #:ml-submit-image-job
   #:ml-fetch-image-state
   #:ml-fetch-image-file
   #:ml-speak-kokoro
   #:clip-lab-card-to-notes
   ;; Token X-Ray & canvas views
   #:ml-token-entry
   #:make-ml-token-entry
   #:token-entry-text
   #:token-entry-prob
   #:token-entry-alternatives
   #:ml-token-xray-view
   #:ml-image-canvas-view
   #:ml-vram-gauge
   ;; Desktop application & commands
   #:model-lab
   #:model-lab-app
   #:open-model-lab
   #:open-model-lab-text
   #:open-model-lab-image
   #:open-model-lab-director
   #:poll-model-lab
   #:ml-app-mode
   #:ml-app-set-mode
   #:ml-app-param-tier
   #:ml-app-set-param-tier
   #:ml-app-set-llm-route
   #:ml-app-set-llm-model
   #:ml-app-set-reasoning-effort
   #:ml-app-reset-session
   #:ml-app-llm-params
   #:ml-app-image-params
   #:ml-app-refresh-fleet
   #:ml-app-switch-model
   #:ml-app-send-prompt
   #:ml-app-run-ab-compare
   #:ml-app-queue-render
   #:ml-app-run-xy-sweep
   #:ml-app-director-expand
   #:ml-app-director-render
   #:ml-app-director-critique
   #:ml-app-apply-recommended-defaults
   #:ml-app-clip-notes))
