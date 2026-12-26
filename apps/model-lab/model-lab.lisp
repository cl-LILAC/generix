;;;; Generix Model Lab — Unified local AI workbench combining Text Lab,
;;;; Image Lab, Multimodal Director, Voice Lab, live fleet model-ctl bar,
;;;; 3-tier self-teaching Parameter Lab drawer, and Generix cross-app hooks.

(in-package #:generix.model-lab)

;;; ---------------------------------------------------------------------------
;;; 1. Package Metadata & Global App Registry
;;; ---------------------------------------------------------------------------

(defvar *active-model-lab-apps* nil)
(defvar *model-lab-window* nil)
(defvar *model-lab-session-seq* 0)

(defun %next-session-id ()
  (format nil "model-lab-~D-~D" (sb-posix:getpid) (incf *model-lab-session-seq*)))

(defun model-lab-package-version ()
  "Return the SemVer string for Generix Model Lab."
  "0.2.0")

;;; ---------------------------------------------------------------------------
;;; 2. Cross-App Generix Helpers (Shelf, Workbench, Inspector, Afterimage)
;;; ---------------------------------------------------------------------------

(defun %inspect-object (obj)
  (when (and obj session:*active-session*)
    (when (find-command 'open-inspector)
      (ignore-errors (invoke-command 'open-inspector nil)))
    (when (find-command 'inspect-anything)
      (ignore-errors (invoke-command 'inspect-anything obj)))
    obj))

(defun %keep-on-shelf (obj)
  (when (and obj session:*active-session* (fboundp 'shelf:pin-object))
    (ignore-errors
      (shelf:pin-object (shelf:session-shelf session:*active-session*) obj)
      t)))

(defun %find-shelf-color-hex ()
  "Return hex color string from the most recent color item on Object Shelf, or NIL."
  (when (and session:*active-session* (fboundp 'shelf:shelf-items))
    (ignore-errors
      (let* ((sh (shelf:session-shelf session:*active-session*))
             (items (shelf:shelf-items sh)))
        (dolist (it items)
          (let ((col (shelf:item-color it)))
            (when (integerp col)
              (return (format nil "#~2,'0X~2,'0X~2,'0X"
                              (ldb (byte 8 24) col)
                              (ldb (byte 8 16) col)
                              (ldb (byte 8 8) col))))))))))

(defun %active-workbench-buffer-text ()
  "Return (VALUES NAME TEXT) for the active Super-Workbench buffer if open, else NIL."
  (let ((pkg (find-package :generix.workbench)))
    (when pkg
      (let ((fn (find-symbol "ACTIVE-WORKBENCH-BUFFER-TEXT" pkg)))
        (when (and fn (fboundp fn))
          (ignore-errors (funcall fn)))))))

(defun %format-param-value (spec val)
  (case (param-spec-kind spec)
    (:float (format nil "~,2F" (float (or val 0.0f0) 1.0f0)))
    (:int (format nil "~D" (round (or val 0))))
    (:bool (if val "ON" "OFF"))
    (otherwise (princ-to-string val))))

(defun %clamp-float (v lo hi)
  (float (max lo (min hi v)) 1.0f0))

;;; ---------------------------------------------------------------------------
;;; 3. MODEL-LAB-APP Class
;;; ---------------------------------------------------------------------------

(defclass model-lab-app (ui-window-app)
  ((backend :initarg :backend :initform nil :accessor %ml-backend)
   (mode :initarg :mode :initform :text :accessor ml-app-mode)
   (param-tier :initarg :param-tier :initform :simple :accessor ml-app-param-tier)
   (text-subview :initform :xray :accessor %ml-text-subview)
   (image-subview :initform :single :accessor %ml-image-subview)
   (switcher-open-p :initform nil :accessor %ml-switcher-open-p)
   (force-switch-p :initform nil :accessor %ml-force-switch-p)
   ;; Fleet live snapshot
   (llm-route :initform :router :accessor %ml-llm-route)
   (active-llm-model :initform "qwen4-auto" :accessor %ml-active-llm-model)
   (router-models :initform '("qwen4-auto" "qwen4-35b-a3b-caldera" "qwen4-35b-a3b-caldera-stq")
                  :accessor %ml-router-models)
   (cachy-alias :initform "qwen4-35b-a3b-caldera-stq" :accessor %ml-cachy-alias)
   (cachy-url :initform *default-cachy-llm-url* :accessor %ml-cachy-url)
   (session-id :initform (%next-session-id) :accessor %ml-session-id)
   (last-routed-backend :initform nil :accessor %ml-last-routed-backend)
   (last-router-sticky :initform nil :accessor %ml-last-router-sticky)
   (active-llm-profile :initform "caldera:qwen4" :accessor %ml-active-llm-profile)
   (active-llm-alias :initform "qwen4-35b-a3b-caldera" :accessor %ml-active-llm-alias)
   (active-diff-model :initform "z_image_turbo-Q4_K" :accessor %ml-active-diff-model)
   (active-comfy-wf :initform "01-z-image-turbo" :accessor %ml-active-comfy-wf)
   (llm-choices :initform '("caldera:qwen4" "avalon:qwen4" "avalon:qwen125b" "avalon:muse-glimmer" "ollama")
                :accessor %ml-llm-choices)
   (diff-choices :initform '("z_image_turbo-Q4_K" "sd_xl_base_1.0" "NoobAI-XL-Vpred-v1.0") :accessor %ml-diff-choices)
   (comfy-choices :initform '("01-z-image-turbo" "02-z-image-gguf" "03-sdxl-lora" "04-qwen-image-lora") :accessor %ml-comfy-choices)
   (active-switch-host :initform nil :accessor %ml-active-switch-host)
   (active-switch-job-id :initform nil :accessor %ml-active-switch-job-id)
   (last-switch-poll-rt :initform 0 :accessor %ml-last-switch-poll-rt)
   ;; Parameter plists
   (llm-params :initform (default-llm-params) :accessor ml-app-llm-params)
   (image-params :initform (default-image-params) :accessor ml-app-image-params)
   (focused-param :initform :reasoning-effort :accessor %ml-focused-param)
   ;; Text Lab state
   (system-prompt :initform "You are a concise, precise local AI lab assistant." :accessor %ml-system-prompt)
   (last-user-prompt :initform "Write one vivid sentence describing a forgotten lunar observatory built of brass and basalt." :accessor %ml-last-user-prompt)
   (last-assistant-text :initform "" :accessor %ml-last-assistant-text)
   (last-thinking-text :initform "" :accessor %ml-last-thinking-text)
   (last-timings-str :initform "Ready | llm-router :18180 (qwen4-auto) | Turn knobs in Parameter Lab to inspect wire JSON" :accessor %ml-last-timings-str)
   (attached-context :initform nil :accessor %ml-attached-context)
   (ab-text-a :initform "Run A/B Compare to see tight (temp 0.25) vs exploratory (temp 1.05 + DRY 0.8) side by side." :accessor %ml-ab-text-a)
   (ab-text-b :initform "" :accessor %ml-ab-text-b)
   ;; Image Lab state
   (prompt-chips :initform (default-prompt-chips) :accessor %ml-prompt-chips)
   (negative-prompt :initform "blurry, watermark, lowres" :accessor %ml-negative-prompt)
   (active-image-path :initform nil :accessor %ml-active-image-path)
   (pending-diff-job-id :initform nil :accessor %ml-pending-diff-job-id)
   (last-diff-poll-rt :initform 0 :accessor %ml-last-diff-poll-rt)
   ;; Voice Lab state
   (voice-bella-w :initform 2 :accessor %ml-voice-bella-w)
   (voice-heart-w :initform 1 :accessor %ml-voice-heart-w)
   ;; Async worker mailbox (0 B idle)
   (inbox :initform (async:make-async-channel) :reader %ml-inbox)
   (busy-p :initform nil :accessor %ml-busy-p)
   (closed-p :initform nil :accessor %ml-closed-p)
   ;; Widget references
   (w-router-led :accessor %w-router-led)
   (w-router-badge :accessor %w-router-badge)
   (w-ch-led :accessor %w-ch-led)
   (w-ch-badge :accessor %w-ch-badge)
   (w-ch-vram :accessor %w-ch-vram)
   (w-bc-led :accessor %w-bc-led)
   (w-bc-badge :accessor %w-bc-badge)
   (w-bc-vram :accessor %w-bc-vram)
   (w-audio-badge :accessor %w-audio-badge)
   (w-switch-panel :accessor %w-switch-panel)
   (w-switch-llm-cycle :accessor %w-switch-llm-cycle)
   (w-switch-diff-cycle :accessor %w-switch-diff-cycle)
   (w-switch-wf-cycle :accessor %w-switch-wf-cycle)
   (w-switch-force-btn :accessor %w-switch-force-btn)
   (w-switch-log-lbl :accessor %w-switch-log-lbl)
   (w-mode-bar :accessor %w-mode-bar)
   (w-mode-deck :accessor %w-mode-deck)
   ;; Text Lab widgets
   (w-route-cycle :accessor %w-route-cycle)
   (w-model-cycle :accessor %w-model-cycle)
   (w-effort-cycle :accessor %w-effort-cycle)
   (w-text-subbar :accessor %w-text-subbar)
   (w-text-deck :accessor %w-text-deck)
   (w-xray-view :accessor %w-xray-view)
   (w-xray-color-btn :accessor %w-xray-color-btn)
   (w-text-prompt-in :accessor %w-text-prompt-in)
   (w-text-prefill-in :accessor %w-text-prefill-in)
   (w-text-timings-lbl :accessor %w-text-timings-lbl)
   (w-text-ctx-lbl :accessor %w-text-ctx-lbl)
   (w-ab-a-lbl :accessor %w-ab-a-lbl)
   (w-ab-b-lbl :accessor %w-ab-b-lbl)
   ;; Image Lab widgets
   (w-img-guard-lbl :accessor %w-img-guard-lbl)
   (w-img-subbar :accessor %w-img-subbar)
   (w-img-chips-row :accessor %w-img-chips-row)
   (w-img-compiled-lbl :accessor %w-img-compiled-lbl)
   (w-img-extra-in :accessor %w-img-extra-in)
   (w-img-canvas :accessor %w-img-canvas)
   (w-img-stats-lbl :accessor %w-img-stats-lbl)
   ;; Director widgets
   (w-dir-idea-in :accessor %w-dir-idea-in)
   (w-dir-prompt-lbl :accessor %w-dir-prompt-lbl)
   (w-dir-critique-lbl :accessor %w-dir-critique-lbl)
   (w-dir-canvas :accessor %w-dir-canvas)
   ;; Voice widgets
   (w-voice-spec-lbl :accessor %w-voice-spec-lbl)
   (w-voice-text-in :accessor %w-voice-text-in)
   ;; Parameter Lab drawer widgets
   (w-tier-bar :accessor %w-tier-bar)
   (w-param-box :accessor %w-param-box)
   (w-edu-title :accessor %w-edu-title)
   (w-edu-body :accessor %w-edu-body)
   (w-status-lbl :accessor %w-status-lbl))
  (:default-initargs :title "Model Lab")
  (:documentation "Unified Generix Model Lab desktop application (Text Lab, Image Lab, Director, Voice, Fleet model-ctl)."))

(setf (documentation 'ml-app-mode 'function) "Return or set the active workbench mode (:TEXT, :IMAGE, :DIRECTOR, or :VOICE) of a MODEL-LAB-APP."
      (documentation 'ml-app-param-tier 'function) "Return or set the Parameter Lab disclosure tier (:SIMPLE, :LAB, or :JSON) of a MODEL-LAB-APP."
      (documentation 'ml-app-llm-params 'function) "Return or set the active LLM sampling parameter plist of a MODEL-LAB-APP."
      (documentation 'ml-app-image-params 'function) "Return or set the active Diffusion parameter plist of a MODEL-LAB-APP.")

;;; ---------------------------------------------------------------------------
;;; 4. Status & Educational Guide Updates
;;; ---------------------------------------------------------------------------

(defun %set-status (app text)
  (when (and (slot-boundp app 'w-status-lbl) (%w-status-lbl app))
    (setf (ui-label-text (%w-status-lbl app)) (or text ""))))

(defun %set-edu (app spec)
  (when spec
    (setf (%ml-focused-param app) (param-spec-key spec))
    (when (and (slot-boundp app 'w-edu-title) (%w-edu-title app))
      (setf (ui-label-text (%w-edu-title app)) (param-spec-title spec)))
    (when (and (slot-boundp app 'w-edu-body) (%w-edu-body app))
      (setf (ui-label-text (%w-edu-body app)) (param-spec-guide spec)))))

(defun %current-param-domain (app)
  (if (eq (ml-app-mode app) :image) :image :llm))

(defun %refresh-guardrail-banner (app)
  (let* ((g (diffusion-family-guardrail (%ml-active-diff-model app)))
         (txt (format nil "~A [~A] - ~A"
                      (%ml-active-diff-model app) (getf g :preset) (getf g :notes))))
    (when (and (slot-boundp app 'w-img-guard-lbl) (%w-img-guard-lbl app))
      (setf (ui-label-text (%w-img-guard-lbl app)) txt))))

(defun %refresh-compiled-prompt (app)
  (let* ((extra (if (and (slot-boundp app 'w-img-extra-in) (%w-img-extra-in app))
                    (ui-value (%w-img-extra-in app))
                    ""))
         (compiled (compile-prompt-chips (%ml-prompt-chips app) extra)))
    (when (and (slot-boundp app 'w-img-compiled-lbl) (%w-img-compiled-lbl app))
      (setf (ui-label-text (%w-img-compiled-lbl app))
            (if (plusp (length compiled)) compiled "(empty prompt)")))
    compiled))

(defun %refresh-prompt-chips-ui (app)
  (when (and (slot-boundp app 'w-img-chips-row) (%w-img-chips-row app))
    (let ((btns
            (loop for chip in (%ml-prompt-chips app)
                  collect (let ((c chip))
                            (ui-btn (if (chip-enabled-p c)
                                        (chip-category c)
                                        (format nil "~A [OFF]" (chip-category c)))
                                    (lambda ()
                                      (setf (chip-enabled-p c) (not (chip-enabled-p c)))
                                      (%refresh-prompt-chips-ui app)
                                      (%refresh-compiled-prompt app)
                                      (when (eq (ml-app-param-tier app) :json)
                                        (%rebuild-param-drawer app)))
                                    :latched (chip-enabled-p c)
                                    :tooltip (format nil "~A: ~A (click to mute/unmute on locked seed)"
                                                     (chip-category c) (chip-text c)))))))
      (ui-rebuild-children (%w-img-chips-row app) btns))))

(defun %refresh-voice-spec (app)
  (let ((spec (format nil "af_bella(~D)+af_heart(~D)"
                      (%ml-voice-bella-w app) (%ml-voice-heart-w app))))
    (when (and (slot-boundp app 'w-voice-spec-lbl) (%w-voice-spec-lbl app))
      (setf (ui-label-text (%w-voice-spec-lbl app))
            (format nil "Blend Spec: ~A  |  bc250-1 Kokoro :8880" spec)))
    spec))

;;; ---------------------------------------------------------------------------
;;; 5. Self-Teaching 3-Tier Parameter Lab Drawer (Simple / Lab / Raw JSON)
;;; ---------------------------------------------------------------------------

(defun %active-llm-base-url (app)
  (ecase (%ml-llm-route app)
    (:router *default-llm-router-url*)
    (:chungus2 *default-chungus2-llm-url*)
    (:cachy (or (%ml-cachy-url app) *default-cachy-llm-url*))
    (:ollama *default-ollama-openai-url*)))

(defun %route-model-choices (app)
  (ecase (%ml-llm-route app)
    (:router (or (%ml-router-models app)
                 (list "qwen4-auto" (%ml-active-llm-alias app) (%ml-cachy-alias app))))
    (:chungus2 (list (or (%ml-active-llm-alias app) "qwen4-35b-a3b-caldera")))
    (:cachy (list (or (%ml-cachy-alias app) "qwen4-35b-a3b-caldera-stq")))
    (:ollama (list (or (%ml-active-llm-model app) "qwen3.8:27b-unsloth")))))

(defun %sync-model-cycle (app)
  (let* ((choices (%route-model-choices app))
         (cur (%ml-active-llm-model app))
         (picked (if (member cur choices :test #'equal) cur (first choices))))
    (setf (%ml-active-llm-model app) (or picked "qwen4-auto"))
    (when (and (slot-boundp app 'w-model-cycle) (%w-model-cycle app))
      (setf (cycle-options (%w-model-cycle app)) (mapcar (lambda (s) (cons s s)) choices)
            (ui-value (%w-model-cycle app)) (%ml-active-llm-model app)))))

(defun %build-wire-json-preview (app)
  (if (eq (%current-param-domain app) :image)
      (ml-pretty-json
       (build-image-wire-payload (%refresh-compiled-prompt app)
                                 (ml-app-image-params app)
                                 :negative-prompt (%ml-negative-prompt app)))
      (let* ((prompt (if (and (slot-boundp app 'w-text-prompt-in) (%w-text-prompt-in app))
                         (ui-value (%w-text-prompt-in app))
                         (%ml-last-user-prompt app)))
             (prefill (if (and (slot-boundp app 'w-text-prefill-in) (%w-text-prefill-in app))
                          (ui-value (%w-text-prefill-in app))
                          "")))
        (ml-pretty-json
         (build-llm-wire-payload (%ml-active-llm-model app)
                                 (list (list (cons "role" "user") (cons "content" (or prompt ""))))
                                 (ml-app-llm-params app)
                                 :system-prompt (%ml-system-prompt app)
                                 :prefill prefill)))))

(defun %make-param-control-row (app spec domain)
  (let* ((bag (if (eq domain :image) (ml-app-image-params app) (ml-app-llm-params app)))
         (key (param-spec-key spec))
         (cur (getf bag key (param-spec-default spec)))
         (val-lbl (ui-lbl (%format-param-value spec cur) :font :mono-small :color-role :accent))
         (tip (list :title (param-spec-title spec) :body (param-spec-guide spec))))
    (flet ((set-val (new-v)
             (if (eq domain :image)
                 (setf (getf (ml-app-image-params app) key) new-v)
                 (progn
                   (setf (getf (ml-app-llm-params app) key) new-v)
                   (when (and (eq key :reasoning-effort)
                              (slot-boundp app 'w-effort-cycle) (%w-effort-cycle app))
                     (setf (ui-value (%w-effort-cycle app)) new-v))))
             (setf (ui-label-text val-lbl) (%format-param-value spec new-v))
             (%set-edu app spec)))
      (let ((ctrl
              (case (param-spec-kind spec)
                (:bool
                 (ui-btn (if cur "Enabled" "Disabled")
                         (lambda ()
                           (let* ((now-bag (if (eq domain :image) (ml-app-image-params app) (ml-app-llm-params app)))
                                  (nv (not (getf now-bag key))))
                             (set-val nv)
                             (%rebuild-param-drawer app)))
                         :latched (not (null cur)) :tooltip tip))
                (:choice
                 (make-instance 'ui-cycle-button
                                :options (mapcar (lambda (c) (cons c (princ-to-string c)))
                                                 (param-spec-choices spec))
                                :value cur
                                :tooltip tip
                                :on-change (lambda (n nv) (declare (ignore n)) (set-val nv))))
                (otherwise
                 (let* ((lo (float (param-spec-min spec) 1.0f0))
                        (hi (float (param-spec-max spec) 1.0f0))
                        (step (float (param-spec-step spec) 1.0f0))
                        (steps (max 1 (round (/ (- hi lo) step))))
                        (pos (max 0 (min steps (round (/ (- (float (or cur lo) 1.0f0) lo) step))))))
                   (make-instance 'ui-slider
                                  :min 0 :max steps :value pos :weight 1 :tooltip tip
                                  :action (lambda (node)
                                            (let* ((raw (+ lo (* (ui-value node) step)))
                                                   (nv (if (eq (param-spec-kind spec) :int)
                                                           (round raw)
                                                           (%clamp-float raw lo hi))))
                                              (set-val nv)))))))))
        (ui-col :padding 3 :gap 2
          (ui-row :padding 0 :gap 4
            (ui-btn (param-spec-label spec)
                    (lambda () (%set-edu app spec))
                    :font :mono-small :weight 1 :tooltip tip)
            val-lbl)
          ctrl)))))

(defun %rebuild-param-drawer (app)
  (when (and (slot-boundp app 'w-param-box) (%w-param-box app))
    (let* ((tier (ml-app-param-tier app))
           (domain (%current-param-domain app)))
      (if (eq tier :json)
          (ui-rebuild-children
           (%w-param-box app)
           (list (ui-lbl (if (eq domain :image)
                             "POST http://192.168.1.67:8190/api/jobs"
                             (format nil "POST ~A/chat/completions" (%active-llm-base-url app)))
                         :font :mono-small :color-role :muted)
                 (ui-lbl (if (eq domain :image)
                             "Content-Type: application/json"
                             (format nil "X-Session-Id: ~A" (%ml-session-id app)))
                         :font :mono-small :color-role :muted)
                 (make-instance 'ui-wrapped-label
                                :text (%build-wire-json-preview app)
                                :font :mono-small :color-role :well)))
          (let* ((specs (if (eq domain :image) *image-param-specs* *llm-param-specs*))
                 (shown (remove-if-not (lambda (sp)
                                         (or (eq tier :lab) (eq (param-spec-tier sp) :simple)))
                                       specs))
                 (rows (mapcar (lambda (sp) (%make-param-control-row app sp domain)) shown)))
            (ui-rebuild-children (%w-param-box app) rows))))))

;;; ---------------------------------------------------------------------------
;;; 6. Mode & Tier Switching API
;;; ---------------------------------------------------------------------------

(defun ml-app-set-mode (app mode)
  "Switch Model Lab APP to MODE (:TEXT, :IMAGE, :DIRECTOR, or :VOICE)."
  (let* ((m (case mode
              ((:text :image :director :voice) mode)
              (otherwise :text)))
         (idx (ecase m (:text 0) (:image 1) (:director 2) (:voice 3))))
    (setf (ml-app-mode app) m)
    (when (and (slot-boundp app 'w-mode-bar) (%w-mode-bar app))
      (setf (ui-value (%w-mode-bar app)) m))
    (when (and (slot-boundp app 'w-mode-deck) (%w-mode-deck app))
      (setf (ui-selected-index (%w-mode-deck app)) idx))
    (%rebuild-param-drawer app)
    (%set-edu app (find-param-spec (if (eq m :image) :cfg-scale :min-p)
                                   (if (eq m :image) :image :llm)))
    m))

(defun ml-app-set-param-tier (app tier)
  "Switch Parameter Lab drawer on APP to TIER (:SIMPLE, :LAB, or :JSON)."
  (let ((ti (case tier ((:simple :lab :json) tier) (otherwise :simple))))
    (setf (ml-app-param-tier app) ti)
    (when (and (slot-boundp app 'w-tier-bar) (%w-tier-bar app))
      (setf (ui-value (%w-tier-bar app)) ti))
    (%rebuild-param-drawer app)
    ti))

(defun ml-app-set-llm-route (app route)
  "Select the active LLM inference route on APP (:ROUTER, :CHUNGUS2, :CACHY, or :OLLAMA)."
  (let ((r (case route
             ((:router :chungus2 :cachy :ollama) route)
             (otherwise :router))))
    (setf (%ml-llm-route app) r)
    (when (and (eq r :router) (member "qwen4-auto" (%ml-router-models app) :test #'equal))
      (setf (%ml-active-llm-model app) "qwen4-auto"))
    (when (and (slot-boundp app 'w-route-cycle) (%w-route-cycle app))
      (setf (ui-value (%w-route-cycle app)) r))
    (%sync-model-cycle app)
    (when (eq (ml-app-param-tier app) :json)
      (%rebuild-param-drawer app))
    (%set-status app (format nil "LLM route -> ~A (~A)" (%active-llm-base-url app) (%ml-active-llm-model app)))
    r))

(defun ml-app-set-llm-model (app model)
  "Select the target model ID sent to the active LLM route on APP."
  (when (and (stringp model) (plusp (length model)))
    (setf (%ml-active-llm-model app) model)
    (when (and (slot-boundp app 'w-model-cycle) (%w-model-cycle app))
      (setf (ui-value (%w-model-cycle app)) model))
    (when (eq (ml-app-param-tier app) :json)
      (%rebuild-param-drawer app))
    (%set-status app (format nil "LLM model -> ~A" model))
    model))

(defun ml-app-set-reasoning-effort (app effort)
  "Set Caldera/Basalt reasoning_effort on APP ('auto', 'none', 'low', 'medium', 'high', 'xhigh', or 'max')."
  (let ((eff (if (member effort '("auto" "none" "low" "medium" "high" "xhigh" "max") :test #'string-equal)
                 (string-downcase effort)
                 "auto")))
    (setf (getf (ml-app-llm-params app) :reasoning-effort) eff)
    (when (and (slot-boundp app 'w-effort-cycle) (%w-effort-cycle app))
      (setf (ui-value (%w-effort-cycle app)) eff))
    (%rebuild-param-drawer app)
    (%set-edu app (find-param-spec :reasoning-effort :llm))
    (%set-status app (format nil "Reasoning effort -> ~A" eff))
    eff))

(defun ml-app-reset-session (app)
  "Rotate the X-Session-Id stickiness key on APP to start a fresh llm-router KV cache lane."
  (let ((sid (%next-session-id)))
    (setf (%ml-session-id app) sid
          (%ml-last-routed-backend app) nil
          (%ml-last-router-sticky app) nil)
    (when (eq (ml-app-param-tier app) :json)
      (%rebuild-param-drawer app))
    (%set-status app (format nil "New sticky session: ~A" sid))
    sid))

(defun ml-app-apply-recommended-defaults (app)
  "Apply the active diffusion model family's recommended steps/CFG/sampler/scheduler to APP."
  (let ((g (diffusion-family-guardrail (%ml-active-diff-model app))))
    (setf (getf (ml-app-image-params app) :steps) (getf g :steps)
          (getf (ml-app-image-params app) :cfg-scale) (getf g :cfg-scale)
          (getf (ml-app-image-params app) :sampler) (getf g :sampler)
          (getf (ml-app-image-params app) :scheduler) (getf g :scheduler))
    (%rebuild-param-drawer app)
    (%set-status app (format nil "Applied ~A defaults (~D steps, CFG ~,1F, ~A/~A)"
                             (getf g :preset) (getf g :steps) (getf g :cfg-scale)
                             (getf g :sampler) (getf g :scheduler)))
    g))

;;; ---------------------------------------------------------------------------
;;; 7. Async Worker Dispatch & Mailbox Polling (0 B when idle)
;;; ---------------------------------------------------------------------------

(defun %spawn-bg (app tag fn)
  (let ((inbox (%ml-inbox app)))
    (sb-thread:make-thread
     (lambda ()
       (handler-case
           (let ((res (funcall fn)))
             (async:channel-post inbox (list :ok tag res)))
         (error (e)
           (async:channel-post inbox (list :err tag (princ-to-string e))))))
     :name (format nil "model-lab-~A" tag))))

(defun %apply-fleet-snapshot (app status-ht models-ht)
  (let* ((hosts (and (hash-table-p status-ht) (json:json-field status-ht "hosts")))
         (ch (and (hash-table-p hosts) (json:json-field hosts "chungus2")))
         (bc (and (hash-table-p hosts) (json:json-field hosts "bc250-1"))))
    (when (hash-table-p ch)
      (let* ((gpu (json:json-field (json:json-field ch "telemetry") "gpu"))
             (svcs (json:json-field ch "services"))
             (llm (and (hash-table-p svcs) (json:json-field svcs "llm")))
             (caldera (and (hash-table-p llm) (json:json-field llm "caldera")))
             (avalon (and (hash-table-p llm) (json:json-field llm "avalon")))
             (router (and (hash-table-p llm) (json:json-field llm "router")))
             (rt (or (and (hash-table-p llm) (json:json-field llm "active_runtime")) "caldera"))
             (prof (or (and (hash-table-p llm) (json:json-field llm "active_model")) "caldera:qwen4"))
             (alias (or (and (string-equal rt "caldera") (hash-table-p caldera)
                             (json:json-field caldera "loaded_alias"))
                        (and (hash-table-p avalon) (json:json-field avalon "loaded_alias"))
                        prof))
             (vu (float (or (and (hash-table-p gpu) (json:json-field gpu "vram_used_gib")) 0.0f0) 1.0f0))
             (vt (float (or (and (hash-table-p gpu) (json:json-field gpu "vram_total_gib")) 24.0f0) 1.0f0))
             (tc (and (hash-table-p gpu) (json:json-field gpu "temp_c")))
             (busy (and (hash-table-p llm) (json:json-field llm "busy"))))
        (setf (%ml-active-llm-profile app) prof
              (%ml-active-llm-alias app) alias)
        (setf (led-state (%w-ch-led app)) (cond ((not (json:json-field ch "online")) :err)
                                                (busy :warn)
                                                (t :ok))
              (ui-badge-caption (%w-ch-badge app)) (format nil "chungus2: ~A" prof)
              (vram-gauge-ratio (%w-ch-vram app)) (if (plusp vt) (/ vu vt) 0.0f0)
              (vram-gauge-caption (%w-ch-vram app)) (if tc
                                                        (format nil "~,1F/~,0FG ~,0FC" vu vt (float tc 1.0f0))
                                                        (format nil "~,1F/~,0FG" vu vt)))
        ;; Update llm-router multi-node badge & discovered models/backends (chungus2 + cachy)
        (when (hash-table-p router)
          (let* ((r-on (not (null (json:json-field router "online"))))
                 (avail (or (json:json-field router "available_backends") 0))
                 (tot (or (json:json-field router "total_backends") 0))
                 (rmods (json:json-field router "models"))
                 (rbes (json:json-field router "backends"))
                 (node-parts nil))
            (when (vectorp rmods)
              (let ((ms (loop for m across rmods when (stringp m) collect m)))
                (when ms (setf (%ml-router-models app) ms))))
            (when (vectorp rbes)
              (loop for rb across rbes
                    when (hash-table-p rb) do
                      (let ((bname (or (json:json-field rb "name") "?"))
                            (burl (json:json-field rb "url"))
                            (bavail (json:json-field rb "available"))
                            (blbl (or (json:json-field rb "switchyard_label") ""))
                            (bmods (json:json-field rb "models")))
                        (when (string-equal bname "cachy")
                          (when (and (stringp burl) (plusp (length burl)))
                            (setf (%ml-cachy-url app) (format nil "~A/v1" (%strip-slash burl))))
                          (when (and (vectorp bmods) (plusp (length bmods)) (stringp (aref bmods 0)))
                            (setf (%ml-cachy-alias app) (aref bmods 0))))
                        (push (if bavail
                                  bname
                                  (format nil "~A:~A" bname (if (plusp (length blbl)) blbl "OFF")))
                              node-parts))))
            (let ((caption (if r-on
                               (format nil "Router ~D/~D (~{~A~^,~})" avail tot (nreverse node-parts))
                               "Router: OFF")))
              (setf (led-state (%w-router-led app)) (cond ((not r-on) :err)
                                                          ((< avail tot) :warn)
                                                          (t :ok))
                    (ui-badge-caption (%w-router-badge app)) caption))))
        (%sync-model-cycle app)))
    (when (hash-table-p bc)
      (let* ((gpu (json:json-field (json:json-field bc "telemetry") "gpu"))
             (svcs (json:json-field bc "services"))
             (diff (and (hash-table-p svcs) (json:json-field svcs "diffusion")))
             (audio (and (hash-table-p diff) (json:json-field diff "audio")))
             (dmod (or (and (hash-table-p diff) (json:json-field diff "active_model")) "z_image_turbo-Q4_K"))
             (vu (float (or (and (hash-table-p gpu) (json:json-field gpu "vram_used_gib")) 0.0f0) 1.0f0))
             (vt (float (or (and (hash-table-p gpu) (json:json-field gpu "vram_total_gib")) 8.0f0) 1.0f0))
             (tc (and (hash-table-p gpu) (json:json-field gpu "temp_c")))
             (busy (and (hash-table-p diff) (json:json-field diff "busy")))
             (kok-ok (and (hash-table-p audio) (json:json-field audio "kokoro_tts_online")))
             (wh-ok (and (hash-table-p audio) (json:json-field audio "whisper_stt_online"))))
        (setf (%ml-active-diff-model app) dmod)
        (setf (led-state (%w-bc-led app)) (cond ((not (json:json-field bc "online")) :err)
                                                (busy :warn)
                                                (t :ok))
              (ui-badge-caption (%w-bc-badge app)) (format nil "bc250-1: ~A" dmod)
              (vram-gauge-ratio (%w-bc-vram app)) (if (plusp vt) (/ vu vt) 0.0f0)
              (vram-gauge-caption (%w-bc-vram app)) (if tc
                                                        (format nil "~,1F/~,0FG ~,0FC" vu vt (float tc 1.0f0))
                                                        (format nil "~,1F/~,0FG" vu vt))
              (ui-badge-caption (%w-audio-badge app))
              (format nil "Kokoro:~A | Whisper:~A" (if kok-ok "OK" "OFF") (if wh-ok "OK" "OFF")))))
    ;; Update switcher cycle options from live /v1/fleet/models
    (when (hash-table-p models-ht)
      (let* ((mh (json:json-field models-ht "hosts"))
             (ch-dom (and (hash-table-p mh) (json:json-field (json:json-field mh "chungus2") "domains")))
             (bc-dom (and (hash-table-p mh) (json:json-field (json:json-field mh "bc250-1") "domains"))))
        (when (hash-table-p ch-dom)
          (let* ((lmods (json:json-field (json:json-field ch-dom "llm") "models"))
                 (wfs (json:json-field (json:json-field ch-dom "comfyui") "workflows")))
            (when (vectorp lmods)
              (let ((ids (loop for m across lmods
                               for id = (and (hash-table-p m) (json:json-field m "id"))
                               when (stringp id) collect id)))
                (when ids
                  (setf (%ml-llm-choices app) ids
                        (cycle-options (%w-switch-llm-cycle app)) (mapcar (lambda (s) (cons s s)) ids)
                        (ui-value (%w-switch-llm-cycle app)) (%ml-active-llm-profile app)))))
            (when (vectorp wfs)
              (let ((slugs (loop for w across wfs
                                 for sl = (and (hash-table-p w) (json:json-field w "slug"))
                                 when (stringp sl) collect sl)))
                (when slugs
                  (setf (%ml-comfy-choices app) slugs
                        (cycle-options (%w-switch-wf-cycle app)) (mapcar (lambda (s) (cons s s)) slugs)))))))
        (when (hash-table-p bc-dom)
          (let ((dmods (json:json-field (json:json-field bc-dom "diffusion") "models")))
            (when (vectorp dmods)
              (let ((names (loop for m across dmods
                                 for nm = (and (hash-table-p m) (json:json-field m "name"))
                                 when (stringp nm) collect nm)))
                (when names
                  (setf (%ml-diff-choices app) names
                        (cycle-options (%w-switch-diff-cycle app)) (mapcar (lambda (s) (cons s s)) names)
                        (ui-value (%w-switch-diff-cycle app)) (%ml-active-diff-model app)))))))))
    (%refresh-guardrail-banner app)))

(defun ml-app-refresh-fleet (app &key sync-p)
  "Refresh fleet telemetry and switchable model catalogs from model-ctl."
  (let ((be (%ml-backend app)))
    (if (or sync-p (typep be 'mock-model-lab-backend))
        (handler-case
            (let ((st (ml-fetch-fleet-status be))
                  (mods (ml-fetch-fleet-models be)))
              (%apply-fleet-snapshot app st mods)
              (%set-status app "Fleet synced via model-ctl :8195")
              t)
          (error (e)
            (%set-status app (format nil "Fleet refresh error: ~A" e))
            nil))
        (progn
          (%set-status app "Refreshing fleet via model-ctl...")
          (%spawn-bg app :fleet-refresh
                     (lambda ()
                       (list (ml-fetch-fleet-status be)
                             (ml-fetch-fleet-models be))))
          t))))

(defun ml-app-switch-model (app host domain target &key force sync-p)
  "Request a remote model or workflow switch through model-ctl on HOST/DOMAIN to TARGET."
  (let ((be (%ml-backend app))
        (use-force (or force (%ml-force-switch-p app))))
    (flet ((handle (ok data st)
             (if ok
                 (let ((jid (and (hash-table-p data) (json:json-field data "id")))
                       (jst (and (hash-table-p data) (json:json-field data "status"))))
                   (setf (%ml-active-switch-host app) host
                         (%ml-active-switch-job-id app) jid
                         (%ml-last-switch-poll-rt app) (get-internal-real-time))
                   (setf (ui-label-text (%w-switch-log-lbl app))
                         (format nil "Switch ~A/~A -> ~A [~A] (job ~A)" host domain target (or jst "running") (or jid "-")))
                   (%set-status app (format nil "Switching ~A/~A -> ~A..." host domain target))
                   (when (equal jst "succeeded")
                     (setf (%ml-active-switch-job-id app) nil)
                     (ml-app-refresh-fleet app :sync-p sync-p))
                   t)
                 (let ((err (or (and (hash-table-p data) (json:json-field data "error"))
                                (princ-to-string data))))
                   (setf (ui-label-text (%w-switch-log-lbl app))
                         (format nil "HTTP ~D: ~A" st err))
                   (%set-status app (format nil "Switch refused (HTTP ~D): ~A" st err))
                   nil))))
      (if (or sync-p (typep be 'mock-model-lab-backend))
          (multiple-value-bind (ok data st) (ml-request-switch be host domain target :force use-force)
            (handle ok data st))
          (progn
            (%set-status app (format nil "Requesting switch ~A/~A -> ~A..." host domain target))
            (%spawn-bg app :switch-req
                       (lambda ()
                         (multiple-value-list (ml-request-switch be host domain target :force use-force))))
            t)))))

(defun %apply-llm-result (app res)
  (let* ((txt (or (getf res :text) ""))
         (think (or (getf res :thinking) ""))
         (toks (getf res :tokens))
         (tm (getf res :timings))
         (tps (getf tm :tok-per-sec))
         (cn (getf tm :cache-n))
         (pt (getf tm :prompt-tokens))
         (ct (getf tm :completion-tokens))
         (rnode (getf res :routed-backend))
         (rsticky (getf res :router-sticky))
         (effort (or (getf (ml-app-llm-params app) :reasoning-effort) "auto"))
         (route-part (if rnode
                         (format nil "Node: ~A (~A) | " rnode (or rsticky "ok"))
                         "")))
    (setf (%ml-last-assistant-text app) txt
          (%ml-last-thinking-text app) think
          (%ml-last-routed-backend app) rnode
          (%ml-last-router-sticky app) rsticky
          (%ml-last-timings-str app)
          (format nil "~AModel: ~A | Effort: ~A | Decode: ~A tok/s | Prompt: ~A (KV: ~A) | Out: ~A"
                  route-part
                  (or (getf res :model) (%ml-active-llm-model app))
                  effort
                  (if (numberp tps) (format nil "~,1F" (float tps 1.0f0)) "-")
                  (or pt "-") (or cn "-") (or ct "-")))
    (setf (ui-label-text (%w-text-timings-lbl app)) (%ml-last-timings-str app)
          (ui-label-text (%w-text-ctx-lbl app))
          (format nil "Session: ~A | Route: ~A | Effort: ~A | Prompt: ~A tok | KV Reused: ~A tok | Thinking: ~D chars"
                  (%ml-session-id app) (or rnode (string-downcase (symbol-name (%ml-llm-route app))))
                  effort (or pt 0) (or cn 0) (length think)))
    (xray-set-tokens (%w-xray-view app)
                     (or toks (list (make-ml-token-entry txt 1.0f0))))
    (%set-status app (format nil "LLM reply complete (~D chars~@[, via ~A~])" (length txt) rnode))))

(defun ml-app-send-prompt (app &key prompt prefill sync-p)
  "Send PROMPT (or the composer text) to the active LLM route using the current Parameter Lab settings."
  (let* ((be (%ml-backend app))
         (p (or prompt
                (and (slot-boundp app 'w-text-prompt-in) (ui-value (%w-text-prompt-in app)))
                (%ml-last-user-prompt app)))
         (pf (or prefill
                 (and (slot-boundp app 'w-text-prefill-in) (ui-value (%w-text-prefill-in app)))
                 ""))
         (full-p (if (%ml-attached-context app)
                     (format nil "~A~%~%Attached Context:~%~A" p (%ml-attached-context app))
                     p))
         (msgs (list (list (cons "role" "user") (cons "content" full-p))))
         (model (%ml-active-llm-model app))
         (url (%active-llm-base-url app))
         (sid (%ml-session-id app))
         (params (copy-list (ml-app-llm-params app)))
         (sys (%ml-system-prompt app)))
    (setf (%ml-last-user-prompt app) p)
    (if (or sync-p (typep be 'mock-model-lab-backend))
        (let ((res (ml-run-llm-completion be model msgs params
                                          :system-prompt sys :prefill pf :session-id sid :llm-url url)))
          (%apply-llm-result app res)
          res)
        (progn
          (%set-status app (format nil "Running ~A via ~A (effort ~A, temp ~,2F)..."
                                   model (string-downcase (symbol-name (%ml-llm-route app)))
                                   (or (getf params :reasoning-effort) "auto")
                                   (float (or (getf params :temperature) 0.8f0) 1.0f0)))
          (%spawn-bg app :llm-run
                     (lambda ()
                       (ml-run-llm-completion be model msgs params
                                              :system-prompt sys :prefill pf :session-id sid :llm-url url)))
          t))))

(defun ml-app-run-ab-compare (app &key sync-p)
  "Run the active prompt under Config A (tight temp 0.25) and Config B (exploratory temp 1.05 + DRY 0.8)."
  (let* ((be (%ml-backend app))
         (p (or (and (slot-boundp app 'w-text-prompt-in) (ui-value (%w-text-prompt-in app)))
                (%ml-last-user-prompt app)))
         (msgs (list (list (cons "role" "user") (cons "content" p))))
         (model (%ml-active-llm-model app))
         (url (%active-llm-base-url app))
         (sid (%ml-session-id app))
         (sys (%ml-system-prompt app))
         (pa (copy-list (ml-app-llm-params app)))
         (pb (copy-list (ml-app-llm-params app))))
    (setf (getf pa :temperature) 0.25f0 (getf pa :min-p) 0.08f0 (getf pa :dry-multiplier) 0.0f0
          (getf pb :temperature) 1.05f0 (getf pb :min-p) 0.05f0 (getf pb :dry-multiplier) 0.8f0)
    (flet ((apply-ab (ra rb)
             (setf (%ml-ab-text-a app) (or (getf ra :text) "")
                   (%ml-ab-text-b app) (or (getf rb :text) "")
                   (ui-label-text (%w-ab-a-lbl app)) (%ml-ab-text-a app)
                   (ui-label-text (%w-ab-b-lbl app)) (%ml-ab-text-b app)
                   (%ml-text-subview app) :ab
                   (ui-value (%w-text-subbar app)) :ab
                   (ui-selected-index (%w-text-deck app)) 1)
             (%set-status app "A/B Sampler Compare finished (Config A temp=0.25 vs Config B temp=1.05 DRY=0.8)")))
      (if (or sync-p (typep be 'mock-model-lab-backend))
          (apply-ab (ml-run-llm-completion be model msgs pa :system-prompt sys :session-id sid :llm-url url)
                    (ml-run-llm-completion be model msgs pb :system-prompt sys :session-id sid :llm-url url))
          (progn
            (%set-status app "Running A/B Sampler Compare (Config A then Config B)...")
            (%spawn-bg app :ab-run
                       (lambda ()
                         (list (ml-run-llm-completion be model msgs pa :system-prompt sys :session-id sid :llm-url url)
                               (ml-run-llm-completion be model msgs pb :system-prompt sys :session-id sid :llm-url url))))
            t)))))

(defun %apply-rendered-image (app img seed elapsed-s &optional path)
  (when img
    ;; Previous image becomes Wipe Compare B so before/after wipe works automatically!
    (when (canvas-image-a (%w-img-canvas app))
      (setf (canvas-image-b (%w-img-canvas app)) (canvas-image-a (%w-img-canvas app))))
    (setf (canvas-image-a (%w-img-canvas app)) img
          (canvas-image-a (%w-dir-canvas app)) img
          (%ml-active-image-path app) path)
    (when (integerp seed)
      (setf (getf (ml-app-image-params app) :seed) seed))
    (setf (ui-label-text (%w-img-stats-lbl app))
          (format nil "~Dx~D | steps=~D | CFG=~,1F | seed=~A | ~,1Fs"
                  (image-width img) (image-height img)
                  (or (getf (ml-app-image-params app) :steps) 8)
                  (float (or (getf (ml-app-image-params app) :cfg-scale) 1.0f0) 1.0f0)
                  (or seed -1)
                  (float (or elapsed-s 0.0f0) 1.0f0)))
    (%set-status app (format nil "Render ready (~Dx~D, seed ~A)" (image-width img) (image-height img) (or seed -1)))))

(defun ml-app-queue-render (app &key prompt sync-p)
  "Queue a diffusion render on BC-250 using compiled prompt chips and current Image Lab parameters."
  (let* ((be (%ml-backend app))
         (p (or prompt (%refresh-compiled-prompt app)))
         (params (copy-list (ml-app-image-params app)))
         (neg (%ml-negative-prompt app)))
    (if (or sync-p (typep be 'mock-model-lab-backend))
        (let ((job (ml-submit-image-job be p params :negative-prompt neg)))
          (%apply-rendered-image app (getf job :image) (getf job :seed) (getf job :elapsed-s))
          job)
        (progn
          (%set-status app (format nil "Queuing render on bc250-1 (~Dx~D, ~D steps, CFG ~,1F)..."
                                   (getf params :width) (getf params :height)
                                   (getf params :steps) (float (getf params :cfg-scale) 1.0f0)))
          (%spawn-bg app :diff-submit
                     (lambda ()
                       (ml-submit-image-job be p params :negative-prompt neg)))
          t))))

(defun ml-app-run-xy-sweep (app &key sync-p)
  "Render a 3x3 CFG (1.0 / 3.5 / 7.0) x Steps (4 / 8 / 16) sweep contact sheet in Image Lab."
  (let* ((be (%ml-backend app))
         (p (%refresh-compiled-prompt app))
         (cfgs '(1.0f0 3.5f0 7.0f0))
         (steps-list '(4 8 16)))
    (flet ((build-cells ()
             (let ((vec (make-array 9))
                   (i 0))
               (dolist (st steps-list)
                 (dolist (cfg cfgs)
                   (let ((ps (copy-list (ml-app-image-params app))))
                     (setf (getf ps :steps) st (getf ps :cfg-scale) cfg)
                     (let* ((job (ml-submit-image-job be p ps :negative-prompt (%ml-negative-prompt app)))
                            (img (or (getf job :image)
                                     (%make-mock-generix-image 180 120 :hue-shift (* i 3) :steps st :cfg cfg))))
                       (setf (aref vec i) (vector img (format nil "s=~D c=~,1F" st cfg) cfg st))
                       (incf i)))))
               vec)))
      (if (or sync-p (typep be 'mock-model-lab-backend))
          (let ((cells (build-cells)))
            (setf (canvas-xy-cells (%w-img-canvas app)) cells
                  (canvas-view-mode (%w-img-canvas app)) :xy
                  (%ml-image-subview app) :xy
                  (ui-value (%w-img-subbar app)) :xy)
            (%set-status app "3x3 X/Y Sweep Grid complete - click any cell to load its CFG & Steps")
            cells)
          (progn
            (%set-status app "Running 3x3 CFG x Steps sweep (9 jobs)...")
            (%spawn-bg app :xy-sweep #'build-cells)
            t)))))

(defun ml-app-director-expand (app &key sync-p)
  "Ask the local LLM route to expand the Director rough idea tailored for the active diffusion model family."
  (let* ((be (%ml-backend app))
         (idea (or (and (slot-boundp app 'w-dir-idea-in) (ui-value (%w-dir-idea-in app)))
                   "forgotten lunar observatory made of brass and basalt"))
         (g (diffusion-family-guardrail (%ml-active-diff-model app)))
         (preset (getf g :preset))
         (sys (format nil "Expand the user's rough scene idea into one rich image prompt tailored for ~A. Output only the prompt." preset))
         (model (%ml-active-llm-model app))
         (url (%active-llm-base-url app))
         (sid (%ml-session-id app))
         (params (copy-list (ml-app-llm-params app))))
    (setf (getf params :enable-thinking) nil
          (getf params :reasoning-effort) "none"
          (getf params :max-tokens) 240)
    (flet ((finish (res)
             (let ((expanded (or (getf res :text) idea)))
               (setf (ui-label-text (%w-dir-prompt-lbl app)) expanded)
               (when (%ml-prompt-chips app)
                 (setf (chip-text (first (%ml-prompt-chips app))) expanded)
                 (%refresh-prompt-chips-ui app)
                 (%refresh-compiled-prompt app))
               (%set-status app (format nil "Director expanded prompt for ~A" preset)))))
      (if (or sync-p (typep be 'mock-model-lab-backend))
          (finish (ml-run-llm-completion be model
                                         (list (list (cons "role" "user") (cons "content" idea)))
                                         params :system-prompt sys :session-id sid :llm-url url))
          (progn
            (%set-status app (format nil "Director expanding prompt via ~A..." model))
            (%spawn-bg app :dir-expand
                       (lambda ()
                         (ml-run-llm-completion be model
                                                (list (list (cons "role" "user") (cons "content" idea)))
                                                params :system-prompt sys :session-id sid :llm-url url)))
            t)))))

(defun ml-app-director-render (app &key sync-p)
  "Render the Director's tuned prompt on BC-250."
  (let ((prompt (ui-label-text (%w-dir-prompt-lbl app))))
    (ml-app-queue-render app :prompt prompt :sync-p sync-p)))

(defun ml-app-director-critique (app &key sync-p)
  "Send the latest rendered image to the active vision LLM route for critique and prompt suggestions."
  (let* ((be (%ml-backend app))
         (img (canvas-image-a (%w-img-canvas app)))
         (path (or (%ml-active-image-path app)
                   (when img
                     (let ((p (merge-pathnames "director-critique-src.png" (%resolve-cache-dir))))
                       (ignore-errors (write-rgba-png p (image-rgba img) (image-width img) (image-height img)))
                       p))))
         (prompt (format nil "Critique this image generated from prompt: ~S. Give 2 concise concrete prompt or CFG/steps improvements."
                         (ui-label-text (%w-dir-prompt-lbl app))))
         (model (%ml-active-llm-model app))
         (url (%active-llm-base-url app))
         (sid (%ml-session-id app))
         (params (copy-list (ml-app-llm-params app))))
    (setf (getf params :enable-thinking) nil
          (getf params :reasoning-effort) "none"
          (getf params :max-tokens) 260)
    (flet ((finish (res)
             (setf (ui-label-text (%w-dir-critique-lbl app)) (or (getf res :text) "No critique returned."))
             (%set-status app "Vision critique complete")))
      (if (or sync-p (typep be 'mock-model-lab-backend))
          (finish (ml-run-llm-completion be model
                                         (list (list (cons "role" "user") (cons "content" prompt)))
                                         params :image-path path :session-id sid :llm-url url))
          (progn
            (%set-status app (format nil "Running Vision critique via ~A..." model))
            (%spawn-bg app :dir-critique
                       (lambda ()
                         (ml-run-llm-completion be model
                                                (list (list (cons "role" "user") (cons "content" prompt)))
                                                params :image-path path :session-id sid :llm-url url)))
            t)))))

(defun ml-app-clip-notes (app)
  "Clip the current Model Lab experiment (models, params, prompt, output) as a Markdown Lab Card in SilverBullet Notes."
  (let ((path (clip-lab-card-to-notes
               (format nil "~A ~A" (ml-app-mode app) (%ml-active-llm-profile app))
               (list (cons "Fleet Models"
                           (format nil "- LLM (`chungus2`): `~A` (`~A`)~%- Diffusion (`bc250-1`): `~A`"
                                   (%ml-active-llm-profile app) (%ml-active-llm-alias app)
                                   (%ml-active-diff-model app)))
                     (cons "Prompt" (if (eq (ml-app-mode app) :image)
                                        (%refresh-compiled-prompt app)
                                        (%ml-last-user-prompt app)))
                     (cons "Output / Notes" (if (plusp (length (%ml-last-assistant-text app)))
                                                (%ml-last-assistant-text app)
                                                (ui-label-text (%w-img-stats-lbl app))))
                     (cons "Wire JSON" (format nil "```json~%~A~%```" (%build-wire-json-preview app)))))))
    (%set-status app (format nil "Clipped Lab Card -> ~A" (file-namestring path)))
    path))

;;; ---------------------------------------------------------------------------
;;; 8. Inbox Draining & 0-B Steady-State Poller
;;; ---------------------------------------------------------------------------

(defun %drain-app-inbox (app)
  (let ((msgs (async:channel-drain (%ml-inbox app)))
        (handled nil))
    (dolist (msg msgs)
      (setf handled t)
      (destructuring-bind (kind tag payload) msg
          (if (eq kind :err)
              (%set-status app (format nil "~A error: ~A" tag payload))
              (case tag
                (:fleet-refresh
                 (%apply-fleet-snapshot app (first payload) (second payload))
                 (%set-status app "Fleet synced via model-ctl :8195"))
                (:switch-req
                 (destructuring-bind (ok data st) payload
                   (if ok
                       (let ((jid (and (hash-table-p data) (json:json-field data "id")))
                             (h (and (hash-table-p data) (json:json-field data "host")))
                             (jst (and (hash-table-p data) (json:json-field data "status"))))
                         (setf (%ml-active-switch-host app) h
                               (%ml-active-switch-job-id app) jid
                               (%ml-last-switch-poll-rt app) (get-internal-real-time))
                         (setf (ui-label-text (%w-switch-log-lbl app))
                               (format nil "Switch job ~A on ~A: ~A" (or jid "-") (or h "-") (or jst "running")))
                         (%set-status app (format nil "Switch job ~A running..." (or jid "-"))))
                       (let ((err (or (and (hash-table-p data) (json:json-field data "error"))
                                      (princ-to-string data))))
                         (setf (ui-label-text (%w-switch-log-lbl app)) (format nil "HTTP ~D: ~A" st err))
                         (%set-status app (format nil "Switch refused (HTTP ~D): ~A" st err))))))
                (:switch-poll
                 (let ((jst (and (hash-table-p payload) (json:json-field payload "status")))
                       (logs (and (hash-table-p payload) (json:json-field payload "logs"))))
                   (let ((last-line (if (and (vectorp logs) (plusp (length logs)))
                                        (aref logs (1- (length logs)))
                                        (or jst "running"))))
                     (setf (ui-label-text (%w-switch-log-lbl app))
                           (format nil "[~A] ~A" (or jst "running") last-line)))
                   (when (member jst '("succeeded" "failed") :test #'equal)
                     (setf (%ml-active-switch-job-id app) nil)
                     (%set-status app (format nil "Model switch ~A" jst))
                     (ml-app-refresh-fleet app))))
                (:llm-run (%apply-llm-result app payload))
                (:ab-run
                 (let ((ra (first payload)) (rb (second payload)))
                   (setf (%ml-ab-text-a app) (or (getf ra :text) "")
                         (%ml-ab-text-b app) (or (getf rb :text) "")
                         (ui-label-text (%w-ab-a-lbl app)) (%ml-ab-text-a app)
                         (ui-label-text (%w-ab-b-lbl app)) (%ml-ab-text-b app)
                         (%ml-text-subview app) :ab
                         (ui-value (%w-text-subbar app)) :ab
                         (ui-selected-index (%w-text-deck app)) 1)
                   (%set-status app "A/B Sampler Compare finished")))
                (:diff-submit
                 (let ((jid (getf payload :id)))
                   (if (getf payload :image)
                       (%apply-rendered-image app (getf payload :image) (getf payload :seed) (getf payload :elapsed-s))
                       (progn
                         (setf (%ml-pending-diff-job-id app) jid
                               (%ml-last-diff-poll-rt app) (get-internal-real-time))
                         (%set-status app (format nil "Render job ~A queued on bc250-1..." (or jid "-")))))))
                (:diff-poll
                 (let* ((hist (and (hash-table-p payload) (json:json-field payload "history")))
                        (target-id (%ml-pending-diff-job-id app))
                        (match (when (and (vectorp hist) target-id)
                                 (loop for h across hist
                                       when (and (hash-table-p h) (equal (json:json-field h "id") target-id))
                                         return h))))
                   (when match
                     (setf (%ml-pending-diff-job-id app) nil)
                     (let ((img-url (json:json-field match "image_url"))
                           (seed (json:json-field match "seed"))
                           (el (json:json-field match "elapsed_s")))
                       (if (and (stringp img-url) (plusp (length img-url)))
                           (let ((be (%ml-backend app))
                                 (dest (merge-pathnames (format nil "~A.png" target-id) (%resolve-cache-dir))))
                             (%spawn-bg app :diff-img-fetch
                                        (lambda ()
                                          (ml-fetch-image-file be img-url dest)
                                          (list (load-image-file dest) seed el dest))))
                           (%set-status app (format nil "Render job ~A finished (~A)"
                                                    target-id (json:json-field match "status"))))))))
                (:diff-img-fetch
                 (destructuring-bind (img seed el dest) payload
                   (%apply-rendered-image app img seed el dest)))
                (:xy-sweep
                 (setf (canvas-xy-cells (%w-img-canvas app)) payload
                       (canvas-view-mode (%w-img-canvas app)) :xy
                       (%ml-image-subview app) :xy
                       (ui-value (%w-img-subbar app)) :xy)
                 (%set-status app "3x3 X/Y Sweep Grid complete"))
                (:dir-expand
                 (let ((expanded (or (getf payload :text) "")))
                   (setf (ui-label-text (%w-dir-prompt-lbl app)) expanded)
                   (when (%ml-prompt-chips app)
                     (setf (chip-text (first (%ml-prompt-chips app))) expanded)
                     (%refresh-prompt-chips-ui app)
                     (%refresh-compiled-prompt app))
                   (%set-status app "Director prompt expanded")))
                (:dir-critique
                 (setf (ui-label-text (%w-dir-critique-lbl app)) (or (getf payload :text) ""))
                 (%set-status app "Director Vision critique complete"))
                (:kokoro-speak
                 (%set-status app (format nil "Kokoro audio synthesized -> ~A" (file-namestring payload))))))))
    ;; Periodic background polls ONLY when an async switch or diffusion render is actively pending!
    (let ((now (get-internal-real-time)))
      (when (and (%ml-active-switch-job-id app)
                 (> (- now (%ml-last-switch-poll-rt app)) (* 2 internal-time-units-per-second)))
        (setf (%ml-last-switch-poll-rt app) now)
        (let ((be (%ml-backend app))
              (h (%ml-active-switch-host app))
              (jid (%ml-active-switch-job-id app)))
          (%spawn-bg app :switch-poll (lambda () (ml-poll-switch-job be h jid)))))
      (when (and (%ml-pending-diff-job-id app)
                 (> (- now (%ml-last-diff-poll-rt app)) (* 2 internal-time-units-per-second)))
        (setf (%ml-last-diff-poll-rt app) now)
        (let ((be (%ml-backend app)))
          (%spawn-bg app :diff-poll (lambda () (ml-fetch-image-state be))))))
    handled))

(defun poll-model-lab (session)
  "Drain async worker results for all open Model Lab windows (strictly 0 B when idle)."
  (declare (ignore session))
  (let ((apps *active-model-lab-apps*))
    (when apps
      (dolist (app apps)
        (unless (%ml-closed-p app)
          (%drain-app-inbox app))))))

;;; ---------------------------------------------------------------------------
;;; 9. UI Construction
;;; ---------------------------------------------------------------------------

(defmethod initialize-instance :after ((app model-lab-app) &key)
  (unless (%ml-backend app)
    (setf (%ml-backend app) (or *default-model-lab-backend* (make-instance 'live-model-lab-backend))))
  (pushnew app *active-model-lab-apps*)
  (let* (;; 1. Shared Fleet Bar (backed by model-ctl :8195 + llm-router :18180)
         (router-led (make-instance 'ui-status-led :state :ok))
         (router-badge (make-instance 'ui-badge :surface :sunken-well :caption "Router 2/2 (chungus2,cachy)"
                                      :tooltip "Session-sticky Switchyard-aware llm-router (:18180)"))
         (ch-led (make-instance 'ui-status-led :state :ok))
         (ch-badge (make-instance 'ui-badge :surface :chrome :caption "chungus2: caldera:qwen4"
                                  :tooltip "Active LLM runtime on chungus2 (model-ctl :8195)"))
         (ch-vram (make-instance 'ml-vram-gauge :ratio 0.98f0 :caption "23.6/24G"
                                 :tooltip "chungus2 RX 7900 XTX VRAM - click to open Fleet Switcher"
                                 :on-click (lambda () (%toggle-switcher app))))
         (bc-led (make-instance 'ui-status-led :state :ok))
         (bc-badge (make-instance 'ui-badge :surface :chrome :caption "bc250-1: z_image_turbo-Q4_K"
                                  :tooltip "Active sd-server checkpoint on bc250-1 (Familiar-safe)"))
         (bc-vram (make-instance 'ml-vram-gauge :ratio 0.15f0 :caption "0.7/8G"
                                 :tooltip "bc250-1 GPU VRAM - click to open Fleet Switcher"
                                 :on-click (lambda () (%toggle-switcher app))))
         (audio-badge (make-instance 'ui-badge :surface :sunken-well :caption "Kokoro:OK | Whisper:OK"
                                     :tooltip "bc250-1 sibling speech services"))
         (fleet-bar (ui-toolbar
                      router-led router-badge
                      ch-led ch-badge ch-vram
                      bc-led bc-badge bc-vram
                      audio-badge
                      (ui-btn "Refresh" (lambda () (ml-app-refresh-fleet app))
                              :tooltip "Refresh telemetry and catalogs from model-ctl :8195")
                      (ui-btn "Switch Models" (lambda () (%toggle-switcher app)) :primary t
                              :tooltip "Open Fleet Model Switcher for chungus2 (caldera/avalon/ollama) and bc250-1")))

         ;; 2. Collapsible Fleet Switcher Strip
         (sw-llm (make-instance 'ui-cycle-button :prefix "LLM: "
                                :options (mapcar (lambda (s) (cons s s)) (%ml-llm-choices app))
                                :value (%ml-active-llm-profile app)
                                :tooltip "Cycle chungus2 Caldera / Avalon / Ollama target via llm-switch (right-click back)"))
         (sw-diff (make-instance 'ui-cycle-button :prefix "Diff: "
                                 :options (mapcar (lambda (s) (cons s s)) (%ml-diff-choices app))
                                 :value (%ml-active-diff-model app)
                                 :tooltip "Cycle bc250-1 sd-server checkpoint (right-click back)"))
         (sw-wf (make-instance 'ui-cycle-button :prefix "Comfy: "
                               :options (mapcar (lambda (s) (cons s s)) (%ml-comfy-choices app))
                               :value (%ml-active-comfy-wf app)
                               :tooltip "Cycle chungus2 ComfyUI workflow"))
         (sw-force (ui-btn "Force: OFF"
                           (lambda ()
                             (setf (%ml-force-switch-p app) (not (%ml-force-switch-p app)))
                             (setf (ui-label-text (%w-switch-force-btn app))
                                   (if (%ml-force-switch-p app) "Force: ON" "Force: OFF")
                                   (ui-button-latched-p (%w-switch-force-btn app)) (%ml-force-switch-p app)))
                           :tooltip "Override 409 busy-slot or memory-warning guards"))
         (sw-log (ui-lbl "Fleet Switcher ready (http://192.168.1.104:8195)" :font :mono-small :color-role :muted :weight 1))
         (switch-panel (make-instance 'ui-section-card
                                      :title "FLEET MODEL SWITCHER (model-ctl :8195)"
                                      :visible-p nil
                                      :children
                                      (list (ui-row :padding 0 :gap 4
                                              sw-llm
                                              (ui-btn "Switch LLM"
                                                      (lambda ()
                                                        (ml-app-switch-model app "chungus2" "llm" (ui-value sw-llm)))
                                                      :primary t)
                                              sw-diff
                                              (ui-btn "Switch Diff"
                                                      (lambda ()
                                                        (ml-app-switch-model app "bc250-1" "diffusion" (ui-value sw-diff)))
                                                      :primary t)
                                              sw-wf
                                              (ui-btn "Set WF"
                                                      (lambda ()
                                                        (ml-app-switch-model app "chungus2" "comfyui"
                                                                             (format nil "workflow:~A" (ui-value sw-wf)))))
                                              sw-force)
                                            sw-log)))

         ;; 3. Mode Tabs Bar
         (mode-bar (make-instance 'ui-segmented-bar
                                  :options '((:text . "Text Lab")
                                             (:image . "Image Lab")
                                             (:director . "Director")
                                             (:voice . "Voice Lab"))
                                  :value (ml-app-mode app)
                                  :on-change (lambda (n v) (declare (ignore n)) (ml-app-set-mode app v))
                                  :tooltip "Switch focused workbench mode"))
         (mode-toolbar (ui-toolbar
                         mode-bar
                         (ui-btn "New Window" (lambda ()
                                                (when session:*active-session*
                                                  (session:open-session-tool 'model-lab :existing nil)))
                                 :tooltip "Spawn another Model Lab window for side-by-side tiling")
                         (ui-btn "Clip Lab Card" (lambda () (ml-app-clip-notes app))
                                 :tooltip "Save reproducible Markdown Lab Card to SilverBullet Notes")
                         (ui-btn "Inspect" (lambda () (%inspect-object app))
                                 :tooltip "Inspect live Model Lab CLOS object in Object Inspector")))

         ;; 4A. TEXT LAB MODE
         (route-cycle (make-instance 'ui-cycle-button :prefix "Route: "
                                     :options '((:router . "Router :18180")
                                                (:chungus2 . "chungus2 :18190")
                                                (:cachy . "cachy :18190")
                                                (:ollama . "Ollama :11434"))
                                     :value (%ml-llm-route app)
                                     :on-change (lambda (n v) (declare (ignore n)) (ml-app-set-llm-route app v))
                                     :tooltip "Cycle inference route: session-sticky llm-router, direct chungus2, direct cachy, or Ollama"))
         (model-cycle (make-instance 'ui-cycle-button :prefix "Model: "
                                     :options (mapcar (lambda (s) (cons s s)) (%ml-router-models app))
                                     :value (%ml-active-llm-model app)
                                     :on-change (lambda (n v) (declare (ignore n)) (ml-app-set-llm-model app v))
                                     :tooltip "Cycle model on active route (qwen4-auto balances across chungus2 and cachy)"))
         (effort-cycle (make-instance 'ui-cycle-button :prefix "Effort: "
                                      :options '(("auto" . "auto") ("none" . "none") ("low" . "low")
                                                 ("medium" . "medium") ("high" . "high")
                                                 ("xhigh" . "xhigh") ("max" . "max"))
                                      :value (or (getf (ml-app-llm-params app) :reasoning-effort) "auto")
                                      :on-change (lambda (n v) (declare (ignore n)) (ml-app-set-reasoning-effort app v))
                                      :tooltip "Caldera/Basalt reasoning_effort budget (auto/none/low/medium/high/xhigh/max)"))
         (text-subbar (make-instance 'ui-segmented-bar
                                     :options '((:xray . "Token X-Ray")
                                                (:ab . "A/B Compare")
                                                (:ctx . "Context"))
                                     :value :xray
                                     :on-change (lambda (n v)
                                                  (declare (ignore n))
                                                  (setf (%ml-text-subview app) v
                                                        (ui-selected-index (%w-text-deck app))
                                                        (ecase v (:xray 0) (:ab 1) (:ctx 2))))))
         (xray-view (make-instance 'ml-token-xray-view
                                   :on-branch (lambda (idx word)
                                                (let* ((toks (xray-tokens (%w-xray-view app)))
                                                       (prefix (apply #'concatenate 'string
                                                                      (mapcar #'token-entry-text (subseq toks 0 idx))))
                                                       (new-pf (concatenate 'string prefix word)))
                                                  (setf (ui-value (%w-text-prefill-in app)) new-pf)
                                                  (%set-status app (format nil "Branched at token #~D -> prefill ~S"
                                                                           (1+ idx) new-pf))
                                                  (ml-app-send-prompt app :prefill new-pf)))))
         (xray-color-btn (ui-btn "Shading: ON"
                                 (lambda ()
                                   (let ((nv (not (xray-color-p (%w-xray-view app)))))
                                     (setf (xray-color-p (%w-xray-view app)) nv
                                           (ui-label-text (%w-xray-color-btn app))
                                           (if nv "Shading: ON" "Shading: OFF")
                                           (ui-button-latched-p (%w-xray-color-btn app)) nv)))
                                 :latched t :tooltip "Shade tokens by probability confidence"))
         (text-timings-lbl (ui-lbl (%ml-last-timings-str app) :font :mono-small :color-role :muted))
         (text-ctx-lbl (make-instance 'ui-wrapped-label
                                      :text "Context Anatomy: send a prompt to inspect token counts and Avalon KV cache reuse."
                                      :font :mono-small :color-role :well))
         (text-prefill-in (make-instance 'ui-text-input :value "" :weight 1
                                         :tooltip "Assistant Prefill: force exact starting words of the reply"))
         (ab-a-lbl (make-instance 'ui-wrapped-label :text (%ml-ab-text-a app) :font :ui :color-role :well))
         (ab-b-lbl (make-instance 'ui-wrapped-label :text (%ml-ab-text-b app) :font :ui :color-role :well))
         (text-deck (make-instance 'ui-deck :selected-index 0 :weight 1
                                   :children
                                   (list
                                    ;; Page 0: X-Ray
                                    (ui-col :padding 0 :gap 4 :weight 1
                                      xray-view
                                      text-timings-lbl)
                                    ;; Page 1: A/B Compare
                                    (ui-row :padding 0 :gap 6 :weight 1
                                      (make-instance 'ui-section-card :title "CONFIG A (temp 0.25 | min_p 0.08)" :weight 1 :well-body-p t
                                                     :children (list ab-a-lbl))
                                      (make-instance 'ui-section-card :title "CONFIG B (temp 1.05 | DRY 0.80)" :weight 1 :well-body-p t
                                                     :children (list ab-b-lbl)))
                                    ;; Page 2: Context Anatomy + Assistant Prefill
                                    (make-instance 'ui-section-card :title "CONTEXT ANATOMY & ASSISTANT PREFILL" :weight 1 :well-body-p t
                                                   :children
                                                   (list text-ctx-lbl
                                                         (ui-row :padding 0 :gap 4
                                                           (ui-lbl "Prefill:" :font :mono-small)
                                                           text-prefill-in
                                                           (ui-btn "Continue" (lambda () (ml-app-send-prompt app)) :primary t)))))))
         (text-prompt-in (make-instance 'ui-text-input :value (%ml-last-user-prompt app) :weight 1
                                        :tooltip "Prompt for Text Lab"))
         (text-page (ui-col :padding 4 :gap 6 :weight 1
                      (ui-row :padding 0 :gap 4
                        route-cycle
                        model-cycle
                        effort-cycle
                        (ui-btn "New Sticky" (lambda () (ml-app-reset-session app))
                                :tooltip "Rotate X-Session-Id to open a fresh llm-router KV cache lane"))
                      (ui-row :padding 0 :gap 4
                        text-subbar
                        xray-color-btn
                        (ui-btn "+ Buffer" (lambda ()
                                             (multiple-value-bind (bname btxt) (%active-workbench-buffer-text)
                                               (if btxt
                                                   (progn
                                                     (setf (%ml-attached-context app) btxt)
                                                     (%set-status app (format nil "Attached Workbench buffer: ~A (~D chars)" bname (length btxt))))
                                                   (%set-status app "No active Workbench buffer found"))))
                                :tooltip "Attach active Super-Workbench buffer to prompt context")
                        (ui-btn "Keep on Shelf" (lambda ()
                                                  (if (%keep-on-shelf (%ml-last-assistant-text app))
                                                      (%set-status app "Pinned assistant reply to Object Shelf")
                                                      (%set-status app "Nothing to pin yet")))
                                :tooltip "Pin last reply to Generix Object Shelf")
                        (ui-btn "Send -> Image" (lambda ()
                                                  (let ((txt (%ml-last-assistant-text app)))
                                                    (when (and (plusp (length txt)) (%ml-prompt-chips app))
                                                      (setf (chip-text (first (%ml-prompt-chips app))) txt)
                                                      (%refresh-prompt-chips-ui app)
                                                      (%refresh-compiled-prompt app)))
                                                  (ml-app-set-mode app :image)
                                                  (%set-status app "Sent reply into Image Lab Subject chip"))
                                :tooltip "Pipe LLM output straight into Image Lab prompt"))
                      text-deck
                      (ui-row :padding 0 :gap 4
                        text-prompt-in
                        (ui-btn "Send" (lambda () (ml-app-send-prompt app)) :primary t)
                        (ui-btn "Run A/B" (lambda () (ml-app-run-ab-compare app))
                                :tooltip "Compare Config A vs Config B side by side"))))

         ;; 4B. IMAGE LAB MODE
         (img-guard-lbl (make-instance 'ui-wrapped-label :text "z_image_turbo-Q4_K [z-image-turbo] - Keep CFG ~1.0, 8 steps."
                                       :font :mono-small :color-role :accent :weight 1))
         (img-subbar (make-instance 'ui-segmented-bar
                                    :options '((:single . "Single Canvas")
                                               (:xy . "X/Y Sweep Grid")
                                               (:wipe . "Wipe Compare"))
                                    :value :single
                                    :on-change (lambda (n v)
                                                 (declare (ignore n))
                                                 (setf (%ml-image-subview app) v
                                                       (canvas-view-mode (%w-img-canvas app)) v))))
         (img-chips-row (ui-row :padding 0 :gap 4))
         (img-compiled-lbl (make-instance 'ui-wrapped-label :text "" :font :mono-small :color-role :well))
         (img-extra-in (make-instance 'ui-text-input :value "" :weight 1
                                      :tooltip "Optional extra prompt text appended after enabled chips"
                                      :on-change (lambda (n v)
                                                   (declare (ignore n v))
                                                   (%refresh-compiled-prompt app))))
         (img-canvas (make-instance 'ml-image-canvas-view
                                    :on-xy-select (lambda (idx cell)
                                                    (declare (ignore idx))
                                                    (let ((cfg (aref cell 2))
                                                          (st (aref cell 3)))
                                                      (setf (getf (ml-app-image-params app) :cfg-scale) cfg
                                                            (getf (ml-app-image-params app) :steps) st
                                                            (canvas-image-a (%w-img-canvas app)) (aref cell 0))
                                                      (%rebuild-param-drawer app)
                                                      (%set-status app (format nil "Loaded XY cell: ~D steps, CFG ~,1F" st cfg))))))
         (img-stats-lbl (ui-lbl "Ready | bc250-1 :8190 | Click chips above to isolate prompt parts" :font :mono-small :color-role :muted))
         (image-page (ui-col :padding 4 :gap 5 :weight 1
                       (ui-row :padding 2 :gap 6
                         img-guard-lbl
                         (ui-btn "Apply Defaults" (lambda () (ml-app-apply-recommended-defaults app))
                                 :tooltip "Set recommended steps/CFG/sampler/scheduler for active model family"))
                       (ui-row :padding 0 :gap 4
                         img-subbar
                         (ui-btn "Render (BC-250)" (lambda () (ml-app-queue-render app)) :primary t)
                         (ui-btn "Run 3x3 Sweep" (lambda () (ml-app-run-xy-sweep app))
                                 :tooltip "Render a 3x3 CFG x Steps contact sheet"))
                       (make-instance 'ui-section-card :title "PROMPT ANATOMY (Click chips to mute/unmute)" :well-body-p t
                                      :children (list img-chips-row img-compiled-lbl
                                                      (ui-row :padding 0 :gap 4
                                                        (ui-lbl "Extra:" :font :mono-small)
                                                        img-extra-in)))
                       img-canvas
                       img-stats-lbl
                       (ui-toolbar
                         (ui-lbl "Pipelines:" :font :mono-small :color-role :muted)
                         (ui-btn "<- Shelf Swatch"
                                 (lambda ()
                                   (let ((hex (%find-shelf-color-hex)))
                                     (if hex
                                         (progn
                                           (setf (ui-value (%w-img-extra-in app))
                                                 (format nil "dominant color palette ~A" hex))
                                           (%refresh-compiled-prompt app)
                                           (%set-status app (format nil "Injected Object Shelf swatch ~A into prompt" hex)))
                                         (%set-status app "No color swatch pinned on Object Shelf yet"))))
                                 :tooltip "Inject active Object Shelf color swatch into prompt")
                         (ui-btn "-> Keep on Shelf"
                                 (lambda ()
                                   (let ((im (canvas-image-a (%w-img-canvas app))))
                                     (if (and im (%keep-on-shelf im))
                                         (%set-status app "Pinned active render to Object Shelf")
                                         (%set-status app "Render an image first to pin on Object Shelf")))))
                         (ui-btn "-> Critique (Director)"
                                 (lambda ()
                                   (ml-app-set-mode app :director)
                                   (ml-app-director-critique app))
                                 :tooltip "Send active render to Director Vision Critique on chungus2"))))

         ;; 4C. MULTIMODAL DIRECTOR MODE
         (dir-idea-in (make-instance 'ui-text-input
                                     :value "forgotten lunar observatory built of brass and basalt, amber lantern glow"
                                     :weight 1))
         (dir-prompt-lbl (make-instance 'ui-wrapped-label
                                        :text "Click [1. Expand Prompt] to tailor this idea for the active diffusion model."
                                        :font :ui :color-role :well))
         (dir-critique-lbl (make-instance 'ui-wrapped-label
                                          :text "Click [3. Critique Render] after rendering to inspect the PNG with chungus2 Vision."
                                          :font :ui :color-role :well))
         (dir-canvas (make-instance 'ml-image-canvas-view :weight 1))
         (director-page (ui-col :padding 4 :gap 6 :weight 1
                          (ui-toolbar
                            (ui-lbl "Idea:" :font :mono-small)
                            dir-idea-in
                            (ui-btn "1. Expand (LLM)" (lambda () (ml-app-director-expand app)) :primary t)
                            (ui-btn "2. Render (BC-250)" (lambda () (ml-app-director-render app)))
                            (ui-btn "3. Critique (Vision)" (lambda () (ml-app-director-critique app))))
                          (ui-row :padding 0 :gap 6 :weight 1
                            (ui-col :padding 0 :gap 6 :weight 1
                              (make-instance 'ui-section-card :title "MODEL-TUNED PROMPT (LLM)" :well-body-p t :weight 1
                                             :children (list dir-prompt-lbl))
                              (make-instance 'ui-section-card :title "VISION CRITIQUE (LLM)" :well-body-p t :weight 1
                                             :children (list dir-critique-lbl)))
                            (make-instance 'ui-section-card :title "LIVE RENDER VIEWPORT (bc250-1)" :weight 1
                                           :children (list dir-canvas)))))

         ;; 4D. VOICE LAB MODE (Kokoro Blender + Whisper)
         (voice-spec-lbl (ui-lbl "Blend Spec: af_bella(2)+af_heart(1)  |  bc250-1 Kokoro :8880" :font :mono-small :color-role :accent))
         (voice-text-in (make-instance 'ui-text-input
                                       :value "Welcome to Generix Model Lab. Local fleet telemetry is nominal."
                                       :weight 1))
         (voice-page (ui-col :padding 4 :gap 6 :weight 1
                       (make-instance 'ui-section-card :title "KOKORO VOICE BLENDER (bc250-1 :8880)" :well-body-p t
                                      :children
                                      (list voice-spec-lbl
                                            (ui-row :padding 0 :gap 6
                                              (ui-lbl "af_bella weight:" :min-w 120)
                                              (make-instance 'ui-slider :min 0 :max 5 :value 2 :weight 1
                                                             :action (lambda (n)
                                                                       (setf (%ml-voice-bella-w app) (ui-value n))
                                                                       (%refresh-voice-spec app))))
                                            (ui-row :padding 0 :gap 6
                                              (ui-lbl "af_heart weight:" :min-w 120)
                                              (make-instance 'ui-slider :min 0 :max 5 :value 1 :weight 1
                                                             :action (lambda (n)
                                                                       (setf (%ml-voice-heart-w app) (ui-value n))
                                                                       (%refresh-voice-spec app))))
                                            (ui-row :padding 0 :gap 4
                                              voice-text-in
                                              (ui-btn "Audition (Kokoro)"
                                                      (lambda ()
                                                        (let ((be (%ml-backend app))
                                                              (txt (ui-value voice-text-in))
                                                              (spec (%refresh-voice-spec app)))
                                                          (%set-status app (format nil "Synthesizing with ~A..." spec))
                                                          (%spawn-bg app :kokoro-speak
                                                                     (lambda () (ml-speak-kokoro be txt spec)))))
                                                      :primary t))))))

         (mode-deck (make-instance 'ui-deck :selected-index 0 :weight 1
                                   :children (list text-page image-page director-page voice-page)))

         ;; 5. Shared Right-Hand Self-Teaching Parameter Lab Drawer
         (tier-bar (make-instance 'ui-segmented-bar
                                  :options '((:simple . "Simple") (:lab . "Lab") (:json . "JSON"))
                                  :value :simple
                                  :on-change (lambda (n v) (declare (ignore n)) (ml-app-set-param-tier app v))
                                  :tooltip "Simple essentials | All Lab knobs | Live wire JSON"))
         (param-box (ui-col :padding 4 :gap 4))
         (edu-title (ui-lbl "min_p (Dynamic Probability Floor)" :font :mono-small :color-role :accent))
         (edu-body (make-instance 'ui-wrapped-label
                                  :text "Click or adjust any parameter knob to see what it does, practical sweet spots, and live wire JSON."
                                  :font :mono-small :color-role :well))
         (param-drawer (ui-col :padding 4 :gap 4 :min-w 260
                         (ui-row :padding 0 :gap 4
                           (ui-lbl "PARAMS" :font :mono-small :color-role :accent :weight 1)
                           tier-bar)
                         (ui-scroll param-box :weight 1 :auto-hide-p t)
                         (make-instance 'ui-section-card :title "FIELD GUIDE" :well-body-p t
                                        :children (list edu-title edu-body))))

         ;; 6. Split Pane + Footer Status Bar
         (split (make-instance 'ui-split-pane :orientation :horizontal :ratio 0.68f0 :weight 1
                               :children (list mode-deck param-drawer)))
         (status-lbl (ui-lbl "Model Lab ready | Press Refresh or Switch Models to query model-ctl :8195"
                             :font :mono-small :color-role :well :weight 1)))

    ;; Save widget references
    (setf (%w-router-led app) router-led
          (%w-router-badge app) router-badge
          (%w-ch-led app) ch-led
          (%w-ch-badge app) ch-badge
          (%w-ch-vram app) ch-vram
          (%w-bc-led app) bc-led
          (%w-bc-badge app) bc-badge
          (%w-bc-vram app) bc-vram
          (%w-audio-badge app) audio-badge
          (%w-switch-panel app) switch-panel
          (%w-switch-llm-cycle app) sw-llm
          (%w-switch-diff-cycle app) sw-diff
          (%w-switch-wf-cycle app) sw-wf
          (%w-switch-force-btn app) sw-force
          (%w-switch-log-lbl app) sw-log
          (%w-mode-bar app) mode-bar
          (%w-mode-deck app) mode-deck
          (%w-route-cycle app) route-cycle
          (%w-model-cycle app) model-cycle
          (%w-effort-cycle app) effort-cycle
          (%w-text-subbar app) text-subbar
          (%w-text-deck app) text-deck
          (%w-xray-view app) xray-view
          (%w-xray-color-btn app) xray-color-btn
          (%w-text-prompt-in app) text-prompt-in
          (%w-text-prefill-in app) text-prefill-in
          (%w-text-timings-lbl app) text-timings-lbl
          (%w-text-ctx-lbl app) text-ctx-lbl
          (%w-ab-a-lbl app) ab-a-lbl
          (%w-ab-b-lbl app) ab-b-lbl
          (%w-img-guard-lbl app) img-guard-lbl
          (%w-img-subbar app) img-subbar
          (%w-img-chips-row app) img-chips-row
          (%w-img-compiled-lbl app) img-compiled-lbl
          (%w-img-extra-in app) img-extra-in
          (%w-img-canvas app) img-canvas
          (%w-img-stats-lbl app) img-stats-lbl
          (%w-dir-idea-in app) dir-idea-in
          (%w-dir-prompt-lbl app) dir-prompt-lbl
          (%w-dir-critique-lbl app) dir-critique-lbl
          (%w-dir-canvas app) dir-canvas
          (%w-voice-spec-lbl app) voice-spec-lbl
          (%w-voice-text-in app) voice-text-in
          (%w-tier-bar app) tier-bar
          (%w-param-box app) param-box
          (%w-edu-title app) edu-title
          (%w-edu-body app) edu-body
          (%w-status-lbl app) status-lbl)

    (ui-attach (ui-app-root app)
      (ui-col :padding 0 :gap 0
        fleet-bar
        switch-panel
        mode-toolbar
        split
        (ui-status-bar status-lbl)))

    (%refresh-prompt-chips-ui app)
    (%refresh-compiled-prompt app)
    (%refresh-guardrail-banner app)
    (ml-app-set-mode app (ml-app-mode app))
    ;; Kick off initial fleet sync automatically when live (or sync when mock)
    (ml-app-refresh-fleet app)))

(defun %toggle-switcher (app)
  (let ((nv (not (%ml-switcher-open-p app))))
    (setf (%ml-switcher-open-p app) nv
          (ui-visible-p (%w-switch-panel app)) nv)
    (ui-invalidate (ui-app-root app) :layout t)
    (ui-repair-root (ui-app-root app))))

(defmethod win:app-window-closing :before ((app model-lab-app) w)
  (setf (%ml-closed-p app) t
        *active-model-lab-apps* (remove app *active-model-lab-apps*))
  (when (eq w *model-lab-window*)
    (setf *model-lab-window* nil)))

;;; ---------------------------------------------------------------------------
;;; 10. Desktop Application, Commands, Poller & Tier 2 Self-Check
;;; ---------------------------------------------------------------------------

(define-application model-lab (:title "Model Lab" :default-activity :dev)
  "Unified local AI workbench: Text Lab (Token X-Ray, A/B), Image Lab (Chips, X/Y Sweep, Wipe), Director, Voice, and Fleet model-ctl."
  (make-instance 'model-lab-app))

(defun %open-model-lab-in-mode (mode)
  (let* ((old *model-lab-window*)
         (win (session:open-session-tool 'model-lab :existing old)))
    (when win
      (setf *model-lab-window* win)
      (let ((app (win:native-window-app win)))
        (when (and (typep app 'model-lab-app) mode)
          (ml-app-set-mode app mode))))
    win))

(define-command open-model-lab ((object presentation-object)) ()
  "Open Generix Model Lab (or focus the existing window)."
  (declare (ignore object))
  (%open-model-lab-in-mode nil))

(define-command open-model-lab-text ((object presentation-object)) ()
  "Open Generix Model Lab focused on Text Lab."
  (declare (ignore object))
  (%open-model-lab-in-mode :text))

(define-command open-model-lab-image ((object presentation-object)) ()
  "Open Generix Model Lab focused on Image Lab."
  (declare (ignore object))
  (%open-model-lab-in-mode :image))

(define-command open-model-lab-director ((object presentation-object)) ()
  "Open Generix Model Lab focused on Multimodal Director (Text <-> Image)."
  (declare (ignore object))
  (%open-model-lab-in-mode :director))

(session:register-session-poller :model-lab 'poll-model-lab)

(defun model-lab-package-self-check ()
  "Headless invariant check for Tier 2 worker precompilation before live hot-load."
  (let* ((*default-model-lab-backend* (make-instance 'mock-model-lab-backend))
         (app (make-instance 'model-lab-app :backend *default-model-lab-backend*)))
    (unwind-protect
         (progn
           (ml-app-set-reasoning-effort app "medium")
           (ml-app-send-prompt app :sync-p t)
           (ml-app-run-ab-compare app :sync-p t)
           (ml-app-set-mode app :image)
           (ml-app-apply-recommended-defaults app)
           (ml-app-queue-render app :sync-p t)
           (ml-app-run-xy-sweep app :sync-p t)
           (ml-app-set-param-tier app :json)
           (ml-app-set-mode app :director)
           (ml-app-director-expand app :sync-p t)
           (ml-app-director-critique app :sync-p t)
           (assert (plusp (length (xray-tokens (%w-xray-view app)))))
           (assert (equal "chungus2" (%ml-last-routed-backend app)))
           (assert (canvas-image-a (%w-img-canvas app)))
           (assert (= 9 (length (canvas-xy-cells (%w-img-canvas app)))))
           (list :ok t :app :model-lab :version (model-lab-package-version)))
      (setf (%ml-closed-p app) t
            *active-model-lab-apps* (remove app *active-model-lab-apps*)))))
