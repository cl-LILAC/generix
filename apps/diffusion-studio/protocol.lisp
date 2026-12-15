;;;; Generix Diffusion Studio — CLOS presentation models, backend protocol,
;;;; preconfigured fleet endpoints, and live REPL-editable prompt/size presets.

(defpackage #:generix.diffusion-studio
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme #:generix.image)
  (:local-nicknames (#:agent #:generix.agentic)
                    (#:async #:generix.async)
                    (#:json #:generix.json)
                    (#:img #:generix.image)
                    (#:imgstudio #:generix.image-studio)
                    (#:notif #:generix.notifications)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:fp #:generix.front-panel))
  (:export
   ;; Presentation models
   #:diffusion-endpoint #:make-diffusion-endpoint
   #:endpoint-id #:endpoint-name #:endpoint-kind #:endpoint-base-url #:endpoint-default-workflow
   #:*default-diffusion-endpoints* #:find-diffusion-endpoint
   #:diffusion-job #:make-diffusion-job
   #:job-id #:job-status #:job-mode #:job-endpoint-id #:job-model
   #:job-prompt #:job-negative-prompt #:job-width #:job-height
   #:job-steps #:job-cfg-scale #:job-sampler #:job-scheduler #:job-seed
   #:job-denoising-strength #:job-src-image-path #:job-image-path
   #:job-remote-image-url #:job-elapsed-s #:job-error-text #:job-created-at
   #:generated-image #:make-generated-image
   #:gen-image-job #:gen-image-image #:gen-image-path #:gen-image-thumb
   #:generated-image-ensure-loaded #:make-thumbnail-image
   #:lora-spec #:make-lora-spec #:lora-name #:lora-weight #:lora-snippet
   ;; Live REPL-editable presets
   #:*diffusion-style-chips*
   #:*diffusion-anchor-chips*
   #:*diffusion-size-presets*
   #:*diffusion-default-samplers*
   #:*diffusion-default-schedulers*
   #:*diffusion-default-workflows*
   #:diffusion-append-snippet #:diffusion-append-lora
   ;; Backend protocol & implementations
   #:image-gen-backend-protocol
   #:diff-fetch-info #:diff-fetch-state #:diff-submit-job
   #:diff-cancel-queued #:diff-delete-job #:diff-fetch-image-file
   #:bc250-playground-backend #:sd-a1111-backend #:comfyui-workflow-backend #:mock-diffusion-backend
   #:backend-endpoint #:backend-base-url #:backend-timeout #:backend-sync-p
   #:*diffusion-backend*
   ;; Testable codec / protocol helpers
   #:base64-encode-octets #:base64-decode-string
   #:diffusion-json-encode
   #:bc250-build-job-payload #:bc250-parse-sd-info #:bc250-parse-state
   #:*comfy-workflows-dir* #:comfyui-list-workflows #:comfyui-build-workflow
   #:mock-complete-next-job #:mock-complete-all-jobs #:mock-backend-queue #:mock-backend-history
   #:make-procedural-diffusion-image
   ;; Persistent local state, notes clipping & REPL sweep helper
   #:*diffusion-cache-dir* #:resolve-diffusion-cache-dir
   #:*diffusion-state-path* #:resolve-diffusion-state-path
   #:*diffusion-notes-directory* #:resolve-diffusion-notes-directory #:*diffusion-open-note-fn*
   #:diffusion-local-state #:make-diffusion-local-state
   #:diff-state-endpoint-id #:diff-state-last-params #:diff-state-history
   #:load-diffusion-state #:save-diffusion-state
   #:format-generation-markdown #:clip-generation-to-notes
   #:diffusion-batch-sweep
   ;; Desktop application & cross-app handoff
   #:diffusion-studio #:diffusion-studio-app
   #:open-diffusion-studio #:poll-diffusion-studio
   #:send-image-to-diffusion-img2img
   #:diff-app-backend #:diff-app-endpoint #:diff-app-mode
   #:diff-app-info #:diff-app-queue #:diff-app-history #:diff-app-gallery
   #:diff-app-selected-image #:diff-app-src-image-path #:diff-app-workflow
   #:diff-app-prompt #:diff-app-negative-prompt
   #:diff-app-width #:diff-app-height #:diff-app-steps #:diff-app-cfg-scale
   #:diff-app-sampler #:diff-app-scheduler #:diff-app-seed
   #:diff-app-denoising-strength #:diff-app-batch-count
   #:diff-app-select-endpoint #:diff-app-set-mode #:diff-app-refresh
   #:diff-app-apply-style-chip #:diff-app-apply-anchor-chip #:diff-app-apply-lora
   #:diff-app-set-size #:diff-app-swap-size
   #:diff-app-queue-render #:diff-app-cancel-queued #:diff-app-delete-selected
   #:diff-app-select-image #:diff-app-load-settings #:diff-app-reuse-seed
   #:diff-app-send-to-img2img #:diff-app-copy-prompt #:diff-app-clip-notes
   #:diff-app-open-in-viewer #:diff-app-present-to-agent #:diff-app-inspect
   #:diff-app-capture-screenshot-source #:diff-app-set-source-image))

(in-package #:generix.diffusion-studio)

;;; ---------------------------------------------------------------------------
;;; 1. Time & Formatting Helpers
;;; ---------------------------------------------------------------------------

(defconstant +unix-epoch-offset+ 2208988800
  "Seconds between Common Lisp universal time (1900-01-01) and Unix epoch (1970-01-01).")

(defun diff-now-unix ()
  "Current Unix timestamp in integer seconds."
  (max 0 (- (get-universal-time) +unix-epoch-offset+)))

(defun diff-format-iso-date (&optional (ut (get-universal-time)))
  "Format universal time UT as YYYY-MM-DD."
  (multiple-value-bind (sec min hr day month year) (decode-universal-time ut)
    (declare (ignore sec min hr))
    (format nil "~4,'0D-~2,'0D-~2,'0D" year month day)))

(defun diff-format-timestamp (&optional (ut (get-universal-time)))
  (multiple-value-bind (sec min hr day month year) (decode-universal-time ut)
    (format nil "~4,'0D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D" year month day hr min sec)))

(defun %trim-ws (text)
  (string-trim '(#\Space #\Tab #\Newline #\Return) (or text "")))

(defun %truncate-str (text max-len)
  (let ((s (or text "")))
    (if (<= (length s) max-len)
        s
        (concatenate 'string (subseq s 0 (max 1 (- max-len 3))) "..."))))

;;; ---------------------------------------------------------------------------
;;; 2. CLOS Domain Presentation Models
;;; ---------------------------------------------------------------------------

(defclass diffusion-endpoint ()
  ((id :initarg :id :initform "bc250-playground" :accessor endpoint-id)
   (name :initarg :name :initform "BC-250 Playground (:8190)" :accessor endpoint-name)
   (kind :initarg :kind :initform :bc250-playground :accessor endpoint-kind)
   (base-url :initarg :base-url :initform "http://192.168.1.67:8190" :accessor endpoint-base-url)
   (default-workflow :initarg :default-workflow :initform "01-z-image-turbo" :accessor endpoint-default-workflow))
  (:documentation "A configured image generation endpoint (:bc250-playground, :sd-a1111, :comfyui, :mock)."))

(defun make-diffusion-endpoint (&rest initargs)
  (apply #'make-instance 'diffusion-endpoint initargs))

(defvar *default-diffusion-endpoints*
  (list (make-diffusion-endpoint
         :id "bc250-playground"
         :name "BC-250 Playground (:8190)"
         :kind :bc250-playground
         :base-url "http://192.168.1.67:8190")
        (make-diffusion-endpoint
         :id "bc250-sd"
         :name "BC-250 sd-server (:8189)"
         :kind :sd-a1111
         :base-url "http://192.168.1.67:8189")
        (make-diffusion-endpoint
         :id "chungus2-comfy"
         :name "Chungus2 ComfyUI (:8188)"
         :kind :comfyui
         :base-url "http://192.168.1.104:8188"
         :default-workflow "01-z-image-turbo"))
  "Preconfigured fleet diffusion endpoints. Editable live from the Generix REPL.")

(defun find-diffusion-endpoint (id &optional (endpoints *default-diffusion-endpoints*))
  "Locate a DIFFUSION-ENDPOINT by string or symbol ID."
  (let ((key (if (symbolp id) (string-downcase (symbol-name id)) (princ-to-string id))))
    (find key endpoints :key #'endpoint-id :test #'string-equal)))

(defclass lora-spec ()
  ((name :initarg :name :initform "" :accessor lora-name)
   (weight :initarg :weight :initform 0.8f0 :accessor lora-weight)
   (snippet :initarg :snippet :initform nil :accessor lora-snippet))
  (:documentation "A LoRA adapter specification with prompt trigger snippet <lora:NAME:WEIGHT>."))

(defmethod initialize-instance :after ((spec lora-spec) &key)
  (unless (lora-name spec) (setf (lora-name spec) ""))
  (unless (numberp (lora-weight spec)) (setf (lora-weight spec) 0.8f0))
  (when (or (null (lora-snippet spec)) (zerop (length (lora-snippet spec))))
    (setf (lora-snippet spec)
          (format nil "<lora:~A:~,1F>" (lora-name spec) (float (lora-weight spec) 1.0f0)))))

(defun make-lora-spec (name &key (weight 0.8f0) snippet)
  (make-instance 'lora-spec :name name :weight weight :snippet snippet))

(defclass diffusion-job ()
  ((id :initarg :id :initform "" :accessor job-id)
   (status :initarg :status :initform :queued :accessor job-status)
   (mode :initarg :mode :initform :txt2img :accessor job-mode)
   (endpoint-id :initarg :endpoint-id :initform "bc250-playground" :accessor job-endpoint-id)
   (model :initarg :model :initform "" :accessor job-model)
   (prompt :initarg :prompt :initform "" :accessor job-prompt)
   (negative-prompt :initarg :negative-prompt :initform "" :accessor job-negative-prompt)
   (width :initarg :width :initform 832 :accessor job-width)
   (height :initarg :height :initform 640 :accessor job-height)
   (steps :initarg :steps :initform 24 :accessor job-steps)
   (cfg-scale :initarg :cfg-scale :initform 6.5f0 :accessor job-cfg-scale)
   (sampler :initarg :sampler :initform "euler_a" :accessor job-sampler)
   (scheduler :initarg :scheduler :initform "karras" :accessor job-scheduler)
   (seed :initarg :seed :initform -1 :accessor job-seed)
   (denoising-strength :initarg :denoising-strength :initform 0.65f0 :accessor job-denoising-strength)
   (src-image-path :initarg :src-image-path :initform nil :accessor job-src-image-path)
   (image-path :initarg :image-path :initform nil :accessor job-image-path)
   (remote-image-url :initarg :remote-image-url :initform nil :accessor job-remote-image-url)
   (elapsed-s :initarg :elapsed-s :initform 0.0f0 :accessor job-elapsed-s)
   (error-text :initarg :error-text :initform nil :accessor job-error-text)
   (created-at :initarg :created-at :initform (diff-now-unix) :accessor job-created-at))
  (:documentation "A queued, running, completed, failed, or cancelled diffusion render job."))

(defmethod initialize-instance :after ((job diffusion-job) &key)
  (unless (job-id job) (setf (job-id job) ""))
  (unless (job-prompt job) (setf (job-prompt job) ""))
  (unless (job-negative-prompt job) (setf (job-negative-prompt job) ""))
  (unless (job-model job) (setf (job-model job) ""))
  (unless (integerp (job-width job)) (setf (job-width job) 832))
  (unless (integerp (job-height job)) (setf (job-height job) 640))
  (unless (integerp (job-steps job)) (setf (job-steps job) 24))
  (unless (numberp (job-cfg-scale job)) (setf (job-cfg-scale job) 6.5f0))
  (unless (integerp (job-seed job)) (setf (job-seed job) -1))
  (unless (numberp (job-denoising-strength job)) (setf (job-denoising-strength job) 0.65f0))
  (unless (numberp (job-elapsed-s job)) (setf (job-elapsed-s job) 0.0f0)))

(defun make-diffusion-job (&rest initargs)
  (apply #'make-instance 'diffusion-job initargs))

(defclass generated-image ()
  ((job :initarg :job :initform nil :accessor gen-image-job)
   (image :initarg :image :initform nil :accessor gen-image-image)
   (path :initarg :path :initform nil :accessor gen-image-path)
   (thumb :initarg :thumb :initform nil :accessor gen-image-thumb))
  (:documentation "A finished rendered image presentation with lazy-decoded GENERIX-IMAGE and cached thumbnail."))

(defun make-generated-image (&rest initargs)
  (apply #'make-instance 'generated-image initargs))

(defun make-thumbnail-image (source &key (max-w 108) (max-h 64))
  "Create a crisp downscaled GENERIX-IMAGE thumbnail from SOURCE using nearest/box sampling."
  (when (typep source 'generix-image)
    (let* ((sw (image-width source))
           (sh (image-height source))
           (scale (min 1.0d0 (/ max-w (max 1 sw)) (/ max-h (max 1 sh))))
           (dw (max 4 (round (* sw scale))))
           (dh (max 4 (round (* sh scale)))))
      (if (and (= dw sw) (= dh sh))
          source
          (let* ((src (image-rgba source))
                 (dst (make-array (* 4 dw dh) :element-type '(unsigned-byte 8))))
            (dotimes (y dh)
              (let ((sy (min (1- sh) (floor (* y sh) dh))))
                (dotimes (x dw)
                  (let* ((sx (min (1- sw) (floor (* x sw) dw)))
                         (si (* 4 (+ sx (* sy sw))))
                         (di (* 4 (+ x (* y dw)))))
                    (setf (aref dst di) (aref src si)
                          (aref dst (+ di 1)) (aref src (+ si 1))
                          (aref dst (+ di 2)) (aref src (+ si 2))
                          (aref dst (+ di 3)) (aref src (+ si 3)))))))
            (make-generix-image dw dh dst
                                :path (image-path source)
                                :format (image-format source)
                                :name (format nil "~A [thumb]" (image-name source))))))))

(defun generated-image-ensure-loaded (gen-img)
  "Lazily load GEN-IMG's GENERIX-IMAGE from disk if needed and build its thumbnail."
  (when gen-img
    (let ((p (or (gen-image-path gen-img)
                 (and (gen-image-job gen-img) (job-image-path (gen-image-job gen-img))))))
      (when (and p (null (gen-image-path gen-img)))
        (setf (gen-image-path gen-img) p))
      (when (and (null (gen-image-image gen-img)) p (probe-file p))
        (handler-case
            (let ((decoded (load-image-file p)))
              (setf (gen-image-image gen-img) decoded))
          (error () nil)))
      (when (and (gen-image-image gen-img) (null (gen-image-thumb gen-img)))
        (setf (gen-image-thumb gen-img) (make-thumbnail-image (gen-image-image gen-img)))))
    (gen-image-image gen-img)))

;;; ---------------------------------------------------------------------------
;;; 3. Presentations, Object Inspector & Agentic Serialization
;;; ---------------------------------------------------------------------------

(define-presentation-type diffusion-endpoint (presentation-object)
  "A configured local or LAN image generation backend endpoint.")

(define-presentation-type diffusion-job (presentation-object)
  "A diffusion render job with prompt, seed, sampler, and status metadata.")

(define-presentation-type generated-image (presentation-object)
  "A finished generated image with cached pixels, thumbnail, and render job provenance.")

(define-presentation-type lora-spec (presentation-object)
  "A LoRA adapter weight specification and prompt trigger snippet.")

(defmethod present-object ((ep diffusion-endpoint))
  (values 'diffusion-endpoint
          (format nil "~A [~A ~A]" (endpoint-name ep) (endpoint-kind ep) (endpoint-base-url ep))))

(defmethod present-object ((job diffusion-job))
  (values 'diffusion-job
          (format nil "[~A] #~A (~Dx~D seed ~D) ~A"
                  (string-upcase (symbol-name (job-status job)))
                  (job-id job) (job-width job) (job-height job) (job-seed job)
                  (%truncate-str (job-prompt job) 48))))

(defmethod present-object ((gi generated-image))
  (let ((job (gen-image-job gi)))
    (values 'generated-image
            (if job
                (format nil "Render #~A (~Dx~D seed ~D): ~A"
                        (job-id job) (job-width job) (job-height job) (job-seed job)
                        (%truncate-str (job-prompt job) 44))
                (format nil "Generated Image (~A)" (or (gen-image-path gi) "in-memory"))))))

(defmethod present-object ((spec lora-spec))
  (values 'lora-spec (lora-snippet spec)))

(defmethod inspect-object ((ep diffusion-endpoint) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "ID               ~A" (endpoint-id ep))
          (format nil "Name             ~A" (endpoint-name ep))
          (format nil "Kind             ~S" (endpoint-kind ep))
          (format nil "Base URL         ~A" (endpoint-base-url ep))
          (format nil "Default Workflow ~A" (or (endpoint-default-workflow ep) "(none)")))))

(defmethod inspect-object ((job diffusion-job) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (remove nil
      (list (format nil "Job ID           ~A" (job-id job))
            (format nil "Status / Mode    ~S / ~S" (job-status job) (job-mode job))
            (format nil "Endpoint / Model ~A / ~A" (job-endpoint-id job) (job-model job))
            (format nil "Dimensions       ~D x ~D" (job-width job) (job-height job))
            (format nil "Steps / CFG      ~D / ~,2F" (job-steps job) (float (job-cfg-scale job) 1.0f0))
            (format nil "Sampler / Sched  ~A / ~A" (job-sampler job) (job-scheduler job))
            (format nil "Seed             ~D" (job-seed job))
            (when (eq (job-mode job) :img2img)
              (format nil "Denoise / Source ~,2F / ~A"
                      (float (job-denoising-strength job) 1.0f0)
                      (or (job-src-image-path job) "(none)")))
            (format nil "Elapsed          ~,2Fs" (float (job-elapsed-s job) 1.0f0))
            (format nil "Local PNG        ~A" (or (job-image-path job) "(not cached)"))
            (when (job-remote-image-url job)
              (format nil "Remote URL       ~A" (job-remote-image-url job)))
            (when (job-error-text job)
              (format nil "Error            ~A" (job-error-text job)))
            (format nil "Prompt           ~A" (job-prompt job))
            (when (plusp (length (job-negative-prompt job)))
              (format nil "Negative         ~A" (job-negative-prompt job)))))))

(defmethod inspect-object ((gi generated-image) (body generix.apps::item-list))
  (let ((job (gen-image-job gi))
        (im (gen-image-image gi)))
    (generix.apps::show-rows body
      (remove nil
        (list (format nil "Path             ~A" (or (gen-image-path gi) "(in-memory)"))
              (when im (format nil "Loaded Pixels    ~Dx~D (~:D B)"
                               (image-width im) (image-height im) (length (image-rgba im))))
              (when job (format nil "Job ID / Model   ~A / ~A" (job-id job) (job-model job)))
              (when job (format nil "Settings         ~Dx~D · ~D steps · CFG ~,1F · ~A/~A · seed ~D"
                                (job-width job) (job-height job) (job-steps job)
                                (float (job-cfg-scale job) 1.0f0)
                                (job-sampler job) (job-scheduler job) (job-seed job)))
              (when job (format nil "Elapsed          ~,2Fs" (float (job-elapsed-s job) 1.0f0)))
              (when job (format nil "Prompt           ~A" (job-prompt job)))
              (when (and job (plusp (length (job-negative-prompt job))))
                (format nil "Negative         ~A" (job-negative-prompt job))))))))

(defmethod inspect-object ((spec lora-spec) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "LoRA Name        ~A" (lora-name spec))
          (format nil "Weight           ~,2F" (float (lora-weight spec) 1.0f0))
          (format nil "Prompt Snippet   ~A" (lora-snippet spec)))))

(defmethod agent:serialize-for-agent ((ep diffusion-endpoint) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :diffusion-endpoint (endpoint-name ep)
    :fields (agent:context-fields
             "ID" (endpoint-id ep)
             "Kind" (symbol-name (endpoint-kind ep))
             "Base URL" (endpoint-base-url ep)
             "Default Workflow" (endpoint-default-workflow ep))))

(defmethod agent:serialize-for-agent ((job diffusion-job) &key (detail-level :standard))
  (agent:make-context-packet :diffusion-job
    (format nil "Diffusion Job #~A (~A)" (job-id job) (job-status job))
    :fields (agent:context-fields
             "Job ID" (job-id job)
             "Status" (symbol-name (job-status job))
             "Mode" (symbol-name (job-mode job))
             "Endpoint" (job-endpoint-id job)
             "Model" (job-model job)
             "Dimensions" (format nil "~Dx~D" (job-width job) (job-height job))
             "Steps" (job-steps job)
             "CFG" (format nil "~,2F" (float (job-cfg-scale job) 1.0f0))
             "Sampler" (job-sampler job)
             "Scheduler" (job-scheduler job)
             "Seed" (job-seed job)
             "Denoising" (when (eq (job-mode job) :img2img)
                           (format nil "~,2F" (float (job-denoising-strength job) 1.0f0)))
             "Source Image" (job-src-image-path job)
             "Image Path" (job-image-path job)
             "Elapsed" (format nil "~,2Fs" (float (job-elapsed-s job) 1.0f0)))
    :body (unless (eq detail-level :brief)
            (format nil "Prompt: ~A~@[~%Negative: ~A~]"
                    (job-prompt job)
                    (when (plusp (length (job-negative-prompt job)))
                      (job-negative-prompt job))))
    :language "markdown"))

(defmethod agent:serialize-for-agent ((gi generated-image) &key (detail-level :standard))
  (let ((job (gen-image-job gi)))
    (agent:make-context-packet :generated-image
      (if job
          (format nil "Render #~A (~Dx~D seed ~D)" (job-id job) (job-width job) (job-height job) (job-seed job))
          (format nil "Generated Image ~A" (or (gen-image-path gi) "")))
      :fields (agent:context-fields
               "Image Path" (and (gen-image-path gi) (namestring (gen-image-path gi)))
               "Job ID" (and job (job-id job))
               "Mode" (and job (symbol-name (job-mode job)))
               "Model" (and job (job-model job))
               "Dimensions" (and job (format nil "~Dx~D" (job-width job) (job-height job)))
               "Steps" (and job (job-steps job))
               "CFG" (and job (format nil "~,2F" (float (job-cfg-scale job) 1.0f0)))
               "Sampler" (and job (format nil "~A / ~A" (job-sampler job) (job-scheduler job)))
               "Seed" (and job (job-seed job))
               "Elapsed" (and job (format nil "~,2Fs" (float (job-elapsed-s job) 1.0f0))))
      :body (when (and job (not (eq detail-level :brief)))
              (format nil "Prompt: ~A~@[~%Negative: ~A~]"
                      (job-prompt job)
                      (when (plusp (length (job-negative-prompt job)))
                        (job-negative-prompt job))))
      :language "markdown")))

(defmethod agent:serialize-for-agent ((spec lora-spec) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :lora-spec (lora-name spec)
    :fields (agent:context-fields
             "Name" (lora-name spec)
             "Weight" (format nil "~,2F" (float (lora-weight spec) 1.0f0))
             "Snippet" (lora-snippet spec))))

;;; ---------------------------------------------------------------------------
;;; 4. Live REPL-Editable Presets (Style, Anchor, Size, Sampler, Scheduler)
;;; ---------------------------------------------------------------------------

(defvar *diffusion-style-chips*
  '(("Painterly RPG"   . "painterly RPG illustration, rich gouache brushwork, warm rim lighting, atmospheric depth, detailed environment")
    ("Cinematic Photo" . "cinematic 35mm film still, natural depth of field, subtle film grain, dramatic chiaroscuro lighting, sharp focus")
    ("Chroma Litho"    . "chroma lithograph editorial print, archival ivory paper, charcoal ink linework, vermilion cobalt amber spot color register")
    ("Pixel Art"       . "crisp 16-bit pixel art, clean pixel clusters, limited vibrant palette, sharp silhouette, dithering"))
  "Alist of (LABEL . PROMPT-SNIPPET) style chips. Editable live from the Workbench REPL.")

(defvar *diffusion-anchor-chips*
  '(("+ Sandy" . "sandy, expressive character portrait, warm freckles, windswept hair, signature amber scarf, consistent face")
    ("+ Lyra"  . "lyra, poised adventurer, cobalt cloak with brass clasp, sharp emerald eyes, braided hair, consistent face"))
  "Alist of (LABEL . CHARACTER-ANCHOR-SNIPPET) chips. Add or edit character anchors live from the REPL.")

(defvar *diffusion-size-presets*
  '((832  . 640)
    (896  . 512)
    (1024 . 1024)
    (640  . 832)
    (768  . 1024)
    (512  . 512))
  "List of (WIDTH . HEIGHT) resolution preset pairs. Editable live from the REPL.")

(defvar *diffusion-default-samplers*
  '("euler_a" "euler" "dpm++2m" "dpm++2s_a" "heun" "lcm" "ddim")
  "Default sampler choices shown before live /api/sd-info discovery.")

(defvar *diffusion-default-schedulers*
  '("karras" "discrete" "exponential" "ays" "sgm_uniform" "simple")
  "Default scheduler choices shown before live /api/sd-info discovery.")

(defvar *diffusion-default-workflows*
  '("01-z-image-turbo" "02-z-image-gguf" "03-sdxl-lora" "04-qwen-image-lora")
  "Default saved ComfyUI API workflow template names.")

(defun diffusion-append-snippet (prompt snippet)
  "Cleanly append SNIPPET to PROMPT separated by \", \" without duplicating exact substrings."
  (let ((base (%trim-ws prompt))
        (add (%trim-ws snippet)))
    (cond
      ((zerop (length add)) base)
      ((zerop (length base)) add)
      ((search (string-downcase add) (string-downcase base)) base)
      ((char= (char base (1- (length base))) #\,)
       (format nil "~A ~A" base add))
      (t (format nil "~A, ~A" base add)))))

(defun diffusion-append-lora (prompt lora-or-name &key (weight 0.8f0))
  "Append a <lora:NAME:WEIGHT> tag to PROMPT (updating weight or avoiding duplicates cleanly)."
  (let* ((spec (if (typep lora-or-name 'lora-spec)
                   lora-or-name
                   (make-lora-spec (princ-to-string lora-or-name) :weight weight)))
         (tag (lora-snippet spec))
         (base (%trim-ws prompt)))
    (cond
      ((zerop (length (lora-name spec))) base)
      ((zerop (length base)) tag)
      ((search (string-downcase (format nil "<lora:~A:" (lora-name spec)))
               (string-downcase base))
       base)
      (t (format nil "~A ~A" base tag)))))

;;; ---------------------------------------------------------------------------
;;; 5. Image Generation Backend Protocol
;;; ---------------------------------------------------------------------------

(define-protocol image-gen-backend-protocol
  "Unified CLOS protocol for persistent queue/gallery diffusion backends (BC-250 Playground, sd-server/A1111, ComfyUI workflows, Mock)."
  (:generic diff-fetch-info (backend)
   "Return info plist (:online-p :model :loras :samplers :schedulers :workflows :status-text).")
  (:generic diff-fetch-state (backend)
   "Return (VALUES QUEUE-JOBS HISTORY-JOBS) as lists of DIFFUSION-JOB instances.")
  (:generic diff-submit-job (backend params &key batch-count)
   "Submit a render job from PARAMS plist with BATCH-COUNT (1..12); return list of submitted DIFFUSION-JOBs.")
  (:generic diff-cancel-queued (backend &optional job-id)
   "Cancel queued render jobs (or specific JOB-ID); return boolean success.")
  (:generic diff-delete-job (backend job-id)
   "Delete render JOB-ID from server/local history; return boolean success.")
  (:generic diff-fetch-image-file (backend job cache-dir)
   "Ensure JOB's finished PNG is cached inside CACHE-DIR and return its local pathname or NIL."))

(defvar *diffusion-backend* nil
  "Optional default backend override (e.g. a MOCK-DIFFUSION-BACKEND for offline/headless use).")
