;;;; Generix Diffusion Studio — Native Motif/CDE × Chroma Lithograph darkroom,
;;;; persistent render queue & gallery, txt2img/img2img controls, Style/Anchor/LoRA
;;;; chips, Screenshot/File Browser handoff, SilverBullet Notes clipping, and
;;;; strictly 0 B steady-state idle allocation.

(in-package #:generix.diffusion-studio)

;;; ---------------------------------------------------------------------------
;;; 1. Global App State & Cross-App Helpers
;;; ---------------------------------------------------------------------------

(defvar *active-diffusion-apps* nil)
(defvar *diffusion-window* nil)
(defvar *initial-diffusion-backend* nil)
(defvar *initial-diffusion-endpoint* nil)

(defun %copy-to-clipboard (text)
  (let ((s session:*active-session*))
    (generix.hal:copy-clipboard-text (and s (session:session-backend s)) text)))

(defun %inspect-diff-object (obj)
  (when (and obj session:*active-session*)
    (when (find-command 'open-inspector)
      (ignore-errors (invoke-command 'open-inspector nil)))
    (when (find-command 'inspect-anything)
      (ignore-errors (invoke-command 'inspect-anything obj)))
    obj))

(defun %push-render-toast (app job)
  "Fire a native Generix desktop notification toast when a background render finishes."
  (when (and job (fboundp 'notif:push-notification))
    (let ((image (gethash (job-id job) (%diff-gallery-by-id app)))
          (summary (format nil "Render Complete (#~A)" (job-id job)))
          (body (format nil "~Dx~D · ~A · ~,1Fs — ~A"
                        (job-width job) (job-height job)
                        (job-sampler job) (float (job-elapsed-s job) 1.0f0)
                        (%truncate-str (job-prompt job) 42))))
      (ignore-errors
        (notif:push-notification
         :app-name "Diffusion Studio"
         :summary summary
         :body body
         :urgency :normal
         :timeout-ms 5500
         ;; Another endpoint may have a render with the same ID.
         :action-fn (lambda () (diff-app-select-image app image)))))))

(defun %sync-backend-p (backend)
  (and (typep backend 'mock-diffusion-backend) (backend-sync-p backend)))

(defun %endpoint-short-label (ep)
  (case (endpoint-kind ep)
    (:bc250-playground "BC-250 :8190")
    (:sd-a1111 "sd-server :8189")
    (:comfyui "ComfyUI :8188")
    (:mock "Mock Darkroom")
    (otherwise (endpoint-name ep))))

(defun %build-endpoint-options (endpoints extra-endpoint)
  (let ((eps (copy-list endpoints)))
    (when (and extra-endpoint
               (not (find (endpoint-id extra-endpoint) eps :key #'endpoint-id :test #'string-equal)))
      (setf eps (append eps (list extra-endpoint))))
    (values (mapcar (lambda (ep) (cons (endpoint-id ep) (%endpoint-short-label ep))) eps)
            eps)))

(defun %make-cycle-options (strings)
  (mapcar (lambda (s) (cons s s)) strings))

(defun %format-denoise-str (val)
  (format nil "~,2F" (float val 1.0f0)))

(defun %format-cfg-str (val)
  (format nil "~,1F" (float val 1.0f0)))

;;; ---------------------------------------------------------------------------
;;; 2. Diffusion Studio Application Class
;;; ---------------------------------------------------------------------------

(defclass diffusion-studio-app (ui-window-app)
  ((backend :initarg :backend :initform nil :accessor diff-app-backend)
   (endpoint :initarg :endpoint :initform nil :accessor diff-app-endpoint)
   (endpoints :initform nil :accessor %diff-endpoints)
   (state :initarg :state :initform nil :accessor diff-app-state)
   (cache-dir :initarg :cache-dir :initform nil :accessor %diff-cache-dir)
   ;; Live backend metadata & queue/gallery state
   (info :initform nil :accessor diff-app-info)
   (queue :initform nil :accessor diff-app-queue)
   (history :initform nil :accessor diff-app-history)
   (gallery :initform nil :accessor diff-app-gallery)
   (gallery-owner :initform nil :accessor %diff-gallery-owner)
   (gallery-by-id :initform (make-hash-table :test 'equal) :accessor %diff-gallery-by-id)
   (seen-statuses :initform (make-hash-table :test 'equal) :reader %diff-seen-statuses)
   (selected-image :initform nil :accessor diff-app-selected-image)
   ;; Form / darkroom generation state
   (mode :initarg :mode :initform :txt2img :accessor diff-app-mode)
   (prompt :initarg :prompt :initform "" :accessor diff-app-prompt)
   (negative-prompt :initarg :negative-prompt :initform "blurry, watermark, lowres"
                    :accessor diff-app-negative-prompt)
   (width :initarg :width :initform 832 :accessor diff-app-width)
   (height :initarg :height :initform 640 :accessor diff-app-height)
   (steps :initarg :steps :initform 24 :accessor diff-app-steps)
   (cfg-scale :initarg :cfg-scale :initform 6.5f0 :accessor diff-app-cfg-scale)
   (sampler :initarg :sampler :initform "euler_a" :accessor diff-app-sampler)
   (scheduler :initarg :scheduler :initform "karras" :accessor diff-app-scheduler)
   (seed :initarg :seed :initform -1 :accessor diff-app-seed)
   (denoising-strength :initarg :denoising-strength :initform 0.65f0
                       :accessor diff-app-denoising-strength)
   (batch-count :initarg :batch-count :initform 1 :accessor diff-app-batch-count)
   (workflow :initarg :workflow :initform "01-z-image-turbo" :accessor diff-app-workflow)
   (src-image-path :initarg :src-image-path :initform nil :accessor diff-app-src-image-path)
   ;; Async worker coordination (0 B when idle)
   (inbox :initform (async:make-async-channel) :reader diff-app-inbox)
   (poll-seq :initform 0 :accessor %diff-poll-seq)
   (loading-p :initform nil :accessor %diff-loading-p)
   (closed-p :initform nil :accessor %diff-closed-p)
   ;; Widget references
   (endpoint-bar :accessor %diff-endpoint-bar)
   (model-badge :accessor %diff-model-badge)
   (status-badge :accessor %diff-status-badge)
   (mode-bar :accessor %diff-mode-bar)
   (img2img-box :accessor %diff-img2img-box)
   (src-label :accessor %diff-src-label)
   (denoise-slider :accessor %diff-denoise-slider)
   (denoise-label :accessor %diff-denoise-label)
   (prompt-input :accessor %diff-prompt-input)
   (neg-input :accessor %diff-neg-input)
   (lora-row :accessor %diff-lora-row)
   (width-input :accessor %diff-width-input)
   (height-input :accessor %diff-height-input)
   (workflow-row :accessor %diff-workflow-row)
   (workflow-btn :accessor %diff-workflow-btn)
   (sampler-btn :accessor %diff-sampler-btn)
   (scheduler-btn :accessor %diff-scheduler-btn)
   (steps-label :accessor %diff-steps-label)
   (cfg-label :accessor %diff-cfg-label)
   (batch-label :accessor %diff-batch-label)
   (seed-input :accessor %diff-seed-input)
   (queue-led :accessor %diff-queue-led)
   (queue-label :accessor %diff-queue-label)
   (hero-viewport :accessor %diff-hero-viewport)
   (meta-prompt-lbl :accessor %diff-meta-prompt-lbl)
   (meta-stats-lbl :accessor %diff-meta-stats-lbl)
   (gallery-hdr :accessor %diff-gallery-hdr)
   (gallery-grid :accessor %diff-gallery-grid)
   (footer-status :accessor %diff-footer-status))
  (:default-initargs :title "Diffusion Studio")
  (:documentation "Native Common Lisp Diffusion Studio darkroom, queue, and gallery application."))

(defmethod win:app-title ((app diffusion-studio-app))
  (declare (ignore app))
  "Diffusion Studio")

(defun %diff-set-footer (app text)
  (setf (ui-label-text (%diff-footer-status app)) (or text "")))

(defun %diff-read-form-params (app)
  "Sync live widget text fields back into APP slots and return a submission PARAMS plist."
  (let* ((prompt (ui-value (%diff-prompt-input app)))
         (neg (ui-value (%diff-neg-input app)))
         (w (max 64 (min 2048 (%ensure-integer (ui-value (%diff-width-input app)) (diff-app-width app)))))
         (h (max 64 (min 2048 (%ensure-integer (ui-value (%diff-height-input app)) (diff-app-height app)))))
         (seed (%ensure-integer (ui-value (%diff-seed-input app)) -1)))
    (setf (diff-app-prompt app) prompt
          (diff-app-negative-prompt app) neg
          (diff-app-width app) w
          (diff-app-height app) h
          (diff-app-seed app) seed)
    (list :mode (diff-app-mode app)
          :prompt prompt
          :negative-prompt neg
          :width w
          :height h
          :steps (diff-app-steps app)
          :cfg-scale (diff-app-cfg-scale app)
          :sampler (diff-app-sampler app)
          :scheduler (diff-app-scheduler app)
          :seed seed
          :denoising-strength (diff-app-denoising-strength app)
          :src-image-path (diff-app-src-image-path app)
          :workflow (diff-app-workflow app)
          :batch (diff-app-batch-count app))))

(defun %sync-cancel-buttons (app)
  "Show the scope of the backend operation used by both cancellation controls."
  (multiple-value-bind (label hint)
      (typecase (diff-app-backend app)
        (sd-a1111-backend
         (values "Interrupt server" "Request interruption of the server's current render"))
        (mock-diffusion-backend
         (values "Clear queue" "Cancel all waiting mock jobs. Keep the running job."))
        (t
         (values "Clear server queue" "Cancel all waiting jobs on this server, including other users' jobs")))
    (dolist (id '(:diff-btn-cancel :diff-strip-cancel))
      (let ((button (ui-find-node (ui-app-root app) id)))
        (setf (ui-label-text button) label
              (ui-button-hint button) hint)))))

(defun %diff-sync-form-widgets (app)
  "Push APP's current parameter slots into all left-column UI controls."
  (setf (ui-value (%diff-mode-bar app)) (diff-app-mode app)
        (ui-visible-p (%diff-img2img-box app)) (eq (diff-app-mode app) :img2img)
        (ui-value (%diff-prompt-input app)) (or (diff-app-prompt app) "")
        (ui-value (%diff-neg-input app)) (or (diff-app-negative-prompt app) "")
        (ui-value (%diff-width-input app)) (format nil "~D" (diff-app-width app))
        (ui-value (%diff-height-input app)) (format nil "~D" (diff-app-height app))
        (ui-value (%diff-seed-input app)) (format nil "~D" (diff-app-seed app))
        (ui-value (%diff-sampler-btn app)) (diff-app-sampler app)
        (ui-value (%diff-scheduler-btn app)) (diff-app-scheduler app)
        (ui-value (%diff-workflow-btn app)) (diff-app-workflow app)
        (ui-label-text (%diff-steps-label app)) (format nil "~D" (diff-app-steps app))
        (ui-label-text (%diff-cfg-label app)) (%format-cfg-str (diff-app-cfg-scale app))
        (ui-label-text (%diff-batch-label app)) (format nil "~D" (diff-app-batch-count app))
        (ui-value (%diff-denoise-slider app)) (max 10 (min 100 (round (* 100 (diff-app-denoising-strength app)))))
        (ui-label-text (%diff-denoise-label app)) (%format-denoise-str (diff-app-denoising-strength app))
        (ui-label-text (%diff-src-label app))
        (let ((p (diff-app-src-image-path app)))
          (if (and p (plusp (length (namestring p))))
              (format nil "Source: ~A" (file-namestring (pathname p)))
              "Source: (none — choose Screenshot, File, or Render)")))
  (ui-invalidate (%diff-img2img-box app) :layout t)
  (let ((ep (diff-app-endpoint app)))
    (setf (ui-visible-p (%diff-workflow-row app))
          (and ep (eq (endpoint-kind ep) :comfyui)))
    (ui-invalidate (%diff-workflow-row app) :layout t)))

(defun %diff-rebuild-lora-chips (app loras)
  "Rebuild the dynamic LoRA chip row from LORA-SPEC list."
  (let ((row (%diff-lora-row app)))
    (if (null loras)
        (ui-rebuild-children row
          (list (make-instance 'ui-label :text "(no LoRAs discovered)" :font :mono-small :color-role :muted)))
        (let ((btns (loop for spec in loras
                          for sp = (if (typep spec 'lora-spec) spec (make-lora-spec (princ-to-string spec)))
                          collect (let ((captured sp))
                                    (make-instance 'ui-button
                                      :text (format nil "+ ~A" (lora-name captured))
                                      :hint (format nil "Append ~A to prompt" (lora-snippet captured))
                                      :on-click (lambda () (diff-app-apply-lora app captured)))))))
          (ui-rebuild-children row btns)))))

(defun %diff-update-status-badges (app)
  (let* ((info (diff-app-info app))
         (online (getf info :online-p))
         (model (or (getf info :model) "Unknown"))
         (q (diff-app-queue app))
         (running (find :running q :key #'job-status))
         (queued-n (count :queued q :key #'job-status))
         (total-q (length q))
         (mb (%diff-model-badge app))
         (sb (%diff-status-badge app))
         (qled (%diff-queue-led app))
         (qlbl (%diff-queue-label app)))
    (setf (ui-label-text mb) (format nil "MODEL: ~A" (%truncate-str model 30)))
    (cond
      ((not online)
       (setf (ui-label-text sb) (or (getf info :status-text) "OFFLINE")
             (ui-badge-color-role sb) :err
             (ui-badge-led-role sb) :err))
      (running
       (setf (ui-label-text sb) (format nil "RENDERING · ~D QUEUED" queued-n)
             (ui-badge-color-role sb) :warn
             (ui-badge-led-role sb) :warn))
      (t
       (setf (ui-label-text sb) (format nil "ONLINE · ~D QUEUED" total-q)
             (ui-badge-color-role sb) :ok
             (ui-badge-led-role sb) :ok)))
    (cond
      (running
       (setf (led-state qled) :warn
             (ui-label-text qlbl)
             (format nil "ACTIVE #~A (~Dx~D ~D steps · ~,1Fs)  + ~D queued  |  ~A"
                     (job-id running) (job-width running) (job-height running)
                     (job-steps running) (float (job-elapsed-s running) 1.0f0)
                     queued-n (%truncate-str (job-prompt running) 44))))
      ((plusp total-q)
       (let ((first-q (first q)))
         (setf (led-state qled) :accent
               (ui-label-text qlbl)
               (format nil "QUEUED (~D): #~A — ~A"
                       total-q (job-id first-q) (%truncate-str (job-prompt first-q) 52)))))
      (t
       (setf (led-state qled) (if online :ok :muted)
             (ui-label-text qlbl)
             (if online
                 "QUEUE IDLE — Ready to render (Ctrl+Enter to queue)"
                 "BACKEND OFFLINE — Check endpoint URL or switch target"))))))

(defun %diff-update-hero-and-meta (app)
  (let* ((sel (diff-app-selected-image app))
         (vp (%diff-hero-viewport app)))
    (if sel
        (let ((im (generated-image-ensure-loaded sel))
              (job (gen-image-job sel)))
          (setf (viewport-image vp) im)
          (viewport-fit vp)
          (if job
              (setf (ui-label-text (%diff-meta-prompt-lbl app))
                    (format nil "PROMPT: ~A" (%truncate-str (job-prompt job) 115))
                    (ui-label-text (%diff-meta-stats-lbl app))
                    (format nil "#~A · ~A · ~Dx~D · ~D steps · CFG ~,1F · ~A/~A · seed ~D · ~,2Fs~@[ · ~A~]"
                            (job-id job)
                            (%truncate-str (if (plusp (length (job-model job))) (job-model job) "sd") 24)
                            (job-width job) (job-height job) (job-steps job)
                            (float (job-cfg-scale job) 1.0f0)
                            (job-sampler job) (job-scheduler job) (job-seed job)
                            (float (job-elapsed-s job) 1.0f0)
                            (when (eq (job-mode job) :img2img)
                              (format nil "img2img ~,2F" (float (job-denoising-strength job) 1.0f0)))))
              (setf (ui-label-text (%diff-meta-prompt-lbl app))
                    (format nil "IMAGE: ~A" (or (gen-image-path sel) "(in-memory)"))
                    (ui-label-text (%diff-meta-stats-lbl app)) "")))
        (progn
          (setf (viewport-image vp) nil
                (ui-label-text (%diff-meta-prompt-lbl app))
                "No render selected yet — enter a prompt and press Ctrl+Enter to queue."
                (ui-label-text (%diff-meta-stats-lbl app)) "")))))

(defun %diff-rebuild-gallery-grid (app &key keep-selected-id)
  (let* ((gallery (diff-app-gallery app))
         (grid (%diff-gallery-grid app))
         (rows (loop for gi in gallery
                     for job = (gen-image-job gi)
                     for lbl = (if job
                                   (format nil "#~A s~D" (job-id job) (job-seed job))
                                   "render")
                     for badge = (if job (format nil "~Dx~D" (job-width job) (job-height job)) "PNG")
                     do (generated-image-ensure-loaded gi)
                     collect (list gi lbl :image badge (gen-image-thumb gi) nil))))
    (setf (ui-rows grid) rows
          (ui-label-text (%diff-gallery-hdr app))
          (format nil "GALLERY (~D renders)  [click to preview, double-click or v for Viewer, u Load, m img2img]"
                  (length gallery)))
    (let* ((match (and keep-selected-id
                       (find keep-selected-id gallery
                             :key (lambda (g) (and (gen-image-job g) (job-id (gen-image-job g))))
                             :test #'string=)))
           (target (or match (first gallery))))
      (setf (diff-app-selected-image app) target
            (ui-value grid) target)
      (%diff-update-hero-and-meta app))))

(defun %diff-apply-info (app info)
  (setf (diff-app-info app) info)
  (let ((samplers (or (getf info :samplers) *diffusion-default-samplers*))
        (scheds (or (getf info :schedulers) *diffusion-default-schedulers*))
        (wfs (or (getf info :workflows) *diffusion-default-workflows*)))
    (setf (generix.ui::cycle-options (%diff-sampler-btn app)) (%make-cycle-options samplers)
          (generix.ui::cycle-options (%diff-scheduler-btn app)) (%make-cycle-options scheds)
          (generix.ui::cycle-options (%diff-workflow-btn app)) (%make-cycle-options wfs))
    (%diff-rebuild-lora-chips app (getf info :loras)))
  (%diff-update-status-badges app))

(defun %diff-apply-state (app queue history &key (notify-completions t))
  "Reconcile fresh QUEUE and HISTORY job lists, detect :running/:queued -> :done transitions
for desktop notifications, fetch cached PNGs, and update gallery + hero preview."
  (let ((seen (%diff-seen-statuses app))
        (previous (%diff-gallery-by-id app))
        (by-id (make-hash-table :test 'equal))
        (prev-sel-id (and (diff-app-selected-image app)
                          (gen-image-job (diff-app-selected-image app))
                          (job-id (gen-image-job (diff-app-selected-image app)))))
        (new-done nil)
        (gallery nil))
    ;; Only reuse presentation objects across consecutive reports from
    ;; the same backend. A disappeared ID may later name a different job.
    (unless (eq (%diff-gallery-owner app) (diff-app-backend app))
      (clrhash previous)
      (clrhash seen)
      (setf prev-sel-id nil
            (%diff-gallery-owner app) (diff-app-backend app)))
    ;; Record queued/running statuses so future transitions to :done fire notifications
    (dolist (j queue)
      (setf (gethash (job-id j) seen) (job-status j)))
    ;; Process finished/history jobs
    (dolist (j history)
      (let* ((jid (job-id j))
             (prev-status (gethash jid seen)))
        (when (and notify-completions
                   (eq (job-status j) :done)
                   (member prev-status '(:running :queued)))
          (push j new-done))
        (setf (gethash jid seen) (job-status j))
        (when (eq (job-status j) :done)
          (let ((existing (gethash jid previous)))
            (if existing
                (progn
                  (setf (gen-image-job existing) j
                        (gethash jid by-id) existing)
                  (when (and (job-image-path j) (null (gen-image-path existing)))
                    (setf (gen-image-path existing) (job-image-path j)))
                  (push existing gallery))
                (let ((gi (make-generated-image :job j :path (job-image-path j))))
                  (setf (gethash jid by-id) gi)
                  (push gi gallery)))))))
    (setf (%diff-gallery-by-id app) by-id
          (diff-app-queue app) queue
          (diff-app-history app) history
          (diff-app-gallery app) (nreverse gallery))
    ;; Persist snapshot into local state (for offline / sd-a1111 convenience)
    (when (diff-app-state app)
      (setf (diff-state-history (diff-app-state app)) history))
    (%diff-update-status-badges app)
    (%diff-rebuild-gallery-grid app
                                :keep-selected-id (if new-done
                                                      (job-id (first new-done))
                                                      prev-sel-id))
    (dolist (done-job (nreverse new-done))
      (%push-render-toast app done-job))))

;;; ---------------------------------------------------------------------------
;;; 3. Interactive App Actions (Exported & REPL-Scriptable)
;;; ---------------------------------------------------------------------------

(defun %diff-current-render-p (app image)
  ;; The selection can also come from a retained presentation or toast.
  (and (typep image 'generated-image)
       (not (%diff-closed-p app))
       (eq (%diff-gallery-owner app) (diff-app-backend app))
       (let ((job (gen-image-job image)))
         (and job (eq image (gethash (job-id job) (%diff-gallery-by-id app)))))))

(defun diff-app-select-image (app gen-img)
  "Select GEN-IMG into the Hero Image Preview and Metadata Strip."
  (when (%diff-current-render-p app gen-img)
    (setf (diff-app-selected-image app) gen-img
          (ui-value (%diff-gallery-grid app)) gen-img)
    (%diff-update-hero-and-meta app)
    gen-img))

(defun diff-app-set-mode (app mode)
  "Switch between :TXT2IMG and :IMG2IMG modes."
  (let ((m (if (eq mode :img2img) :img2img :txt2img)))
    (setf (diff-app-mode app) m)
    (%diff-sync-form-widgets app)
    (%diff-set-footer app (format nil "Mode switched to ~(~A~)" m))
    m))

(defun diff-app-apply-style-chip (app label-or-snippet)
  "Append style preset LABEL-OR-SNIPPET from *DIFFUSION-STYLE-CHIPS* to the prompt."
  (let* ((hit (assoc label-or-snippet *diffusion-style-chips* :test #'string-equal))
         (snippet (if hit (cdr hit) label-or-snippet))
         (next (diffusion-append-snippet (ui-value (%diff-prompt-input app)) snippet)))
    (setf (diff-app-prompt app) next
          (ui-value (%diff-prompt-input app)) next)
    (%diff-set-footer app (format nil "Applied style: ~A" (if hit (car hit) (%truncate-str snippet 28))))
    (ui-play-sound :click)
    next))

(defun diff-app-apply-anchor-chip (app label-or-snippet)
  "Append character visual anchor LABEL-OR-SNIPPET from *DIFFUSION-ANCHOR-CHIPS* to the prompt."
  (let* ((hit (assoc label-or-snippet *diffusion-anchor-chips* :test #'string-equal))
         (snippet (if hit (cdr hit) label-or-snippet))
         (next (diffusion-append-snippet (ui-value (%diff-prompt-input app)) snippet)))
    (setf (diff-app-prompt app) next
          (ui-value (%diff-prompt-input app)) next)
    (%diff-set-footer app (format nil "Applied anchor: ~A" (if hit (car hit) (%truncate-str snippet 28))))
    (ui-play-sound :click)
    next))

(defun diff-app-apply-lora (app lora-or-name &key (weight 0.8f0))
  "Append <lora:NAME:WEIGHT> tag to the prompt."
  (let ((next (diffusion-append-lora (ui-value (%diff-prompt-input app)) lora-or-name :weight weight)))
    (setf (diff-app-prompt app) next
          (ui-value (%diff-prompt-input app)) next)
    (%diff-set-footer app (format nil "Inserted LoRA: ~A"
                                  (if (typep lora-or-name 'lora-spec)
                                      (lora-snippet lora-or-name)
                                      lora-or-name)))
    (ui-play-sound :click)
    next))

(defun diff-app-set-size (app width height)
  "Set render width and height."
  (setf (diff-app-width app) (max 64 (min 2048 width))
        (diff-app-height app) (max 64 (min 2048 height))
        (ui-value (%diff-width-input app)) (format nil "~D" (diff-app-width app))
        (ui-value (%diff-height-input app)) (format nil "~D" (diff-app-height app)))
  (%diff-set-footer app (format nil "Resolution set to ~Dx~D" (diff-app-width app) (diff-app-height app)))
  (ui-play-sound :click)
  (values (diff-app-width app) (diff-app-height app)))

(defun diff-app-swap-size (app)
  "Swap current width and height."
  (let ((w (%ensure-integer (ui-value (%diff-width-input app)) (diff-app-width app)))
        (h (%ensure-integer (ui-value (%diff-height-input app)) (diff-app-height app))))
    (diff-app-set-size app h w)))

(defun diff-app-set-source-image (app path-or-image)
  "Set PATH-OR-IMAGE as the img2img source image and switch to :IMG2IMG mode."
  (let ((resolved
          (cond
            ((typep path-or-image 'generated-image)
             (when (%diff-current-render-p app path-or-image)
               (or (gen-image-path path-or-image)
                   (job-image-path (gen-image-job path-or-image)))))
            ((typep path-or-image 'generix-image)
             (or (and (image-path path-or-image) (probe-file (image-path path-or-image))
                      (pathname (image-path path-or-image)))
                 ;; A queued job may still need the previous capture. Reuse the
                 ;; screenshot writer's exclusive creation in our own cache.
                 (let ((imgstudio:*screenshots-dir*
                         (or (%diff-cache-dir app) (resolve-diffusion-cache-dir))))
                   (generix.screenshot-overlay:write-screenshot-png path-or-image :prefix "src"))))
            ((or (pathnamep path-or-image) (stringp path-or-image))
             (pathname path-or-image))
            (t nil))))
    (when resolved
      (setf (diff-app-src-image-path app) (namestring resolved))
      (diff-app-set-mode app :img2img)
      (%diff-set-footer app (format nil "img2img source: ~A" (file-namestring resolved)))
      resolved)))

(defun diff-app-capture-screenshot-source (app)
  "Capture the active compositor output via Screenshot Studio's capture pipeline and load it as img2img source."
  (let ((s session:*active-session*))
    (if s
        (handler-case
            (let ((shot (imgstudio:capture-output-image s :mode :output :source-title "Diffusion img2img")))
              (diff-app-set-source-image app shot))
          (error (e)
            (%diff-set-footer app (format nil "Screenshot failed: ~A" e))
            nil))
        (progn
          (%diff-set-footer app "No active compositor session for screenshot")
          nil))))

(defun diff-app-load-settings (app &optional (gen-img (diff-app-selected-image app)))
  "Restore prompt, negative prompt, dimensions, steps, CFG, sampler, scheduler, and seed from GEN-IMG."
  (let ((job (and (%diff-current-render-p app gen-img) (gen-image-job gen-img))))
    (when job
      (setf (diff-app-prompt app) (job-prompt job)
            (diff-app-negative-prompt app) (job-negative-prompt job)
            (diff-app-width app) (job-width job)
            (diff-app-height app) (job-height job)
            (diff-app-steps app) (job-steps job)
            (diff-app-cfg-scale app) (float (job-cfg-scale job) 1.0f0)
            (diff-app-sampler app) (job-sampler job)
            (diff-app-scheduler app) (job-scheduler job)
            (diff-app-seed app) (job-seed job)
            (diff-app-denoising-strength app) (float (job-denoising-strength job) 1.0f0))
      (%diff-sync-form-widgets app)
      (%diff-set-footer app (format nil "Loaded settings from #~A (seed ~D)" (job-id job) (job-seed job)))
      (ui-play-sound :click)
      job)))

(defun diff-app-reuse-seed (app &optional (gen-img (diff-app-selected-image app)))
  "Copy the selected render's seed into the Seed input field."
  (let ((job (and (%diff-current-render-p app gen-img) (gen-image-job gen-img))))
    (when job
      (setf (diff-app-seed app) (job-seed job)
            (ui-value (%diff-seed-input app)) (format nil "~D" (job-seed job)))
      (%diff-set-footer app (format nil "Reusing seed ~D" (job-seed job)))
      (ui-play-sound :click)
      (job-seed job))))

(defun diff-app-send-to-img2img (app &optional (gen-img (diff-app-selected-image app)))
  "Load GEN-IMG's rendered PNG as the img2img source and switch to img2img mode."
  (when gen-img
    (diff-app-set-source-image app gen-img)))

(defun diff-app-copy-prompt (app &optional (gen-img (diff-app-selected-image app)))
  "Copy the selected render's prompt (or current editor prompt) to the clipboard."
  (when (and gen-img (not (%diff-current-render-p app gen-img)))
    (return-from diff-app-copy-prompt nil))
  (let* ((job (and gen-img (gen-image-job gen-img)))
         (txt (if (and job (plusp (length (job-prompt job))))
                  (job-prompt job)
                  (ui-value (%diff-prompt-input app)))))
    (%diff-set-footer app (if (%copy-to-clipboard txt)
                              (format nil "Copied prompt (~D chars)" (length txt))
                              "Prompt copy failed"))
    (ui-play-sound :click)
    txt))

(defun diff-app-open-in-viewer (app &optional (gen-img (diff-app-selected-image app)))
  "Open the selected render in Generix Image Viewer & Pixel Loupe."
  (when (%diff-current-render-p app gen-img)
    (let ((im (or (generated-image-ensure-loaded gen-img) (gen-image-path gen-img))))
      (when im
        (prog1 (imgstudio:view-image im)
          (%diff-set-footer app "Opened render in Image Viewer & Pixel Loupe")
          (ui-play-sound :open))))))

(defun diff-app-clip-notes (app &key (gen-img (diff-app-selected-image app)) directory)
  "Clip the selected render's prompt, settings, seed, model, and local PNG link to SilverBullet Notes."
  (when (%diff-current-render-p app gen-img)
    (multiple-value-bind (path md)
        (clip-generation-to-notes gen-img :directory (or directory (resolve-diffusion-notes-directory)))
      (when (and (null *diffusion-open-note-fn*) session:*active-session* (find-command 'edit-source))
        (ignore-errors (invoke-command 'edit-source path)))
      (%diff-set-footer app (format nil "Clipped render to Notes: ~A" (file-namestring path)))
      (ui-play-sound :click)
      (values path md))))

(defun diff-app-present-to-agent (app &optional (gen-img (diff-app-selected-image app)))
  "Present the selected GENERATED-IMAGE to Generix Agent Desk."
  (when (%diff-current-render-p app gen-img)
    (let ((rec (ignore-errors (agent:present-to-agent gen-img :notify nil))))
      (%diff-set-footer app "Sent generated-image presentation to Agent Desk")
      (ui-play-sound :click)
      (values gen-img rec))))

(defun diff-app-inspect (app &optional (gen-img (diff-app-selected-image app)))
  "Open the Generix Object Inspector on the selected GENERATED-IMAGE (or active endpoint)."
  (let ((target (if gen-img
                    (and (%diff-current-render-p app gen-img) gen-img)
                    (diff-app-endpoint app))))
    (when target
      (%inspect-diff-object target)
      (%diff-set-footer app (format nil "Inspecting ~A" (type-of target)))
      target)))

(defun %diff-ensure-history-images (backend history cache-dir)
  "Fetch/cache PNG files for finished jobs (runs on worker thread for live backends)."
  (dolist (j history)
    (when (and (eq (job-status j) :done)
               (or (null (job-image-path j)) (not (probe-file (job-image-path j)))))
      (ignore-errors (diff-fetch-image-file backend j cache-dir))))
  history)

(defun diff-app-refresh (app &key (fetch-info t) (notify-completions t))
  "Refresh backend info, active queue, and persistent gallery."
  (let ((backend (diff-app-backend app))
        (cache-dir (or (%diff-cache-dir app) (resolve-diffusion-cache-dir)))
        (seq (incf (%diff-poll-seq app))))
    (if (%sync-backend-p backend)
        (progn
          (when fetch-info
            (%diff-apply-info app (diff-fetch-info backend)))
          (multiple-value-bind (q hist) (diff-fetch-state backend)
            (%diff-ensure-history-images backend hist cache-dir)
            (%diff-apply-state app q hist :notify-completions notify-completions))
          (%diff-set-footer app (format nil "Synced ~D renders (~D queued)"
                                        (length (diff-app-gallery app))
                                        (length (diff-app-queue app)))))
        (let ((inbox (diff-app-inbox app)))
          (setf (%diff-loading-p app) t)
          (%diff-set-footer app (format nil "Refreshing ~A..." (endpoint-name (diff-app-endpoint app))))
          (async:submit-async-job
           (lambda ()
             (handler-case
                 (let ((info (when fetch-info (diff-fetch-info backend))))
                   (multiple-value-bind (q hist) (diff-fetch-state backend)
                     (%diff-ensure-history-images backend hist cache-dir)
                     (async:channel-post inbox (list :sync seq info q hist notify-completions))))
               (serious-condition (e)
                 (async:channel-post inbox (list :error seq (princ-to-string e))))))
           :name "Diffusion Studio refresh")))))

(defun diff-app-queue-render (app &key batch-count)
  "Submit current prompt/settings to the active backend."
  (let* ((params (%diff-read-form-params app))
         (batch (max 1 (min 12 (or batch-count (diff-app-batch-count app)))))
         (backend (diff-app-backend app))
         (cache-dir (or (%diff-cache-dir app) (resolve-diffusion-cache-dir)))
         (seq (incf (%diff-poll-seq app))))
    (when (diff-app-state app)
      (setf (diff-state-last-params (diff-app-state app)) params)
      (ignore-errors (save-diffusion-state (diff-app-state app))))
    (if (%sync-backend-p backend)
        (let ((jobs (diff-submit-job backend params :batch-count batch)))
          (multiple-value-bind (q hist) (diff-fetch-state backend)
            (%diff-ensure-history-images backend hist cache-dir)
            (%diff-apply-state app q hist :notify-completions t))
          (%diff-set-footer app (format nil "Queued ~D job~:P (~(~A~) ~Dx~D)"
                                        (length jobs) (getf params :mode)
                                        (getf params :width) (getf params :height)))
          (ui-play-sound :eval)
          jobs)
        (let ((inbox (diff-app-inbox app)))
          (setf (%diff-loading-p app) t)
          (%diff-set-footer app (format nil "Submitting ~D ~(~A~) job~:P..." batch (getf params :mode)))
          (async:submit-async-job
           (lambda ()
             (handler-case
                 (let ((jobs (diff-submit-job backend params :batch-count batch)))
                   (multiple-value-bind (q hist) (diff-fetch-state backend)
                     (%diff-ensure-history-images backend hist cache-dir)
                     (async:channel-post inbox (list :submitted seq jobs q hist))))
               (serious-condition (e)
                 (async:channel-post inbox (list :error seq (princ-to-string e))))))
           :name "Diffusion Studio submit")
          t))))

(defun diff-app-cancel-queued (app &optional job-id)
  "Request cancellation on the active backend. With no ID this can affect other users."
  (let ((backend (diff-app-backend app))
        (seq (incf (%diff-poll-seq app))))
    (if (%sync-backend-p backend)
        (let ((ok (diff-cancel-queued backend job-id)))
          (multiple-value-bind (q hist) (diff-fetch-state backend)
            (%diff-apply-state app q hist :notify-completions nil))
          (%diff-set-footer app (if ok "Cancelled queued jobs" "No queued jobs to cancel"))
          (ui-play-sound :click)
          ok)
        (let ((inbox (diff-app-inbox app)))
          (async:submit-async-job
           (lambda ()
             (handler-case
                 (progn
                   (diff-cancel-queued backend job-id)
                   (multiple-value-bind (q hist) (diff-fetch-state backend)
                     (async:channel-post inbox (list :sync seq nil q hist nil))))
               (serious-condition (e)
                 (async:channel-post inbox (list :error seq (princ-to-string e))))))
           :name "Diffusion Studio cancel")
          t))))

(defun diff-app-delete-selected (app &optional (gen-img (diff-app-selected-image app)))
  "Delete the selected render from backend/local history."
  (let ((job (and (%diff-current-render-p app gen-img) (gen-image-job gen-img))))
    (when job
      (let ((jid (job-id job))
            (backend (diff-app-backend app))
            (seq (incf (%diff-poll-seq app))))
        (remhash jid (%diff-gallery-by-id app))
        (if (%sync-backend-p backend)
            (let ((ok (diff-delete-job backend jid)))
              (multiple-value-bind (q hist) (diff-fetch-state backend)
                (%diff-apply-state app q hist :notify-completions nil))
              (%diff-set-footer app (format nil "Deleted render #~A" jid))
              (ui-play-sound :click)
              ok)
            (let ((inbox (diff-app-inbox app)))
              (async:submit-async-job
               (lambda ()
                 (handler-case
                     (progn
                       (diff-delete-job backend jid)
                       (multiple-value-bind (q hist) (diff-fetch-state backend)
                         (async:channel-post inbox (list :sync seq nil q hist nil))))
                   (serious-condition (e)
                     (async:channel-post inbox (list :error seq (princ-to-string e))))))
               :name "Diffusion Studio delete")
              t))))))

(defun diff-app-select-endpoint (app endpoint-or-id &key backend)
  "Switch the active backend endpoint and refresh info + queue + gallery."
  (let* ((ep (if (typep endpoint-or-id 'diffusion-endpoint)
                 endpoint-or-id
                 (find-diffusion-endpoint endpoint-or-id (%diff-endpoints app))))
         (chosen-ep (or ep (first (%diff-endpoints app)))))
    (when chosen-ep
      ;; Keep the edited form, but never carry a staged upload or the old
      ;; backend's selectable results through an asynchronous refresh.
      (%diff-read-form-params app)
      (setf (diff-app-endpoint app) chosen-ep
            (diff-app-backend app) (or backend
                                       (make-backend-for-endpoint
                                        chosen-ep
                                        :cache-dir (or (%diff-cache-dir app)
                                                       (resolve-diffusion-cache-dir)))))
      (when (endpoint-default-workflow chosen-ep)
        (setf (diff-app-workflow app) (endpoint-default-workflow chosen-ep)))
      (setf (ui-value (%diff-endpoint-bar app)) (endpoint-id chosen-ep))
      (setf (diff-app-src-image-path app) nil
            (diff-app-selected-image app) nil
            (%diff-gallery-owner app) nil
            (%diff-loading-p app) nil)
      (%diff-apply-info app nil)
      (%diff-apply-state app nil nil :notify-completions nil)
      (%sync-cancel-buttons app)
      (%diff-sync-form-widgets app)
      (when (diff-app-state app)
        (setf (diff-state-endpoint-id (diff-app-state app)) (endpoint-id chosen-ep)))
      (diff-app-refresh app :fetch-info t :notify-completions nil)
      chosen-ep)))

;;; ---------------------------------------------------------------------------
;;; 4. Async Mailbox Draining (Strictly 0 B When Idle!)
;;; ---------------------------------------------------------------------------

(defun %diff-drain-inbox (app)
  "Drain completed async worker messages on the compositor thread. 0 B when empty."
  (let ((inbox (diff-app-inbox app)))
    (when (symbol-value inbox)
      (let ((changed nil))
        (dolist (msg (async:channel-drain inbox))
          (case (first msg)
            (:sync
             (destructuring-bind (_ seq info q hist notify) msg
               (declare (ignore _))
               (when (= seq (%diff-poll-seq app))
                 (setf (%diff-loading-p app) nil)
                 (when info (%diff-apply-info app info))
                 (%diff-apply-state app q hist :notify-completions notify)
                 (%diff-set-footer app (format nil "Synced ~D renders (~D queued)"
                                               (length (diff-app-gallery app))
                                               (length (diff-app-queue app))))
                 (setf changed t))))
            (:submitted
             (destructuring-bind (_ seq jobs q hist) msg
               (declare (ignore _))
               (when (= seq (%diff-poll-seq app))
                 (setf (%diff-loading-p app) nil)
                 (%diff-apply-state app q hist :notify-completions t)
                 (%diff-set-footer app (format nil "Submitted ~D job~:P" (length jobs)))
                 (ui-play-sound :eval)
                 (setf changed t))))
            (:error
             (destructuring-bind (_ seq err) msg
               (declare (ignore _))
               (when (= seq (%diff-poll-seq app))
                 (setf (%diff-loading-p app) nil)
                 (%diff-set-footer app (format nil "Backend error: ~A" (%truncate-str err 72)))
                 (setf changed t))))))
        changed))))

(defun poll-diffusion-studio (session)
  "Session poller draining async Diffusion Studio mailboxes. Allocates strictly 0 B when idle."
  (when *active-diffusion-apps*
    (dolist (app *active-diffusion-apps*)
      (when (and (not (%diff-closed-p app))
                 (symbol-value (diff-app-inbox app)))
        (when (%diff-drain-inbox app)
          (dolist (w (session:session-native-windows session))
            (when (eq app (win:native-window-app w))
              (setf (win:native-window-dirty-p w) t)
              (return))))))))

(defmethod win:app-window-closing :after ((app diffusion-studio-app) win)
  (setf (%diff-closed-p app) t
        *active-diffusion-apps* (remove app *active-diffusion-apps*))
  (when (eq win *diffusion-window*)
    (setf *diffusion-window* nil))
  (unless *active-diffusion-apps*
    (session:unregister-session-poller :diffusion-studio)))

;;; ---------------------------------------------------------------------------
;;; 5. UI Construction (Split-Pane Darkroom Layout)
;;; ---------------------------------------------------------------------------

(defun %btn (text fn &key primary hint active-fn id)
  (make-instance 'ui-button :id id :text text :primary primary :hint hint
                            :active-fn active-fn :on-click fn))

(defmethod initialize-instance :after ((app diffusion-studio-app) &key)
  (unless (%diff-cache-dir app)
    (setf (%diff-cache-dir app) (resolve-diffusion-cache-dir)))
  (unless (diff-app-state app)
    (setf (diff-app-state app) (load-diffusion-state)))
  ;; Resolve initial backend & endpoint
  (let* ((init-backend (or (diff-app-backend app) *initial-diffusion-backend* *diffusion-backend*))
         (init-ep (or (diff-app-endpoint app)
                      *initial-diffusion-endpoint*
                      (and init-backend (backend-endpoint init-backend))
                      (find-diffusion-endpoint (diff-state-endpoint-id (diff-app-state app)))
                      (first *default-diffusion-endpoints*))))
    (multiple-value-bind (ep-opts all-eps)
        (%build-endpoint-options *default-diffusion-endpoints* init-ep)
      (setf (%diff-endpoints app) all-eps
            (diff-app-endpoint app) init-ep
            (diff-app-backend app) (or init-backend
                                       (make-backend-for-endpoint
                                        init-ep :cache-dir (%diff-cache-dir app))))
      ;; Restore last saved prompt/params if user did not pass an explicit prompt
      (let ((saved (diff-state-last-params (diff-app-state app))))
        (when (and saved (zerop (length (diff-app-prompt app))))
          (when (stringp (getf saved :prompt)) (setf (diff-app-prompt app) (getf saved :prompt)))
          (when (stringp (getf saved :negative-prompt)) (setf (diff-app-negative-prompt app) (getf saved :negative-prompt)))
          (when (integerp (getf saved :width)) (setf (diff-app-width app) (getf saved :width)))
          (when (integerp (getf saved :height)) (setf (diff-app-height app) (getf saved :height)))
          (when (integerp (getf saved :steps)) (setf (diff-app-steps app) (getf saved :steps)))
          (when (numberp (getf saved :cfg-scale)) (setf (diff-app-cfg-scale app) (float (getf saved :cfg-scale) 1.0f0)))
          (when (stringp (getf saved :sampler)) (setf (diff-app-sampler app) (getf saved :sampler)))
          (when (stringp (getf saved :scheduler)) (setf (diff-app-scheduler app) (getf saved :scheduler)))))
      ;; Seed sensible default prompt if still blank
      (when (zerop (length (diff-app-prompt app)))
        (setf (diff-app-prompt app)
              "chroma lithograph editorial print, alpine observatory at twilight, archival paper, vermilion cobalt amber"))

      ;; --- TOP HEADER STRIP ---
      (let* ((ep-bar (make-instance 'ui-segmented-bar
                       :id :diff-endpoint-bar
                       :options ep-opts
                       :value (endpoint-id init-ep)
                       :min-w 320
                       :hint "Switch active diffusion backend endpoint"
                       :on-change (lambda (bar val)
                                    (declare (ignore bar))
                                    (let ((target (find-diffusion-endpoint val (%diff-endpoints app))))
                                      (when (and target (not (string-equal (endpoint-id target)
                                                                           (endpoint-id (diff-app-endpoint app)))))
                                        (diff-app-select-endpoint app target))))))
             (model-badge (make-instance 'ui-badge
                            :id :diff-model-badge :surface :sunken-well
                            :color-role :kw :text "MODEL: ..." :weight 1))
             (status-badge (make-instance 'ui-badge
                             :id :diff-status-badge :surface :pill
                             :color-role :ok :led-role :ok :text "ONLINE · 0 QUEUED"))
             (refresh-btn (%btn "Refresh [r]" (lambda () (diff-app-refresh app :fetch-info t))
                                :id :diff-btn-refresh :hint "Refresh endpoint info, queue, and gallery [r]"))
             (header-strip (make-instance 'ui-hstack :raised-p t :gap 6 :padding 5
                             :children (list ep-bar model-badge status-badge refresh-btn)))

             ;; --- LEFT CONTROL COLUMN (~385px) ---
             (mode-bar (make-instance 'ui-segmented-bar
                         :id :diff-mode-bar
                         :options '((:txt2img . "txt2img") (:img2img . "img2img"))
                         :value (diff-app-mode app)
                         :min-w 180
                         :hint "Switch between txt2img and img2img"
                         :on-change (lambda (bar val)
                                      (declare (ignore bar))
                                      (diff-app-set-mode app val))))
             (src-lbl (make-instance 'ui-label
                        :id :diff-src-label :font :mono-small :color-role :kw
                        :text "Source: (none)"))
             (denoise-lbl (make-instance 'ui-label
                            :id :diff-denoise-label :font :mono-bold :color-role :num
                            :text (%format-denoise-str (diff-app-denoising-strength app)) :min-w 36))
             (denoise-slider (make-instance 'ui-slider
                               :id :diff-denoise-slider :min 10 :max 100 :weight 1
                               :value (round (* 100 (diff-app-denoising-strength app)))
                               :action (lambda (sl)
                                         (let ((v (/ (float (ui-value sl) 1.0f0) 100.0f0)))
                                           (setf (diff-app-denoising-strength app) v
                                                 (ui-label-text denoise-lbl) (%format-denoise-str v))))))
             (img2img-box (make-instance 'ui-section-card
                            :id :diff-img2img-box :title "img2img Source"
                            :children
                            (list src-lbl
                                  (make-instance 'ui-hstack :gap 4 :padding 0
                                    :children
                                    (list (%btn "From Screenshot"
                                                (lambda () (diff-app-capture-screenshot-source app))
                                                :hint "Capture compositor output as img2img source")
                                          (%btn "From File"
                                                (lambda ()
                                                  (let ((browser (invoke-command 'generix.file-browser:open-file-browser nil)))
                                                    (%diff-set-footer app
                                                      (if (and browser (session:reveal-window browser))
                                                          "Select an image in File Browser and click Send to Diffusion"
                                                          "File Browser did not open"))))
                                                :id :diff-from-file
                                                :hint "Pick an image via File Browser")
                                          (%btn "From Selected"
                                                (lambda () (diff-app-send-to-img2img app))
                                                :hint "Use currently selected render as img2img source [m]")))
                                  (make-instance 'ui-hstack :gap 6 :padding 0
                                    :children
                                    (list (make-instance 'ui-label :text "Denoise" :font :mono-small)
                                          denoise-slider denoise-lbl)))))
             ;; Prompt + Style + Anchor chips
             (prompt-in (make-instance 'ui-text-input
                          :id :diff-prompt-input :value (diff-app-prompt app) :min-w 260 :weight 1
                          :on-change (lambda (inp val)
                                       (declare (ignore inp))
                                       (setf (diff-app-prompt app) val))
                          :action (lambda (inp)
                                    (declare (ignore inp))
                                    (diff-app-queue-render app))))
             (style-chips-row
               (make-instance 'ui-hstack :gap 3 :padding 0
                 :children (loop for (lbl . snip) in *diffusion-style-chips*
                                 for short = (cond ((string-equal lbl "Cinematic Photo") "Cinematic")
                                                   (t lbl))
                                 collect (let ((l lbl))
                                           (%btn short (lambda () (diff-app-apply-style-chip app l))
                                                 :hint (format nil "Append style (~A): ~A" l (%truncate-str snip 60)))))))
             (anchor-chips-row
               (when *diffusion-anchor-chips*
                 (make-instance 'ui-hstack :gap 3 :padding 0
                   :children
                   (loop for (lbl . snip) in *diffusion-anchor-chips*
                         collect (let ((l lbl))
                                   (%btn l (lambda () (diff-app-apply-anchor-chip app l))
                                         :hint (format nil "Append anchor: ~A" (%truncate-str snip 60))))))))
             (neg-header-row
               (make-instance 'ui-hstack :gap 6 :padding 0
                 :children
                 (list (make-instance 'ui-label :text "Negative Prompt" :font :mono-small :color-role :muted :weight 1)
                       (%btn "Clear Neg"
                             (lambda ()
                               (setf (diff-app-negative-prompt app) ""
                                     (ui-value (%diff-neg-input app)) "")
                               (%diff-set-footer app "Cleared negative prompt")
                               (ui-play-sound :click))
                             :hint "Clear negative prompt field"))))
             (neg-in (make-instance 'ui-text-input
                       :id :diff-neg-input :value (diff-app-negative-prompt app) :min-w 220 :weight 1
                       :on-change (lambda (inp val)
                                    (declare (ignore inp))
                                    (setf (diff-app-negative-prompt app) val))))
             (lora-row (make-instance 'ui-hstack :id :diff-lora-row :gap 3 :padding 0
                         :children (list (make-instance 'ui-label :text "Discovering LoRAs..." :font :mono-small :color-role :muted))))
             ;; Resolution + Swap + Size Presets
             (w-in (make-instance 'ui-text-input
                     :id :diff-width-input :value (format nil "~D" (diff-app-width app)) :min-w 56))
             (h-in (make-instance 'ui-text-input
                     :id :diff-height-input :value (format nil "~D" (diff-app-height app)) :min-w 56))
             (size-row (make-instance 'ui-hstack :gap 4 :padding 0
                         :children (list (make-instance 'ui-label :text "W" :font :mono-bold)
                                         w-in
                                         (make-instance 'ui-label :text "x H" :font :mono-bold)
                                         h-in
                                         (%btn "Swap" (lambda () (diff-app-swap-size app))
                                               :hint "Swap width and height"))))
             (size-presets-row1
               (make-instance 'ui-hstack :gap 3 :padding 0
                 :children (loop for (pw . ph) in (subseq *diffusion-size-presets* 0 (min 3 (length *diffusion-size-presets*)))
                                 collect (let ((w pw) (h ph))
                                           (%btn (format nil "~Dx~D" w h)
                                                 (lambda () (diff-app-set-size app w h)))))))
             (size-presets-row2
               (make-instance 'ui-hstack :gap 3 :padding 0
                 :children (loop for (pw . ph) in (when (> (length *diffusion-size-presets*) 3)
                                                    (subseq *diffusion-size-presets* 3))
                                 collect (let ((w pw) (h ph))
                                           (%btn (format nil "~Dx~D" w h)
                                                 (lambda () (diff-app-set-size app w h)))))))
             ;; Workflow selector (for ComfyUI saved workflows)
             (wf-btn (make-instance 'ui-cycle-button
                       :id :diff-workflow-btn :prefix "Workflow: "
                       :options (%make-cycle-options *diffusion-default-workflows*)
                       :value (diff-app-workflow app) :weight 1
                       :on-change (lambda (btn val)
                                    (declare (ignore btn))
                                    (setf (diff-app-workflow app) val)
                                    (%diff-set-footer app (format nil "ComfyUI workflow: ~A" val)))))
             (wf-row (make-instance 'ui-hstack :id :diff-workflow-row :gap 3 :padding 0
                       :children (list wf-btn)))
             ;; Sampler / Scheduler
             (sampler-btn (make-instance 'ui-cycle-button
                            :id :diff-sampler-btn :prefix "Samp: "
                            :options (%make-cycle-options *diffusion-default-samplers*)
                            :value (diff-app-sampler app) :weight 1 :min-w 120
                            :on-change (lambda (btn val)
                                         (declare (ignore btn))
                                         (setf (diff-app-sampler app) val))))
             (sched-btn (make-instance 'ui-cycle-button
                          :id :diff-scheduler-btn :prefix "Sched: "
                          :options (%make-cycle-options *diffusion-default-schedulers*)
                          :value (diff-app-scheduler app) :weight 1 :min-w 110
                          :on-change (lambda (btn val)
                                       (declare (ignore btn))
                                       (setf (diff-app-scheduler app) val))))
             ;; Steps / CFG / Batch steppers (all on one tight instrument row!)
             (steps-lbl (make-instance 'ui-label :id :diff-steps-lbl :font :mono-bold :color-role :num
                                       :text (format nil "~D" (diff-app-steps app)) :min-w 22))
             (cfg-lbl (make-instance 'ui-label :id :diff-cfg-lbl :font :mono-bold :color-role :num
                                     :text (%format-cfg-str (diff-app-cfg-scale app)) :min-w 26))
             (batch-lbl (make-instance 'ui-label :id :diff-batch-lbl :font :mono-bold :color-role :num
                                       :text (format nil "~D" (diff-app-batch-count app)) :min-w 16))
             (params-row
               (make-instance 'ui-hstack :gap 3 :padding 0
                 :children
                 (list (make-instance 'ui-label :text "Stp" :font :mono-small)
                       (%btn "-" (lambda ()
                                   (setf (diff-app-steps app) (max 1 (- (diff-app-steps app) 2))
                                         (ui-label-text steps-lbl) (format nil "~D" (diff-app-steps app)))))
                       steps-lbl
                       (%btn "+" (lambda ()
                                   (setf (diff-app-steps app) (min 150 (+ (diff-app-steps app) 2))
                                         (ui-label-text steps-lbl) (format nil "~D" (diff-app-steps app)))))
                       (make-instance 'ui-label :text "CFG" :font :mono-small)
                       (%btn "-" (lambda ()
                                   (setf (diff-app-cfg-scale app) (max 1.0f0 (- (diff-app-cfg-scale app) 0.5f0))
                                         (ui-label-text cfg-lbl) (%format-cfg-str (diff-app-cfg-scale app)))))
                       cfg-lbl
                       (%btn "+" (lambda ()
                                   (setf (diff-app-cfg-scale app) (min 20.0f0 (+ (diff-app-cfg-scale app) 0.5f0))
                                         (ui-label-text cfg-lbl) (%format-cfg-str (diff-app-cfg-scale app)))))
                       (make-instance 'ui-label :text "Qty" :font :mono-small)
                       (%btn "-" (lambda ()
                                   (setf (diff-app-batch-count app) (max 1 (1- (diff-app-batch-count app)))
                                         (ui-label-text batch-lbl) (format nil "~D" (diff-app-batch-count app)))))
                       batch-lbl
                       (%btn "+" (lambda ()
                                   (setf (diff-app-batch-count app) (min 12 (1+ (diff-app-batch-count app)))
                                         (ui-label-text batch-lbl) (format nil "~D" (diff-app-batch-count app))))))))
             ;; Seed row
             (seed-in (make-instance 'ui-text-input
                        :id :diff-seed-input :value (format nil "~D" (diff-app-seed app)) :min-w 72 :weight 1))
             (seed-row
               (make-instance 'ui-hstack :gap 3 :padding 0
                 :children
                 (list (make-instance 'ui-label :text "Seed" :font :mono-small)
                       seed-in
                       (%btn "Rand" (lambda ()
                                      (setf (diff-app-seed app) -1
                                            (ui-value seed-in) "-1")
                                      (%diff-set-footer app "Seed set to Random (-1)")
                                      (ui-play-sound :click))
                             :hint "Use random seed (-1)")
                       (%btn "Reuse" (lambda () (diff-app-reuse-seed app))
                             :hint "Copy seed from selected render [s]"))))
             ;; Primary submit + cancel buttons
             (submit-row
               (make-instance 'ui-hstack :gap 5 :padding 2
                 :children
                 (list (%btn "Queue Render (Ctrl+Enter)"
                             (lambda () (diff-app-queue-render app))
                             :id :diff-btn-queue :primary t
                             :hint "Submit render job(s) to active backend [Ctrl+Enter]")
                       (%btn "" (lambda () (diff-app-cancel-queued app))
                             :id :diff-btn-cancel))))
             (controls-vstack
               (make-instance 'ui-vstack :gap 4 :padding 5 :min-w 340
                 :children
                 (remove nil
                         (list mode-bar
                               img2img-box
                               (make-instance 'ui-label :text "Prompt" :font :mono-bold :color-role :accent)
                               prompt-in
                               style-chips-row
                               anchor-chips-row
                               neg-header-row
                               neg-in
                               (make-instance 'ui-label :text "LoRAs (click to append <lora:name:0.8>)" :font :mono-small :color-role :kw)
                               lora-row
                               (make-instance 'ui-label :text "Resolution & Presets" :font :mono-bold :color-role :accent)
                               size-row
                               size-presets-row1
                               size-presets-row2
                               wf-row
                               (make-instance 'ui-hstack :gap 4 :padding 0 :children (list sampler-btn sched-btn))
                               params-row
                               seed-row
                               submit-row))))
             (left-pane (make-instance 'ui-scroll-view :id :diff-controls-scroll
                          :min-w 390 :shrink-p t :children (list controls-vstack)))

             ;; --- RIGHT DARKROOM PREVIEW & GALLERY COLUMN ---
             (queue-led (make-instance 'ui-status-led :id :diff-queue-led :state :ok))
             (queue-lbl (make-instance 'ui-label :id :diff-queue-label :font :mono-small
                                       :color-role :well :text "QUEUE IDLE" :weight 1))
             (queue-strip (make-instance 'ui-readout-strip :gap 6 :padding 4
                            :children (list queue-led queue-lbl
                                            (%btn "" (lambda () (diff-app-cancel-queued app))
                                                  :id :diff-strip-cancel))))
             (hero-vp (make-instance 'ui-image-viewport :id :diff-hero-viewport
                        :fit-p t :grid-p nil :loupe-p nil :min-w 320 :min-h 220 :weight 2))
             (action-bar
               (make-instance 'ui-hstack :raised-p t :gap 4 :padding 4
                 :children
                 (list (%btn "Viewer [v]" (lambda () (diff-app-open-in-viewer app)) :primary t
                             :hint "Open selected render in Image Viewer & Pixel Loupe [v]")
                       (%btn "Load [u]" (lambda () (diff-app-load-settings app))
                             :hint "Restore prompt/size/steps/CFG/sampler/seed [u]")
                       (%btn "Seed [s]" (lambda () (diff-app-reuse-seed app))
                             :hint "Reuse selected render seed [s]")
                       (%btn "-> img2img [m]" (lambda () (diff-app-send-to-img2img app))
                             :hint "Send selected render to img2img source [m]")
                       (%btn "Copy [y]" (lambda () (diff-app-copy-prompt app))
                             :hint "Copy prompt to clipboard [y]")
                       (%btn "Notes [n]" (lambda () (diff-app-clip-notes app))
                             :hint "Clip prompt/settings/image link to SilverBullet Notes [n]")
                       (%btn "Agent [a]" (lambda () (diff-app-present-to-agent app))
                             :hint "Present generated-image to Agent Desk [a]")
                       (%btn "Inspect [i]" (lambda () (diff-app-inspect app))
                             :hint "Inspect generated-image presentation [i]")
                       (%btn "Delete" (lambda () (diff-app-delete-selected app))
                             :hint "Delete selected render [Delete]"))))
             (meta-prompt (make-instance 'ui-label :id :diff-meta-prompt :font :ui-bold
                                         :color-role :well :text ""))
             (meta-stats (make-instance 'ui-label :id :diff-meta-stats :font :mono-small
                                        :color-role :num :text ""))
             (meta-strip (make-instance 'ui-vstack :well-p t :gap 2 :padding 5
                           :children (list meta-prompt meta-stats)))
             (gallery-hdr (make-instance 'ui-label :id :diff-gallery-hdr :font :mono-small
                                         :color-role :kw :text "GALLERY (0 renders)"))
             (gallery-grid (make-instance 'ui-icon-grid :id :diff-gallery-grid
                             :tile-w 126 :tile-h 100 :gap 8 :padding 6 :min-h 116
                             :action (lambda (g)
                                       (let ((sel (ui-value g)))
                                         (when (typep sel 'generated-image)
                                           (diff-app-select-image app sel))))
                             :on-activate (lambda (g obj)
                                            (declare (ignore g))
                                            (when (typep obj 'generated-image)
                                              (diff-app-open-in-viewer app obj)))))
             (gallery-scroll (make-instance 'ui-scroll-view :id :diff-gallery-scroll
                               :well-p t :shrink-p t :min-h 132 :weight 1
                               :children (list gallery-grid)))
             (right-pane (make-instance 'ui-vstack :gap 5 :padding 4 :min-w 480
                           :children (list queue-strip
                                           hero-vp
                                           action-bar
                                           meta-strip
                                           gallery-hdr
                                           gallery-scroll)))
             (split (make-instance 'ui-split-pane :orientation :horizontal
                      :sash-position 422 :weight 1
                      :children (list left-pane right-pane)))
             (footer-lbl (make-instance 'ui-label :id :diff-footer-status :font :mono-small
                                        :color-role :muted
                                        :text "Ready — Ctrl+Enter Queue · v Viewer · u Load · s Seed · m img2img · y Copy · n Notes · a Agent · r Refresh"))
             (root-stack (make-instance 'ui-vstack :gap 4 :padding 4
                           :children (list header-strip split footer-lbl))))
        (setf (%diff-endpoint-bar app) ep-bar
              (%diff-model-badge app) model-badge
              (%diff-status-badge app) status-badge
              (%diff-mode-bar app) mode-bar
              (%diff-img2img-box app) img2img-box
              (%diff-src-label app) src-lbl
              (%diff-denoise-slider app) denoise-slider
              (%diff-denoise-label app) denoise-lbl
              (%diff-prompt-input app) prompt-in
              (%diff-neg-input app) neg-in
              (%diff-lora-row app) lora-row
              (%diff-width-input app) w-in
              (%diff-height-input app) h-in
              (%diff-workflow-row app) wf-row
              (%diff-workflow-btn app) wf-btn
              (%diff-sampler-btn app) sampler-btn
              (%diff-scheduler-btn app) sched-btn
              (%diff-steps-label app) steps-lbl
              (%diff-cfg-label app) cfg-lbl
              (%diff-batch-label app) batch-lbl
              (%diff-seed-input app) seed-in
              (%diff-queue-led app) queue-led
              (%diff-queue-label app) queue-lbl
              (%diff-hero-viewport app) hero-vp
              (%diff-meta-prompt-lbl app) meta-prompt
              (%diff-meta-stats-lbl app) meta-stats
              (%diff-gallery-hdr app) gallery-hdr
              (%diff-gallery-grid app) gallery-grid
              (%diff-footer-status app) footer-lbl)
        (ui-attach (ui-app-root app) root-stack)
        (%sync-cancel-buttons app)
        (%diff-sync-form-widgets app)
        (pushnew app *active-diffusion-apps*)
        (session:register-session-poller :diffusion-studio 'poll-diffusion-studio)
        (diff-app-refresh app :fetch-info t :notify-completions nil)
        (ui-focus (ui-app-root app) gallery-grid)))))

;;; ---------------------------------------------------------------------------
;;; 6. Keyboard Dispatch (Ctrl+Enter always submits; darkroom shortcuts outside inputs)
;;; ---------------------------------------------------------------------------

(defmethod win:app-handle-key ((app diffusion-studio-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root)))
    ;; Ctrl+Enter queues render from ANY focus (including inside prompt/neg inputs!)
    (when (and (= state 1) (logbitp 2 mods) (or (= ks #xff0d) (= ks #xff8d)))
      (diff-app-queue-render app)
      (return-from win:app-handle-key t))
    ;; Escape exits text inputs back to gallery grid
    (when (and (= state 1) (= ks #xff1b) (zerop (logand mods #x4c)))
      (when (typep focused 'ui-text-input)
        (ui-focus root (%diff-gallery-grid app))
        (return-from win:app-handle-key t)))
    ;; While typing inside text inputs, forward normally
    (when (typep focused 'ui-text-input)
      (return-from win:app-handle-key (call-next-method)))
    ;; Darkroom shortcuts (no Ctrl/Alt/Super)
    (when (and (= state 1) (zerop (logand mods #x4c)))
      (case ks
        (#x76 (diff-app-open-in-viewer app) (return-from win:app-handle-key t))  ; v
        (#x75 (diff-app-load-settings app) (return-from win:app-handle-key t))   ; u
        (#x73 (diff-app-reuse-seed app) (return-from win:app-handle-key t))      ; s
        (#x6d (diff-app-send-to-img2img app) (return-from win:app-handle-key t)) ; m
        (#x79 (diff-app-copy-prompt app) (return-from win:app-handle-key t))     ; y
        (#x6e (diff-app-clip-notes app) (return-from win:app-handle-key t))      ; n
        (#x61 (diff-app-present-to-agent app) (return-from win:app-handle-key t)); a
        (#x69 (diff-app-inspect app) (return-from win:app-handle-key t))         ; i
        (#x72 (diff-app-refresh app :fetch-info t) (ui-play-sound :click)        ; r
              (return-from win:app-handle-key t))
        (#x2f (ui-focus root (%diff-prompt-input app))                           ; /
              (return-from win:app-handle-key t))
        (#xffff (diff-app-delete-selected app) (return-from win:app-handle-key t)))) ; Delete
    (call-next-method)))

;;; ---------------------------------------------------------------------------
;;; 7. Application Registration, Commands & Cross-App Handoff
;;; ---------------------------------------------------------------------------

(define-application diffusion-studio (:title "Diffusion Studio" :default-activity :dev)
  "Native Common Lisp Diffusion Studio darkroom, persistent queue, and gallery for BC-250 / sd-server / ComfyUI."
  (make-instance 'diffusion-studio-app
    :backend (or *initial-diffusion-backend* *diffusion-backend*)
    :endpoint *initial-diffusion-endpoint*))

(defun diffusion-set-prompt (prompt)
  "Replace the prompt in the session's sole open Diffusion Studio.
Return true on delivery. Do not create a window, probe an endpoint or queue work."
  (let* ((session session:*active-session*)
         (windows (and session
                       (loop for win in (session:session-native-windows session)
                             when (and (win:native-window-live-p win)
                                       (typep (win:native-window-app win) 'diffusion-studio-app))
                               collect win))))
    (when (and windows (null (rest windows)) (stringp prompt) (plusp (length prompt)))
      (let* ((win (first windows))
             (app (win:native-window-app win))
             (input (%diff-prompt-input app)))
        ;; Use the input's change callback, which keeps the application slot in sync.
        (setf (ui-value input) prompt)
        (ui-text-set-caret input (length prompt))
        (%diff-set-footer app "Prompt received. Review settings before rendering.")
        (setf (win:native-window-dirty-p win) t)
        (and (equal prompt (ui-value input)) (equal prompt (diff-app-prompt app)))))))

(defun open-diffusion-studio (&key backend endpoint)
  "[Deprecated -- use OPEN-MODEL-LAB-IMAGE] Open or focus the legacy Generix Diffusion Studio window."
  (let* ((*initial-diffusion-backend* backend)
         (*initial-diffusion-endpoint* endpoint)
         (win (session:open-session-tool 'diffusion-studio :existing *diffusion-window*)))
    (when (win:native-window-live-p win)
      (setf *diffusion-window* win)
      (let ((app (win:native-window-app win)))
        (when (and backend (not (eq backend (diff-app-backend app))))
          (diff-app-select-endpoint app (or endpoint (backend-endpoint backend)) :backend backend)))
      win)))

(defun send-image-to-diffusion-img2img (path-or-image &key backend endpoint)
  "[Deprecated] Open or focus legacy Diffusion Studio and load PATH-OR-IMAGE as the active img2img source."
  (let ((win (open-diffusion-studio :backend backend :endpoint endpoint)))
    (when (and win (win:native-window-live-p win))
      (let ((app (win:native-window-app win)))
        (diff-app-set-source-image app path-or-image)
        (values win app)))))

(define-command generix.front-panel::open-diffusion-studio ((object presentation-object)) ()
  "[Deprecated -- use open-model-lab-image] Open or focus the legacy Generix Diffusion Studio darkroom."
  (declare (ignore object))
  (open-diffusion-studio))

(define-command send-screenshot-to-diffusion ((shot imgstudio:generix-screenshot)) ()
  "Send this compositor screenshot directly into Diffusion Studio as an img2img source."
  (send-image-to-diffusion-img2img shot))

(define-command send-generix-image-to-diffusion ((image generix-image)) ()
  "Send this GENERIX-IMAGE directly into Diffusion Studio as an img2img source."
  (send-image-to-diffusion-img2img image))

(define-command send-fs-image-to-diffusion ((entry generix.file-browser:fs-image-file)) ()
  "Send this image file from File Browser into Diffusion Studio img2img."
  (send-image-to-diffusion-img2img (generix.file-browser:entry-path entry)))

;; File Browser builds both preview and inspector actions from this generic.
(defmethod generix.file-browser::entry-commands ((entry generix.file-browser:fs-image-file))
  (cons '("Send to Diffusion" send-fs-image-to-diffusion) (call-next-method)))
