;;;; Native Common Lisp Diffusion Studio (generix/diffusion-studio) test suite.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-diffusion-studio.lisp
;;;;   GENERIX_DIFFUSION_CAPTURE=1 sbcl --noinform --non-interactive --load tests/test-diffusion-studio.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.diffusion-studio-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:ds #:generix.diffusion-studio)
                    (#:fb #:generix.file-browser)
                    (#:ag #:generix.agentic)
                    (#:async #:generix.async)
                    (#:json #:generix.json)
                    (#:img #:generix.image)
                    (#:icons #:generix.icons)
                    (#:notif #:generix.notifications)
                    (#:dm #:generix.desktop-menu)))
(in-package #:generix.diffusion-studio-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun list-dir-names (dir)
  (when (probe-file dir)
    (mapcar #'file-namestring (uiop:directory-files dir))))

;;; ---------------------------------------------------------------------------
;;; 1. Pure Unit Tests: Base64, BC-250 JSON/State, ComfyUI Workflows, Chips,
;;;    State Persistence, SilverBullet Notes, Presentations, Icons & Protocol
;;; ---------------------------------------------------------------------------

(defun diffusion-unit-tests (dir)
  ;; 1. Pure-CL Base64 round-trip (empty, 1, 2, 3, binary PNG bytes + data URI prefix)
  (let* ((sample-png (img:encode-rgba-png (make-array (* 4 8 8) :element-type '(unsigned-byte 8)
                                                                :initial-element 173)
                                          8 8))
         (enc-png (ds:base64-encode-octets sample-png))
         (dec-png (ds:base64-decode-string enc-png))
         (dec-uri (ds:base64-decode-string (concatenate 'string "data:image/png;base64," enc-png)))
         (hello-enc (ds:base64-encode-octets (sb-ext:string-to-octets "Generix!" :external-format :utf-8)))
         (hello-dec (sb-ext:octets-to-string (ds:base64-decode-string hello-enc) :external-format :utf-8)))
    (check "Pure-CL Base64 encoder/decoder round-trips text, binary PNG octets, and data:image/png URIs"
      (and (string= "R2VuZXJpeCE=" hello-enc)
           (string= "Generix!" hello-dec)
           (equalp sample-png dec-png)
           (equalp sample-png dec-uri)
           (zerop (length (ds:base64-decode-string ""))))))

  ;; 2. Protocol compliance & preconfigured endpoints
  (check "image-gen-backend-protocol is registered and all 4 backends comply"
    (and (find-protocol 'ds:image-gen-backend-protocol)
         (nth-value 0 (protocol-compliance-report 'ds:image-gen-backend-protocol 'ds:bc250-playground-backend))
         (nth-value 0 (protocol-compliance-report 'ds:image-gen-backend-protocol 'ds:sd-a1111-backend))
         (nth-value 0 (protocol-compliance-report 'ds:image-gen-backend-protocol 'ds:comfyui-workflow-backend))
         (nth-value 0 (protocol-compliance-report 'ds:image-gen-backend-protocol 'ds:mock-diffusion-backend))))

  (check "Preconfigured fleet endpoints include bc250-playground (:8190), bc250-sd (:8189), and chungus2-comfy (:8188)"
    (let ((e1 (ds:find-diffusion-endpoint "bc250-playground"))
          (e2 (ds:find-diffusion-endpoint "bc250-sd"))
          (e3 (ds:find-diffusion-endpoint "chungus2-comfy")))
      (and e1 (eq :bc250-playground (ds:endpoint-kind e1)) (string= "http://192.168.1.67:8190" (ds:endpoint-base-url e1))
           e2 (eq :sd-a1111 (ds:endpoint-kind e2)) (string= "http://192.168.1.67:8189" (ds:endpoint-base-url e2))
           e3 (eq :comfyui (ds:endpoint-kind e3)) (string= "http://192.168.1.104:8188" (ds:endpoint-base-url e3)))))

  ;; 3. BC-250 Playground JSON payload building (txt2img + img2img with PNG data URI) & /api/state + /api/sd-info parsing
  (let* ((src-png (merge-pathnames "img2img-src.png" dir))
         (_ (write-rgba-png src-png (make-array (* 4 16 16) :element-type '(unsigned-byte 8)
                                                            :initial-element 92)
                            16 16))
         (txt-json (ds:bc250-build-job-payload
                    '(:mode :txt2img :prompt "alpine fortress" :negative-prompt "blurry"
                      :width 832 :height 640 :steps 24 :cfg-scale 6.5 :sampler "euler_a"
                      :scheduler "karras" :seed 777)
                    :batch-count 3))
         (txt-parsed (json:parse-json txt-json))
         (i2i-json (ds:bc250-build-job-payload
                    (list :mode :img2img :prompt "litho remix" :negative-prompt ""
                          :width 768 :height 1024 :steps 18 :cfg-scale 5.5
                          :denoising-strength 0.55 :src-image-path src-png)
                    :batch-count 1))
         (i2i-parsed (json:parse-json i2i-json)))
    (declare (ignore _))
    (check "BC-250 Playground job payload encodes txt2img batch and img2img data:image/png;base64 cleanly"
      (and (string= "txt2img" (json:json-field txt-parsed "mode"))
           (string= "alpine fortress" (json:json-field txt-parsed "prompt"))
           (= 832 (json:json-field txt-parsed "width"))
           (= 3 (json:json-field txt-parsed "batch"))
           (= 777 (json:json-field txt-parsed "seed"))
           (string= "img2img" (json:json-field i2i-parsed "mode"))
           (uiop:string-prefix-p "data:image/png;base64," (json:json-field i2i-parsed "init_image"))
           (< (abs (- 0.55 (json:json-field i2i-parsed "denoising_strength"))) 0.01))))

  (let* ((info-json "{\"online\":true,\"model\":\"juggernautXL_v9.safetensors\",\"loras\":[{\"name\":\"painterly-rpg.safetensors\",\"weight\":0.8},\"ink-litho\"],\"samplers\":[\"euler_a\",\"dpm++2m\"],\"schedulers\":[\"karras\",\"ays\"]}")
         (info (ds:bc250-parse-sd-info info-json))
         (state-json "{\"active\":{\"id\":\"j-201\",\"status\":\"running\",\"mode\":\"txt2img\",\"prompt\":\"cozy harbor\",\"width\":832,\"height\":640,\"steps\":24,\"cfg_scale\":6.5,\"sampler\":\"euler_a\",\"scheduler\":\"karras\",\"seed\":111,\"elapsed_s\":3.2},\"queue\":[{\"id\":\"j-202\",\"status\":\"queued\",\"prompt\":\"mountain peak\",\"width\":1024,\"height\":1024,\"steps\":20,\"cfg_scale\":7.0,\"seed\":222}],\"history\":[{\"id\":\"j-200\",\"status\":\"done\",\"mode\":\"txt2img\",\"model\":\"juggernautXL_v9\",\"prompt\":\"chroma litho owl\",\"negative_prompt\":\"blurry\",\"width\":832,\"height\":640,\"steps\":24,\"cfg_scale\":6.5,\"sampler\":\"euler_a\",\"scheduler\":\"karras\",\"seed\":4242,\"elapsed_s\":8.4,\"filename\":\"render_200.png\"}]}")
         (loras (getf info :loras)))
    (multiple-value-bind (q hist)
        (ds:bc250-parse-state state-json :base-url "http://192.168.1.67:8190")
      (check "BC-250 /api/sd-info and /api/state parse model, LoRAs, active/queued jobs, and gallery history"
        (and (getf info :online-p)
             (string= "juggernautXL_v9.safetensors" (getf info :model))
             (= 2 (length loras))
             (string= "<lora:painterly-rpg:0.8>" (ds:lora-snippet (first loras)))
             (string= "ink-litho" (ds:lora-name (second loras)))
             (= 2 (length q))
             (eq :running (ds:job-status (first q)))
             (eq :queued (ds:job-status (second q)))
             (= 1 (length hist))
             (string= "j-200" (ds:job-id (first hist)))
             (= 4242 (ds:job-seed (first hist)))
             (string= "http://192.168.1.67:8190/api/images/render_200.png"
                      (ds:job-remote-image-url (first hist)))))))

  ;; 4. ComfyUI saved workflow injection (01-z-image-turbo & 03-sdxl-lora + custom JSON template)
  (let* ((wf-dir (merge-pathnames "comfy-wfs/" dir))
         (custom-wf (merge-pathnames "99-custom-test.json" wf-dir)))
    (ensure-directories-exist custom-wf)
    (with-open-file (out custom-wf :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string "{\"1\":{\"class_type\":\"CLIPTextEncode\",\"_meta\":{\"title\":\"Positive\"},\"inputs\":{\"text\":\"{{PROMPT}}\"}},\"2\":{\"class_type\":\"KSampler\",\"inputs\":{\"seed\":1,\"steps\":10,\"cfg\":4.0,\"sampler_name\":\"euler\",\"scheduler\":\"simple\"}}}" out))
    (multiple-value-bind (z-json z-graph z-seed)
        (ds:comfyui-build-workflow "01-z-image-turbo"
                                   '(:prompt "vermilion pagoda" :negative-prompt "ugly"
                                     :width 896 :height 512 :steps 8 :cfg-scale 1.5
                                     :sampler "euler" :scheduler "simple" :seed 98765)
                                   :templates-dir wf-dir)
      (multiple-value-bind (sdxl-json sdxl-graph sdxl-seed)
          (ds:comfyui-build-workflow "03-sdxl-lora"
                                     '(:prompt "stone castle <lora:ink-litho:0.7>" :negative-prompt "blur"
                                       :width 1024 :height 1024 :steps 26 :cfg-scale 7.0
                                       :sampler "euler_a" :scheduler "karras" :seed 55555)
                                     :templates-dir wf-dir)
        (let* ((wfs (ds:comfyui-list-workflows wf-dir))
               (z-pos (json:json-field (json:json-field (gethash "4" z-graph) "inputs") "text"))
               (z-lat (json:json-field (gethash "6" z-graph) "inputs"))
               (z-ks (json:json-field (gethash "7" z-graph) "inputs"))
               (s-lora (json:json-field (gethash "2" sdxl-graph) "inputs"))
               (s-pos (json:json-field (json:json-field (gethash "3" sdxl-graph) "inputs") "text"))
               (s-ks (json:json-field (gethash "6" sdxl-graph) "inputs")))
          (check "ComfyUI workflow injection populates 01-z-image-turbo, 03-sdxl-lora (with LoRA extraction), and user JSON workflows"
            (and (plusp (length z-json)) (plusp (length sdxl-json))
                 (member "01-z-image-turbo" wfs :test #'string=)
                 (member "03-sdxl-lora" wfs :test #'string=)
                 (member "99-custom-test" wfs :test #'string=)
                 (= 98765 z-seed)
                 (string= "vermilion pagoda" z-pos)
                 (= 896 (json:json-field z-lat "width"))
                 (= 512 (json:json-field z-lat "height"))
                 (= 8 (json:json-field z-ks "steps"))
                 (= 55555 sdxl-seed)
                 (string= "stone castle" s-pos)
                 (string= "ink-litho.safetensors" (json:json-field s-lora "lora_name"))
                 (< (abs (- 0.7 (json:json-field s-lora "strength_model"))) 0.01)
                 (string= "euler_ancestral" (json:json-field s-ks "sampler_name"))))))))

  ;; 5. Style, optional custom anchor, and LoRA prompt chip insertion
  (check "Default *diffusion-anchor-chips* has no hardcoded character presets"
    (null ds:*diffusion-anchor-chips*))
  (let* ((ds:*diffusion-anchor-chips* '(("+ Brass" . "weathered brass trim, warm patina")))
         (p0 "moonlit harbor")
         (p1 (ds:diffusion-append-snippet p0 (cdr (assoc "Chroma Litho" ds:*diffusion-style-chips* :test #'string=))))
         (p2 (ds:diffusion-append-snippet p1 (cdr (assoc "+ Brass" ds:*diffusion-anchor-chips* :test #'string=))))
         (p3 (ds:diffusion-append-lora p2 "ink-litho" :weight 0.8f0))
         (p4 (ds:diffusion-append-lora p3 "ink-litho" :weight 0.8f0)))
    (check "Style, optional anchor, and LoRA chips append cleanly without duplicating existing tags"
      (and (search "moonlit harbor" p3)
           (search "chroma lithograph" p3)
           (search "weathered brass" p3)
           (search "<lora:ink-litho:0.8>" p3)
           (string= p3 p4))))

  ;; 6. Persistent local state round-trip (atomic write, safe *read-eval* nil)
  (let* ((st-dir (merge-pathnames "diff-state/" dir))
         (st-path (merge-pathnames "diffusion-studio.sexp" st-dir))
         (st (ds:make-diffusion-local-state
              :endpoint-id "chungus2-comfy"
              :last-params '(:prompt "saved lighthouse" :width 896 :height 512 :steps 20)
              :history (list (ds:make-diffusion-job :id "hist-1" :status :done
                                                    :prompt "saved lighthouse" :seed 1234)))))
    (ds:save-diffusion-state st st-path)
    (let ((reloaded (ds:load-diffusion-state st-path)))
      (check "diffusion-studio.sexp writes atomically and reloads endpoint, params, and history"
        (and (equal '("diffusion-studio.sexp") (list-dir-names st-dir))
             (string= "chungus2-comfy" (ds:diff-state-endpoint-id reloaded))
             (string= "saved lighthouse" (getf (ds:diff-state-last-params reloaded) :prompt))
             (= 1 (length (ds:diff-state-history reloaded)))
             (= 1234 (ds:job-seed (first (ds:diff-state-history reloaded))))))))

  ;; 7. SilverBullet Markdown clipping (sanitizing SilverBullet live-Lua delimiter)
  (let* ((notes-dir (merge-pathnames "diff-notes/" dir))
         (png-path (merge-pathnames "clip-sample.png" dir))
         (job (ds:make-diffusion-job
               :id "clip-42" :status :done :model "Juggernaut-XL-v9"
               :prompt (concatenate 'string "Safe render with $" "{lua} escaped")
               :negative-prompt "blurry"
               :width 832 :height 640 :steps 24 :cfg-scale 6.5f0
               :sampler "euler_a" :scheduler "karras" :seed 991122
               :image-path png-path :elapsed-s 4.5f0))
         (gi (ds:make-generated-image :job job :path png-path)))
    (multiple-value-bind (path md)
        (ds:clip-generation-to-notes gi :directory notes-dir)
      (let ((disk (uiop:read-file-string path :external-format :utf-8)))
        (check "clip-generation-to-notes writes SilverBullet frontmatter, settings, seed, image link, and strips Lua delimiters"
          (and (probe-file path)
               (string= md disk)
               (search "tags: [clipping, diffusion-studio]" disk)
               (search "seed: 991122" disk)
               (search "Juggernaut-XL-v9" disk)
               (search "file://" disk)
               (not (search (concatenate 'string "$" "{") disk))
               (= 1 (length (list-dir-names notes-dir))))))))

  ;; 8. REPL batch-sweep helper & Mock queue/cancel/delete
  (let* ((cache (merge-pathnames "sweep-cache/" dir))
         (mb (make-instance 'ds:mock-diffusion-backend :cache-dir cache :auto-complete-p nil :seed-demo-p nil))
         (swept (ds:diffusion-batch-sweep mb '(:prompt "cfg sweep test" :width 512 :height 512 :steps 12)
                                          :key :cfg-scale :values '(5.0 7.0 9.0))))
    (multiple-value-bind (q0 h0) (ds:diff-fetch-state mb)
      (let* ((st0 (and (first q0) (ds:job-status (first q0))))
             (st1 (and (second q0) (ds:job-status (second q0))))
             (cancelled (ds:diff-cancel-queued mb)))
        (multiple-value-bind (q1 h1) (ds:diff-fetch-state mb)
          (declare (ignore h1))
          (ds:mock-complete-next-job mb)
          (multiple-value-bind (q2 h2) (ds:diff-fetch-state mb)
            (let* ((done-job (first h2))
                   (png-path (and done-job (ds:diff-fetch-image-file mb done-job cache)))
                   (del-ok (and done-job (ds:diff-delete-job mb (ds:job-id done-job)))))
              (check "REPL batch-sweep, mock queue/cancel-queued/complete/PNG-write/delete work end-to-end"
                (and (= 3 (length swept))
                     (= 3 (length q0)) (zerop (length h0))
                     (eq :running st0)
                     (eq :queued st1)
                     cancelled (= 1 (length q1))
                     (zerop (length q2)) (= 1 (length h2))
                     png-path (probe-file png-path)
                     del-ok (zerop (length (ds:mock-backend-history mb)))))))))))

  ;; 9. Presentations, agentic serialization, Chroma Lithograph icon & Desktop Menu registration
  (let* ((ep (ds:find-diffusion-endpoint "bc250-playground"))
         (job (ds:make-diffusion-job :id "p-99" :status :done :model "SDXL" :prompt "litho dragon"
                                     :width 832 :height 640 :seed 12345))
         (gi (ds:make-generated-image :job job :path (merge-pathnames "p-99.png" dir)))
         (lora (ds:make-lora-spec "ink-litho" :weight 0.8f0))
         (pk-job (ag:serialize-for-agent job))
         (pk-img (ag:serialize-for-agent gi))
         (ic (icons:find-icon :diffusion-studio))
         (ic-alias (icons:find-icon :darkroom))
         (legacy-item (dm:find-desktop-menu-item :diffusion-studio))
         (model-lab-item (dm:find-desktop-menu-item :model-lab)))
    (check "Presentations, serialize-for-agent, 32x32 Chroma Lithograph icon (:diffusion-studio / :darkroom), 10-icon core invariant, and Model Lab menu supersession all pass"
      (and (find-presentation-type 'ds:diffusion-endpoint)
           (find-presentation-type 'ds:diffusion-job)
           (find-presentation-type 'ds:generated-image)
           (find-presentation-type 'ds:lora-spec)
           (eq 'ds:diffusion-endpoint (present-object ep))
           (eq 'ds:diffusion-job (present-object job))
           (eq 'ds:generated-image (present-object gi))
           (eq 'ds:lora-spec (present-object lora))
           (typep pk-job 'ag:agent-context-packet)
           (typep pk-img 'ag:agent-context-packet)
           (search "litho dragon" (ag:packet-markdown pk-job))
           (search "12345" (ag:packet-markdown pk-img))
           ic ic-alias
           (= 32 (icons:icon-width ic) (icons:icon-height ic))
           (= 10 (length (icons:list-icons)))
           (null legacy-item)
           model-lab-item (string-equal "OPEN-MODEL-LAB" (dm:desktop-menu-item-command model-lab-item))))))

;;; ---------------------------------------------------------------------------
;;; 2. Headless wlroots Compositor UI, End-to-End Workflows, Screenshot & 0 B Gate
;;; ---------------------------------------------------------------------------

(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defun render-owner-tests (app original)
  ;; The mock worker posts to the normal channel. Hold its reply outside the
  ;; compositor until we have exercised every pending-refresh action.
  (let* ((old (first (ds:diff-app-gallery app)))
         (job (ds:gen-image-job old))
         (toast (ds::%push-render-toast app job))
         (inbox (ds::diff-app-inbox app))
         (old-seq (ds::%diff-poll-seq app))
         (endpoint (ds:make-diffusion-endpoint :id "other" :name "Other" :kind :mock
                                               :base-url "mock://other"))
         (path (ds:gen-image-path (second (ds:diff-app-gallery app))))
         (other (ds:make-diffusion-job :id "fresh" :endpoint-id "other" :status :done
                                       :image-path path :seed 22))
         (collision (ds:make-diffusion-job :id (ds:job-id job) :endpoint-id "other" :status :done
                                           :image-path path :seed 33 :prompt "Other print"))
         (next (make-instance 'ds:mock-diffusion-backend :seed-demo-p nil :endpoint endpoint
                              :sync-p nil :history (list other collision))))
    (ds:diff-app-send-to-img2img app old)
    (setf (ui-value (ds::%diff-prompt-input app)) "Draft")
    (check "The original render has a staged source and an actionable notification"
      (and (ds:diff-app-src-image-path app) toast (notif::notification-action-fn toast)))
    (ds:diff-app-select-endpoint app endpoint :backend next)
    (unless (sb-ext:wait-for (symbol-value inbox) :timeout 5)
      (error "No mock Diffusion Studio refresh reply"))
    (let ((reply (first (async:channel-drain inbox)))
          (footer (ui-label-text (ds::%diff-footer-status app))))
      (check "Switch clears gallery, metadata, queue and staged pixels while retaining the draft"
        (and (ds::%diff-loading-p app)
             (null (ds:diff-app-selected-image app))
             (null (ds:diff-app-gallery app)) (null (ds:diff-app-history app))
             (null (ds:diff-app-queue app)) (null (ds:diff-app-info app))
             (null (ui-value (ds::%diff-gallery-grid app)))
             (zerop (length (ui-rows (ds::%diff-gallery-grid app))))
             (null (viewport-image (ds::%diff-hero-viewport app)))
             (null (ds:diff-app-src-image-path app))
             (equal "Draft" (ui-value (ds::%diff-prompt-input app)))))
      (async:channel-post inbox (list :error old-seq "late failure"))
      (async:channel-post inbox (list :sync old-seq nil nil (list job) nil))
      (async:channel-post inbox (list :submitted old-seq nil nil (list job)))
      (check "Obsolete cancel, submit and error replies leave the pending refresh alone"
        (and (not (ds::%diff-drain-inbox app))
             (ds::%diff-loading-p app)
             (equal footer (ui-label-text (ds::%diff-footer-status app)))
             (null (ds:diff-app-gallery app))))
      (setf (ds:backend-sync-p next) t)
      (check "Delete during a backend change cannot act on a retained selection"
        (and (not (ds:diff-app-delete-selected app))
             (not (ds:diff-app-delete-selected app old))
             (= 2 (length (ds:mock-backend-history next)))))
      (async:channel-post inbox reply)
      (ds::%diff-drain-inbox app))
    (let ((fresh (first (ds:diff-app-gallery app)))
          (same-id (second (ds:diff-app-gallery app))))
      (funcall (notif::notification-action-fn toast))
      (check "Old toast and same-ID presentation cannot retarget another gallery"
        (and (eq fresh (ds:diff-app-selected-image app))
             (eq collision (ds:gen-image-job same-id))
             (not (ds:diff-app-select-image app old))
             (not (ds:diff-app-load-settings app old))
             (not (ds:diff-app-reuse-seed app old))
             (not (ds:diff-app-send-to-img2img app old))
             (not (ds:diff-app-delete-selected app old))
             (null (ds:diff-app-src-image-path app))
             (equal "Draft" (ds:diff-app-prompt app))
             (member collision (ds:mock-backend-history next))))
      (check "Current selection, settings, img2img and deletion still work"
        (and (ds:diff-app-select-image app same-id)
             (eq collision (ds:diff-app-load-settings app))
             (= 33 (ds:diff-app-reuse-seed app))
             (ds:diff-app-send-to-img2img app)
             (equal (namestring path) (ds:diff-app-src-image-path app))
             (ds:diff-app-delete-selected app)
             (equal (list other) (ds:mock-backend-history next))
             (not (ds:diff-app-select-image app same-id)))))
    (ds:diff-app-select-endpoint app (ds:backend-endpoint original) :backend original)
    (check "Switching back cannot resurrect the first presentation"
      (and (not (ds:diff-app-select-image app old))
           (ds:diff-app-selected-image app)
           (null (ds:diff-app-src-image-path app))))))

(defun compositor-tests (s dir)
  (let* ((cache-dir (merge-pathnames "live-cache/" dir))
         (ds:*diffusion-cache-dir* cache-dir)
         (ds:*diffusion-state-path* (merge-pathnames "live-state/diffusion-studio.sexp" dir))
         (ds:*diffusion-notes-directory* (merge-pathnames "live-notes/" dir))
         (opened-notes nil)
         (ds:*diffusion-open-note-fn* (lambda (path gi) (push (cons path gi) opened-notes)))
         (backend (make-instance 'ds:mock-diffusion-backend
                                 :cache-dir cache-dir
                                 :auto-complete-p nil
                                 :seed-demo-p t))
         (eng (session-engine s)))
    ;; 1. Launch Diffusion Studio with mock backend (3 pre-seeded procedural PNG renders!)
    (let* ((win (ds:open-diffusion-studio :backend backend))
           (app (and win (native-window-app win))))
      (pump s 6)
      (check "Diffusion Studio opens live with mock darkroom, 3 gallery renders, LoRAs, and hero preview"
        (and win (native-window-live-p win)
             (typep app 'ds:diffusion-studio-app)
             (= 3 (length (ds:diff-app-gallery app)))
             (ds:diff-app-selected-image app)
             (not (null (ds:gen-image-image (ds:diff-app-selected-image app))))
             (not (null (ds:gen-image-thumb (ds:diff-app-selected-image app))))
             (= 3 (length (getf (ds:diff-app-info app) :loras)))))

      (let ((generix.llm-chat:*llm-illustrate-fn* nil)
            (old-prompt (ds:diff-app-prompt app))
            (seq (ds::%diff-poll-seq app)))
        (check "An empty message leaves the prompt alone"
          (and (not (generix.llm-chat:llm-illustrate-turn "   "))
               (equal old-prompt (ds:diff-app-prompt app))))
        (let ((text (make-string 400 :initial-element #\a)))
          (check "Illustrate updates the open prompt without a probe or job"
            (and (generix.llm-chat:llm-illustrate-turn text)
                 (equal (subseq text 0 360) (ds:diff-app-prompt app))
                 (equal (ds:diff-app-prompt app) (ui-value (ds::%diff-prompt-input app)))
                 (= seq (ds::%diff-poll-seq app))
                 (null (ds:mock-backend-queue backend))
                 (= 3 (length (ds:mock-backend-history backend)))))))

      ;; Only exercise the label mapping. Never connect or submit a request.
      (unwind-protect
           (dolist (spec '((ds:sd-a1111-backend "Interrupt server" "current render")
                           (ds:comfyui-workflow-backend "Clear server queue" "all waiting")
                           (ds:bc250-playground-backend "Clear server queue" "all waiting")))
             (setf (ds:diff-app-backend app) (make-instance (first spec) :base-url "mock://unused"))
             (ds::%sync-cancel-buttons app)
             (dolist (id '(:diff-btn-cancel :diff-strip-cancel))
               (let ((button (ui-find-node (ui-app-root app) id)))
                 (check "Both cancellation controls describe the active backend's scope"
                   (and (equal (second spec) (ui-label-text button))
                        (search (third spec) (ui-button-hint button)))))))
        (setf (ds:diff-app-backend app) backend)
        (ds::%sync-cancel-buttons app))

      ;; 2. Apply style chip, LoRA chip, size preset & swap
      (setf (ds:diff-app-prompt app) "ancient coastal observatory"
            (ui-value (ds::%diff-prompt-input app)) "ancient coastal observatory")
      (ds:diff-app-apply-style-chip app "Chroma Litho")
      (ds:diff-app-apply-lora app "ink-litho")
      (ds:diff-app-set-size app 896 512)
      (ds:diff-app-swap-size app)
      (pump s 2)
      (check "Style/LoRA chips and Size Preset/Swap update prompt & resolution controls"
        (and (search "chroma lithograph" (ds:diff-app-prompt app))
             (search "<lora:ink-litho:0.8>" (ds:diff-app-prompt app))
             (= 512 (ds:diff-app-width app))
             (= 896 (ds:diff-app-height app))))

      ;; 3. Queue batch=2 via Ctrl+Enter (1 running + 1 queued), capture live demo screenshot!
      (ds:diff-app-set-size app 832 640)
      (setf (ds:diff-app-batch-count app) 2)
      (app-handle-key app win eng 0 #xff0d 4 1) ; Ctrl+Enter
      (pump s 4)
      (check "Ctrl+Enter submits batch=2 into active queue (1 running + 1 queued)"
        (and (= 2 (length (ds:diff-app-queue app)))
             (eq :running (ds:job-status (first (ds:diff-app-queue app))))
             (eq :queued (ds:job-status (second (ds:diff-app-queue app))))))

      ;; Capture demo screenshot while rich gallery + hero preview + active queue strip are visible!
      (when (uiop:getenvp "GENERIX_DIFFUSION_CAPTURE")
        (capture s "build/diffusion-studio-demo.png"))

      ;; 4. Cancel queued job, then complete running job -> triggers desktop notification toast!
      (notif:dismiss-notification :all)
      (let ((notifs-before (length (notif:list-notifications))))
        (ds:diff-app-cancel-queued app)
        (pump s 2)
        (let ((q-after-cancel (length (ds:diff-app-queue app))))
          (ds:mock-complete-next-job backend)
          (ds:diff-app-refresh app :fetch-info nil :notify-completions t)
          (pump s 4)
          (check "Cancel Queued drops pending job and completing running render updates gallery + fires desktop toast"
            (and (= 1 q-after-cancel)
                 (zerop (length (ds:diff-app-queue app)))
                 (= 4 (length (ds:diff-app-gallery app)))
                 (> (length (notif:list-notifications)) notifs-before)))))
      (notif:dismiss-notification :all)

      ;; 5. Load Settings ('u'), Reuse Seed ('s'), Send to img2img ('m'), and submit img2img job!
      (let* ((second-gi (second (ds:diff-app-gallery app)))
             (target-job (ds:gen-image-job second-gi)))
        (ds:diff-app-select-image app second-gi)
        (app-handle-key app win eng 0 #x75 0 1) ; 'u' Load Settings
        (pump s 2)
        (check "Key 'u' restores prompt, dimensions, steps, sampler, and seed from selected render"
          (and (string= (ds:job-prompt target-job) (ds:diff-app-prompt app))
               (= (ds:job-width target-job) (ds:diff-app-width app))
               (= (ds:job-seed target-job) (ds:diff-app-seed app))))
        ;; Reset seed to -1, then verify 's' restores seed
        (setf (ds:diff-app-seed app) -1 (ui-value (ds::%diff-seed-input app)) "-1")
        (app-handle-key app win eng 0 #x73 0 1) ; 's' Reuse Seed
        (pump s 2)
        (check "Key 's' reuses selected render's seed"
          (= (ds:job-seed target-job) (ds:diff-app-seed app)))
        ;; Send to img2img ('m') and submit an img2img render!
        (app-handle-key app win eng 0 #x6d 0 1) ; 'm' -> img2img
        (setf (ds:diff-app-batch-count app) 1)
        (pump s 2)
        (let ((src-set (ds:diff-app-src-image-path app)))
          (ds:diff-app-queue-render app :batch-count 1)
          (ds:mock-complete-all-jobs backend)
          (ds:diff-app-refresh app :fetch-info nil :notify-completions nil)
          (pump s 3)
          (let ((latest-job (ds:gen-image-job (first (ds:diff-app-gallery app)))))
            (check "Key 'm' switches to img2img with render source and img2img render succeeds"
              (and (eq :img2img (ds:diff-app-mode app))
                   src-set (probe-file src-set)
                   (= 5 (length (ds:diff-app-gallery app)))
                   (eq :img2img (ds:job-mode latest-job))
                   (probe-file (ds:job-image-path latest-job)))))))

      ;; 6. Cross-app handoff: send-image-to-diffusion-img2img + Clip Notes ('n') + Agent ('a') + Viewer ('v') + Delete
      (let* ((red (img:make-generix-image 1 1 '(255 0 0 255)))
             (blue (img:make-generix-image 1 1 '(0 0 255 255)))
             (a (ds:diff-app-set-source-image app red))
             (b (ds:diff-app-set-source-image app blue))
             (c (ds:diff-app-set-source-image app red)))
        (check "Rapid pathless captures each keep their own pixels in the Studio cache"
          (and (= 3 (length (remove-duplicates (list a b c) :test #'equal)))
               (every (lambda (path image)
                        (and (equal (uiop:pathname-directory-pathname path) cache-dir)
                             (equalp (img::read-file-octets path)
                                     (img:encode-rgba-png (img:image-rgba image) 1 1))))
                      (list a b c) (list red blue red)))))

      (let* ((extra-png (merge-pathnames "handoff-shot.png" dir)))
        (write-rgba-png extra-png (make-array (* 4 32 32) :element-type '(unsigned-byte 8)
                                                          :initial-element 200)
                        32 32)
        ;; Open a real Browser on the test folder, then move it away from
        ;; the Studio. Follow the command installed on its actual preview.
        (let ((queued (length (ds:diff-app-queue app)))
              (gallery (length (ds:diff-app-gallery app)))
              (activity (engine-active-activity eng)))
          (ds:diff-app-set-mode app :txt2img)
          (uiop:with-current-directory (dir)
            (generix.ui::activate (ui-find-node (ui-app-root app) :diff-from-file)))
          (pump s 3)
          (let* ((browser (find-if (lambda (w) (typep (native-window-app w) 'fb:file-browser-app))
                                   (session-native-windows s)))
                 (view (native-window-app browser))
                 (sid (surface-entry-id (window-entry browser)))
                 (entry (find (truename extra-png) (fb:browser-entries view)
                              :key #'fb:entry-path :test #'equal)))
            (check "From File opens and focuses a real File Browser on the practice directory"
              (and entry (eql sid (engine-focused-surface-id eng))))
            (engine-move-surface-to-activity eng sid :web)
            (invoke-command 'switch-activity :web)
            (fb::select-entry view entry)
            (pump s 2)
            (labels ((send-button (node)
                       (if (and (typep node 'ui-button)
                                (equal (ui-label-text node) "Send to Diffusion"))
                           node (some #'send-button (ui-active-children node)))))
              (let ((button (send-button (ui-app-root view))))
                (check "The image preview offers Send to Diffusion for that entry"
                  (and button (eq (ui-object button) entry)))
                (generix.ui::activate button)))
            (pump s 3)
            (check "Sending the selected image returns to the existing Studio without starting a render"
              (and (eq activity (engine-active-activity eng))
                   (eql (surface-entry-id (window-entry win)) (engine-focused-surface-id eng))
                   (eq :img2img (ds:diff-app-mode app))
                   (equal (namestring (fb:entry-path entry)) (ds:diff-app-src-image-path app))
                   (= queued (length (ds:diff-app-queue app)))
                   (= gallery (length (ds:diff-app-gallery app)))))
            (invoke-command 'close-window (window-entry browser))
            (pump s 3)))
        (ds:send-image-to-diffusion-img2img extra-png :backend backend)
        (pump s 2)
        (check "send-image-to-diffusion-img2img loads external image/screenshot into img2img source"
          (and (eq :img2img (ds:diff-app-mode app))
               (search "handoff-shot.png" (or (ds:diff-app-src-image-path app) "")))))

      (app-handle-key app win eng 0 #x6e 0 1) ; 'n' Clip to SilverBullet Notes
      (pump s 2)
      (check "Key 'n' clips selected render to SilverBullet Notes"
        (and (= 1 (length opened-notes))
             (probe-file (caar opened-notes))))

      (let ((hist-before (length (ag:list-dispatch-history))))
        (app-handle-key app win eng 0 #x61 0 1) ; 'a' Present to Agent
        (pump s 2)
        (check "Key 'a' dispatches generated-image presentation via present-to-agent"
          (> (length (ag:list-dispatch-history)) hist-before)))

      (let ((viewer-win (ds:diff-app-open-in-viewer app)))
        (pump s 4)
        (check "Key 'v' / diff-app-open-in-viewer pops render into Image Viewer & Pixel Loupe"
          (and viewer-win (native-window-live-p viewer-win)
               (typep (native-window-app viewer-win) 'generix.image-studio:image-viewer-app)))
        (when (and viewer-win (native-window-live-p viewer-win))
          (invoke-command 'close-window (window-entry viewer-win))
          (pump s 4)))

      ;; Delete selected render
      (let ((count-before (length (ds:diff-app-gallery app))))
        (app-handle-key app win eng 0 #xffff 0 1) ; Delete
        (pump s 2)
        (check "Delete key removes selected render from backend and gallery"
          (= (1- count-before) (length (ds:diff-app-gallery app)))))

      ;; 7. Verify async mailbox drain via poll-diffusion-studio
      (let* ((seq (incf (ds::%diff-poll-seq app)))
             (async-job (ds:make-diffusion-job
                         :id "async-777" :status :done :model "AsyncSDXL"
                         :prompt "async mailbox render" :width 512 :height 512 :seed 777
                         :image-path (ds:gen-image-path (first (ds:diff-app-gallery app))))))
        (async:channel-post (ds::diff-app-inbox app)
                            (list :sync seq nil nil (list async-job) nil))
        (pump s 2)
        (check "Session poller poll-diffusion-studio drains async worker mailbox on compositor thread"
          (and (= 1 (length (ds:diff-app-gallery app)))
               (string= "async-777" (ds:job-id (ds:gen-image-job (first (ds:diff-app-gallery app))))))))

      ;; Restore gallery from mock backend & switch back to txt2img before idle gate
      (ds:diff-app-set-mode app :txt2img)
      (ds:diff-app-refresh app :fetch-info t :notify-completions nil)
      (pump s 4)

      (render-owner-tests app backend)
      (ds:diff-app-set-mode app :txt2img)
      (pump s 4)

      ;; 8. Strict 0 B idle allocation gate across 4,096 idle session-step calls
      (notif:dismiss-notification :all)
      (sb-ext:gc :full t)
      (pump s 12)
      (dotimes (i 60) (session-step s :timeout-ms 0))
      (let* ((root (ui-app-root app))
             (paints-before (ui-paint-count root))
             (bytes-before (sb-ext:get-bytes-consed)))
        (dotimes (i 4096) (session-step s :timeout-ms 0))
        (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before)))
          (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
          (check "4096 idle session-step calls allocate 0 B with 0 repaints"
            (and (zerop bytes) (= paints-before (ui-paint-count root)))))))))

(ensure-directories-exist "build/")
(with-checks ("Diffusion Studio Desktop App (generix/diffusion-studio)")
  (with-temp-dir (dir "diffusion-studio-" :in "build/")
    (diffusion-unit-tests dir)
    (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
      (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
    (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect (compositor-tests s dir) (destroy-desktop-session s)))))
(format t "~&Diffusion Studio checks passed.~%")
