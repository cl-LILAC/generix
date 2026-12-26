;;;; Generix Model Lab — Self-teaching parameter registry, diffusion family
;;;; guardrails, prompt anatomy chips, and live wire JSON payload builders.

(in-package #:generix.model-lab)

;;; ---------------------------------------------------------------------------
;;; 1. Pure-CL RFC 8259 JSON Serializer (Compact + Indented Pretty Printer)
;;; ---------------------------------------------------------------------------

(defun %json-escape-string (str out)
  (write-char #\" out)
  (loop for ch across (or str "")
        for code = (char-code ch)
        do (cond
             ((char= ch #\") (write-string "\\\"" out))
             ((char= ch #\\) (write-string "\\\\" out))
             ((char= ch #\Backspace) (write-string "\\b" out))
             ((char= ch #\Page) (write-string "\\f" out))
             ((char= ch #\Newline) (write-string "\\n" out))
             ((char= ch #\Return) (write-string "\\r" out))
             ((char= ch #\Tab) (write-string "\\t" out))
             ((< code 32) (format out "\\u~4,'0X" code))
             (t (write-char ch out))))
  (write-char #\" out))

(defun %json-write-float (num out)
  (let ((d (float num 1.0d0)))
    (cond
      ((or (sb-ext:float-nan-p d) (sb-ext:float-infinity-p d))
       (write-string "null" out))
      ((zerop d) (write-string "0.0" out))
      (t
       (let* ((*read-default-float-format* 'double-float)
              (s (format nil "~,4F" d))
              (end (length s)))
         (loop while (and (> end 2)
                          (char= (char s (1- end)) #\0)
                          (char/= (char s (- end 2)) #\.))
               do (decf end))
         (write-string s out :end end))))))

(defun %json-key-string (k)
  (cond
    ((stringp k) k)
    ((symbolp k) (string-downcase (symbol-name k)))
    (t (princ-to-string k))))

(defun %json-alist-p (obj)
  (let ((len (ignore-errors (list-length obj))))
    (and len (plusp len)
         (every (lambda (x) (and (consp x) (or (stringp (car x)) (symbolp (car x))))) obj))))

(defun %write-indent (depth out)
  (loop repeat (* depth 2) do
    (write-char #\Space out)))

(defun %json-write (obj out &optional pretty-p (depth 0))
  (cond
    ((or (null obj) (eq obj :null)) (write-string "null" out))
    ((eq obj t) (write-string "true" out))
    ((eq obj :false) (write-string "false" out))
    ((eq obj :empty-array) (write-string "[]" out))
    ((eq obj :empty-object) (write-string "{}" out))
    ((stringp obj) (%json-escape-string obj out))
    ((integerp obj)
     (let ((*print-base* 10) (*print-radix* nil))
       (format out "~D" obj)))
    ((or (floatp obj) (rationalp obj)) (%json-write-float obj out))
    ((hash-table-p obj)
     (let ((pairs nil))
       (maphash (lambda (k v) (push (cons (%json-key-string k) v) pairs)) obj)
       (setf pairs (sort pairs #'string< :key #'car))
       (%json-write-pairs pairs out pretty-p depth)))
    ((%json-alist-p obj)
     (%json-write-pairs (mapcar (lambda (kv) (cons (%json-key-string (car kv)) (cdr kv))) obj)
                        out pretty-p depth))
    ((vectorp obj)
     (if (zerop (length obj))
         (write-string "[]" out)
         (progn
           (write-char #\[ out)
           (dotimes (i (length obj))
             (when (plusp i) (write-char #\, out))
             (when pretty-p (terpri out) (%write-indent (1+ depth) out))
             (%json-write (aref obj i) out pretty-p (1+ depth)))
           (when pretty-p (terpri out) (%write-indent depth out))
           (write-char #\] out))))
    ((consp obj)
     (write-char #\[ out)
     (loop for elem in obj for i from 0 do
       (when (plusp i) (write-char #\, out))
       (when pretty-p (terpri out) (%write-indent (1+ depth) out))
       (%json-write elem out pretty-p (1+ depth)))
     (when pretty-p (terpri out) (%write-indent depth out))
     (write-char #\] out))
    ((symbolp obj) (%json-escape-string (string-downcase (symbol-name obj)) out))
    (t (%json-escape-string (princ-to-string obj) out))))

(defun %json-write-pairs (pairs out pretty-p depth)
  (if (null pairs)
      (write-string "{}" out)
      (progn
        (write-char #\{ out)
        (loop for (k . v) in pairs for i from 0 do
          (when (plusp i) (write-char #\, out))
          (when pretty-p (terpri out) (%write-indent (1+ depth) out))
          (%json-escape-string k out)
          (write-string (if pretty-p ": " ":") out)
          (%json-write v out pretty-p (1+ depth)))
        (when pretty-p (terpri out) (%write-indent depth out))
        (write-char #\} out))))

(defun ml-json-encode (obj)
  "Encode Lisp object OBJ (alist, hash-table, vector, list, scalar) to compact RFC 8259 JSON."
  (with-output-to-string (out)
    (%json-write obj out nil 0)))

(defun ml-pretty-json (obj)
  "Encode Lisp object OBJ to readable multi-line indented RFC 8259 JSON for the Raw JSON inspector."
  (with-output-to-string (out)
    (%json-write obj out t 0)))

;;; ---------------------------------------------------------------------------
;;; 2. Pure-CL Base64 Codec (RFC 4648)
;;; ---------------------------------------------------------------------------

(defparameter +ml-b64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defparameter +ml-b64-decode-table+
  (let ((tbl (make-array 256 :element-type 'fixnum :initial-element -1)))
    (dotimes (i 64)
      (setf (aref tbl (char-code (char +ml-b64-alphabet+ i))) i))
    tbl))

(defun ml-base64-encode (octets)
  "Encode octet vector OCTETS into an RFC 4648 Base64 string."
  (let* ((data (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                   octets
                   (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (len (length data))
         (out (make-string (* 4 (ceiling len 3))))
         (alpha +ml-b64-alphabet+)
         (oi 0))
    (loop for i fixnum from 0 below len by 3 do
      (let* ((b0 (aref data i))
             (has1 (< (+ i 1) len))
             (has2 (< (+ i 2) len))
             (b1 (if has1 (aref data (+ i 1)) 0))
             (b2 (if has2 (aref data (+ i 2)) 0))
             (triple (logior (ash b0 16) (ash b1 8) b2)))
        (setf (char out oi)       (char alpha (ldb (byte 6 18) triple))
              (char out (+ oi 1)) (char alpha (ldb (byte 6 12) triple))
              (char out (+ oi 2)) (if has1 (char alpha (ldb (byte 6 6) triple)) #\=)
              (char out (+ oi 3)) (if has2 (char alpha (ldb (byte 6 0) triple)) #\=))
        (incf oi 4)))
    out))

(defun ml-base64-decode (text)
  "Decode RFC 4648 Base64 string TEXT (stripping any data:*;base64, prefix) into an octet vector."
  (let* ((raw (or text ""))
         (comma (and (uiop:string-prefix-p "data:" raw) (position #\, raw)))
         (str (if comma (subseq raw (1+ comma)) raw))
         (len (length str))
         (tbl +ml-b64-decode-table+)
         (out (make-array (max 0 (floor (* len 3) 4))
                          :element-type '(unsigned-byte 8)
                          :adjustable t :fill-pointer 0))
         (buf 0)
         (bits 0))
    (dotimes (i len)
      (let* ((ch (char str i))
             (code (char-code ch)))
        (cond
          ((char= ch #\=) (return))
          ((< code 256)
           (let ((val (aref tbl code)))
             (when (>= val 0)
               (setf buf (logior (ash (logand #xFF buf) 6) val)
                     bits (+ bits 6))
               (when (>= bits 8)
                 (decf bits 8)
                 (vector-push-extend (logand #xFF (ash buf (- bits))) out)
                 (setf buf (logand buf (1- (ash 1 bits)))))))))))
    (let ((res (make-array (length out) :element-type '(unsigned-byte 8))))
      (replace res out)
      res)))

;;; ---------------------------------------------------------------------------
;;; 3. Self-Teaching Parameter Registry (Simple / Lab / Raw JSON)
;;; ---------------------------------------------------------------------------

(defclass param-spec ()
  ((key :initarg :key :reader param-spec-key)
   (label :initarg :label :reader param-spec-label)
   (tier :initarg :tier :initform :simple :reader param-spec-tier)
   (kind :initarg :kind :initform :float :reader param-spec-kind)
   (min :initarg :min :initform 0 :reader param-spec-min)
   (max :initarg :max :initform 1 :reader param-spec-max)
   (step :initarg :step :initform 0.05 :reader param-spec-step)
   (choices :initarg :choices :initform nil :reader param-spec-choices)
   (default :initarg :default :initform nil :reader param-spec-default)
   (title :initarg :title :initform "" :reader param-spec-title)
   (guide :initarg :guide :initform "" :reader param-spec-guide))
  (:documentation "Declarative metadata and educational guide for one inference parameter knob."))

(setf (documentation 'param-spec-key 'function) "Return the keyword identifier of a PARAM-SPEC."
      (documentation 'param-spec-label 'function) "Return the UI display label of a PARAM-SPEC."
      (documentation 'param-spec-tier 'function) "Return the disclosure tier (:SIMPLE or :LAB) of a PARAM-SPEC."
      (documentation 'param-spec-kind 'function) "Return the control kind (:FLOAT, :INT, :BOOL, or :CHOICE) of a PARAM-SPEC."
      (documentation 'param-spec-min 'function) "Return the minimum numeric bound of a PARAM-SPEC."
      (documentation 'param-spec-max 'function) "Return the maximum numeric bound of a PARAM-SPEC."
      (documentation 'param-spec-step 'function) "Return the numeric slider step size of a PARAM-SPEC."
      (documentation 'param-spec-choices 'function) "Return the list of discrete choices for a :CHOICE PARAM-SPEC."
      (documentation 'param-spec-default 'function) "Return the default value of a PARAM-SPEC."
      (documentation 'param-spec-title 'function) "Return the educational field-guide heading of a PARAM-SPEC."
      (documentation 'param-spec-guide 'function) "Return the educational explanation text of a PARAM-SPEC.")

(defun make-param-spec (&rest initargs)
  "Construct a PARAM-SPEC describing one LLM or diffusion parameter knob."
  (apply #'make-instance 'param-spec initargs))

(defparameter *llm-param-specs*
  (list
   (make-param-spec
    :key :temperature :label "temperature" :tier :simple :kind :float
    :min 0.0f0 :max 2.0f0 :step 0.05f0 :default 0.8f0
    :title "temperature (Sampling Heat)"
    :guide "Scales token logits before sampling. 0.0-0.3 stays deterministic for code/JSON; 0.7-1.1 widens phrasing. Pair higher temperatures with min_p so tail garbage stays pruned.")
   (make-param-spec
    :key :max-tokens :label "max_tokens" :tier :simple :kind :int
    :min 64 :max 8192 :step 64 :default 1024
    :title "max_tokens (Output Ceiling)"
    :guide "Maximum completion tokens per reply (including thinking tokens when reasoning is on). Increase for long code blocks or reasoning traces.")
   (make-param-spec
    :key :reasoning-effort :label "reasoning_effort" :tier :simple :kind :choice
    :choices '("auto" "none" "low" "medium" "high" "xhigh" "max") :default "auto"
    :title "reasoning_effort (Caldera / Basalt)"
    :guide "Controls Caldera/Basalt thinking budget per turn (none/low/medium/high/xhigh/max). 'auto' uses the model default; 'none' disables reasoning for fast direct answers.")
   (make-param-spec
    :key :enable-thinking :label "enable_thinking" :tier :simple :kind :bool
    :default t
    :title "enable_thinking (Reasoning Trace)"
    :guide "Sends chat_template_kwargs.enable_thinking. Turn OFF for low-latency prompt expansion, extraction, or quick direct answers on Qwen/Avalon.")
   (make-param-spec
    :key :logprobs :label "logprobs (X-Ray)" :tier :simple :kind :bool
    :default t
    :title "logprobs (Token Probability X-Ray)"
    :guide "Asks llama-server/Avalon for top-5 candidate token probabilities on every generated word so Token X-Ray can shade confidence and branch from runner-ups.")
   (make-param-spec
    :key :min-p :label "min_p" :tier :lab :kind :float
    :min 0.0f0 :max 0.30f0 :step 0.01f0 :default 0.05f0
    :title "min_p (Dynamic Probability Floor)"
    :guide "Drops tokens below min_p * top_token_prob. Adapts automatically: stays laser-focused when the model is sure and opens up creatively when brainstorming. Sweet spot: 0.05.")
   (make-param-spec
    :key :top-p :label "top_p" :tier :lab :kind :float
    :min 0.10f0 :max 1.0f0 :step 0.01f0 :default 0.95f0
    :title "top_p (Nucleus Sampling)"
    :guide "Keeps the smallest set of top tokens whose cumulative probability reaches top_p. Often kept at 0.95-1.0 when min_p is active.")
   (make-param-spec
    :key :top-k :label "top_k" :tier :lab :kind :int
    :min 0 :max 120 :step 1 :default 20
    :title "top_k (Candidate Cap)"
    :guide "Hard ceiling on how many candidate tokens survive at each step (0 disables). Typical local defaults: 20 on Qwen4, 64 on Muse-Glimmer.")
   (make-param-spec
    :key :dry-multiplier :label "dry_multiplier" :tier :lab :kind :float
    :min 0.0f0 :max 1.5f0 :step 0.05f0 :default 0.0f0
    :title "DRY Penalty (Don't Repeat Yourself)"
    :guide "Penalizes repeating multi-token phrases without harming JSON/code punctuation. Try 0.5-0.8 for long creative prose; keep at 0.0 for strict structured code.")
   (make-param-spec
    :key :xtc-probability :label "xtc_probability" :tier :lab :kind :float
    :min 0.0f0 :max 0.8f0 :step 0.05f0 :default 0.0f0
    :title "XTC (Exclude Top Choices)"
    :guide "Occasionally suppresses the #1 most predictable cliche token so phrasing stays surprising. Keep 0.0 for technical work; experiment with 0.2-0.4 for fiction.")
   (make-param-spec
    :key :repeat-penalty :label "repeat_penalty" :tier :lab :kind :float
    :min 1.0f0 :max 1.30f0 :step 0.01f0 :default 1.0f0
    :title "repeat_penalty"
    :guide "Classic per-token repetition dampener. Modern models prefer 1.0-1.05; values above 1.15 can degrade formatting or code syntax."))
  "Ordered list of self-teaching LLM parameter specifications.")

(defparameter *image-param-specs*
  (list
   (make-param-spec
    :key :steps :label "steps" :tier :simple :kind :int
    :min 2 :max 40 :step 1 :default 8
    :title "steps (Denoising Iterations)"
    :guide "How many denoising passes refine the latent image. Distilled turbo models (Z-Image Turbo) peak at 6-10 steps; full SDXL checkpoints want 20-30.")
   (make-param-spec
    :key :cfg-scale :label "cfg_scale" :tier :simple :kind :float
    :min 1.0f0 :max 12.0f0 :step 0.5f0 :default 1.0f0
    :title "cfg_scale (Classifier-Free Guidance)"
    :guide "How hard sampling pushes toward the prompt. Use 1.0 for Z-Image Turbo/Flux; 5.5-7.5 for SDXL. High CFG on distilled models burns highlights and contrast.")
   (make-param-spec
    :key :width :label "width" :tier :simple :kind :choice
    :choices '(512 640 768 832 896 1024) :default 832
    :title "width (Output Pixels)"
    :guide "Image width in multiples of 64. 832x640 renders fast (~35s warm) on BC-250 while keeping Familiar VRAM safe.")
   (make-param-spec
    :key :height :label "height" :tier :simple :kind :choice
    :choices '(512 640 768 832 896 1024) :default 640
    :title "height (Output Pixels)"
    :guide "Image height in multiples of 64. Match aspect ratio to your subject (landscape 832x640, portrait 640x832, square 768x768).")
   (make-param-spec
    :key :sampler :label "sampler" :tier :lab :kind :choice
    :choices '("euler" "euler_a" "dpm++2m" "dpm++2s_a" "heun" "lcm") :default "euler"
    :title "sampler (ODE/SDE Solver)"
    :guide "Numerical solver stepping from noise to image. 'euler' is crisp and deterministic; 'euler_a' injects fresh noise each step for lively variation.")
   (make-param-spec
    :key :scheduler :label "scheduler" :tier :lab :kind :choice
    :choices '("discrete" "karras" "simple" "sgm_uniform" "exponential") :default "discrete"
    :title "scheduler (Noise Schedule)"
    :guide "Controls step spacing across noise levels. 'discrete' matches Z-Image Turbo; 'karras' spends finer steps near the end for SDXL detail.")
   (make-param-spec
    :key :denoising-strength :label "denoising_strength" :tier :lab :kind :float
    :min 0.10f0 :max 1.0f0 :step 0.05f0 :default 0.65f0
    :title "denoising_strength (img2img Blend)"
    :guide "How much of an img2img source sketch/photo is replaced by noise before redrawing. 0.35 preserves outlines; 0.65-0.80 freely reimagines texture and light.")
   (make-param-spec
    :key :seed-locked :label "lock_seed" :tier :lab :kind :bool
    :default nil
    :title "lock_seed (Controlled Experiment)"
    :guide "When ON, reuses the exact same integer seed so toggling a single prompt chip, LoRA weight, or CFG value isolates that one variable."))
  "Ordered list of self-teaching Diffusion parameter specifications.")

(defun find-param-spec (key &optional (domain :llm))
  "Look up a PARAM-SPEC by keyword KEY in DOMAIN (:LLM or :IMAGE)."
  (find key (if (eq domain :image) *image-param-specs* *llm-param-specs*)
        :key #'param-spec-key))

(defun default-llm-params ()
  "Return a fresh plist of default LLM Lab parameters."
  (let ((pl nil))
    (dolist (sp *llm-param-specs*)
      (setf (getf pl (param-spec-key sp)) (param-spec-default sp)))
    pl))

(defun default-image-params ()
  "Return a fresh plist of default Diffusion Lab parameters (tuned for Z-Image Turbo)."
  (let ((pl (list :seed -1)))
    (dolist (sp *image-param-specs*)
      (setf (getf pl (param-spec-key sp)) (param-spec-default sp)))
    pl))

;;; ---------------------------------------------------------------------------
;;; 4. Diffusion Family Guardrails
;;; ---------------------------------------------------------------------------

(defun diffusion-family-guardrail (preset-or-model)
  "Return a plist (:PRESET :STEPS :CFG-SCALE :SAMPLER :SCHEDULER :USES-NEGATIVE-P :NOTES)
for diffusion model name or preset string PRESET-OR-MODEL."
  (let ((s (string-downcase (or preset-or-model ""))))
    (cond
      ((or (search "z-image" s) (search "z_image" s))
       (list :preset "z-image-turbo" :steps 8 :cfg-scale 1.0f0
             :sampler "euler" :scheduler "discrete" :uses-negative-p nil
             :notes "Distilled DiT turbo: keep CFG ~1.0 and 6-10 steps; negative prompt has minimal effect."))
      ((search "lightning" s)
       (list :preset "sdxl-lightning" :steps 6 :cfg-scale 1.5f0
             :sampler "euler_a" :scheduler "sgm_uniform" :uses-negative-p nil
             :notes "Step-distilled SDXL: use 4-8 steps and low CFG (1.0-2.0)."))
      ((search "flux-schnell" s)
       (list :preset "flux-schnell" :steps 4 :cfg-scale 1.0f0
             :sampler "euler" :scheduler "simple" :uses-negative-p nil
             :notes "4-step distilled Flux: CFG 1.0, descriptive prose, no negative prompt."))
      ((search "flux" s)
       (list :preset "flux-dev" :steps 20 :cfg-scale 1.0f0
             :sampler "euler" :scheduler "simple" :uses-negative-p nil
             :notes "Flux Dev: CFG 1.0, prefers natural sentences over tag lists."))
      ((search "qwen-image" s)
       (list :preset "qwen-image" :steps 20 :cfg-scale 4.0f0
             :sampler "euler" :scheduler "simple" :uses-negative-p t
             :notes "Qwen-Image DiT: strong typography and prompt adherence at moderate CFG (2.5-5.0)."))
      (t
       (list :preset "sdxl" :steps 25 :cfg-scale 6.5f0
             :sampler "euler_a" :scheduler "karras" :uses-negative-p t
             :notes "Classic SDXL UNet: responds strongly to CFG (5.0-8.0), negative prompts, and Karras samplers.")))))

;;; ---------------------------------------------------------------------------
;;; 5. Interactive Prompt Anatomy Chips
;;; ---------------------------------------------------------------------------

(defclass prompt-chip ()
  ((category :initarg :category :initform "Subject" :accessor chip-category)
   (text :initarg :text :initform "" :accessor chip-text)
   (enabled-p :initarg :enabled-p :initform t :accessor chip-enabled-p))
  (:documentation "One toggleable prompt anatomy segment (Subject, Lighting, Style, Camera, LoRA)."))

(setf (documentation 'chip-category 'function) "Return or set the category label of a PROMPT-CHIP."
      (documentation 'chip-text 'function) "Return or set the prompt fragment text of a PROMPT-CHIP."
      (documentation 'chip-enabled-p 'function) "Return or set whether a PROMPT-CHIP is active in the compiled prompt.")

(defun make-prompt-chip (category text &key (enabled-p t))
  "Construct a PROMPT-CHIP with CATEGORY, TEXT, and optional ENABLED-P."
  (make-instance 'prompt-chip :category category :text (or text "") :enabled-p enabled-p))

(defun default-prompt-chips ()
  "Return starter toggleable prompt anatomy chips for Image Lab."
  (list
   (make-prompt-chip "Subject" "forgotten lunar observatory built of brass and basalt" :enabled-p t)
   (make-prompt-chip "Lighting" "warm amber lantern glow against cold starlight" :enabled-p t)
   (make-prompt-chip "Style" "painterly sci-fi matte illustration" :enabled-p t)
   (make-prompt-chip "Camera" "wide low-angle 35mm architectural composition" :enabled-p t)
   (make-prompt-chip "LoRA" "<lora:sd_xl_offset_example-lora_1.0:0.6>" :enabled-p nil)))

(defun compile-prompt-chips (chips &optional extra-prompt)
  "Combine enabled PROMPT-CHIP entries and optional EXTRA-PROMPT into one prompt string."
  (let ((parts nil))
    (dolist (c chips)
      (when (and (chip-enabled-p c)
                 (plusp (length (string-trim '(#\Space #\Tab #\Newline) (chip-text c)))))
        (push (string-trim '(#\Space #\Tab #\Newline) (chip-text c)) parts)))
    (let ((extra (string-trim '(#\Space #\Tab #\Newline) (or extra-prompt ""))))
      (when (plusp (length extra))
        (push extra parts)))
    (format nil "~{~A~^, ~}" (nreverse parts))))

;;; ---------------------------------------------------------------------------
;;; 6. Live Wire Payload Builders (Shared Between Execution & Raw JSON View)
;;; ---------------------------------------------------------------------------

(defun build-llm-wire-payload (model messages params &key system-prompt prefill (stream-p nil))
  "Build an OpenAI/llama-server compatible /v1/chat/completions alist from MODEL, MESSAGES, and PARAMS."
  (let ((msg-list nil))
    (when (and (stringp system-prompt)
               (plusp (length (string-trim '(#\Space #\Tab #\Newline) system-prompt))))
      (push (list (cons "role" "system") (cons "content" system-prompt)) msg-list))
    (dolist (m messages)
      (push m msg-list))
    (when (and (stringp prefill) (plusp (length prefill)))
      (push (list (cons "role" "assistant") (cons "content" prefill)) msg-list))
    (let* ((temp (float (or (getf params :temperature) 0.8f0) 1.0f0))
           (max-tok (or (getf params :max-tokens) 1024))
           (min-p (float (or (getf params :min-p) 0.05f0) 1.0f0))
           (top-p (float (or (getf params :top-p) 0.95f0) 1.0f0))
           (top-k (or (getf params :top-k) 20))
           (dry (float (or (getf params :dry-multiplier) 0.0f0) 1.0f0))
           (xtc (float (or (getf params :xtc-probability) 0.0f0) 1.0f0))
           (rep (float (or (getf params :repeat-penalty) 1.0f0) 1.0f0))
           (effort (getf params :reasoning-effort "auto"))
           (effort-str (and (stringp effort) (plusp (length effort))
                            (not (string-equal effort "auto")) effort))
           (think-p (and (getf params :enable-thinking t)
                         (not (and effort-str (string-equal effort-str "none")))))
           (lp-p (getf params :logprobs t))
           (alist (list (cons "model" (or model "qwen4-auto"))
                        (cons "messages" (coerce (nreverse msg-list) 'vector))
                        (cons "temperature" temp)
                        (cons "max_tokens" max-tok)
                        (cons "min_p" min-p)
                        (cons "top_p" top-p)
                        (cons "top_k" top-k)
                        (cons "repeat_penalty" rep)
                        (cons "stream" (if stream-p t :false))
                        (cons "chat_template_kwargs"
                              (list (cons "enable_thinking" (if think-p t :false)))))))
      (when effort-str
        (setf alist (append alist (list (cons "reasoning_effort" effort-str)))))
      (when (plusp dry)
        (setf alist (append alist (list (cons "dry_multiplier" dry)))))
      (when (plusp xtc)
        (setf alist (append alist (list (cons "xtc_probability" xtc)))))
      (when lp-p
        (setf alist (append alist (list (cons "logprobs" t) (cons "top_logprobs" 5)))))
      alist)))

(defun build-image-wire-payload (prompt params &key (negative-prompt "") (mode :txt2img) src-image-uri)
  "Build a BC-250 Playground /api/jobs compatible JSON alist from PROMPT and PARAMS."
  (let* ((seed-locked (getf params :seed-locked))
         (raw-seed (or (getf params :seed) -1))
         (seed (if (and seed-locked (>= raw-seed 0)) raw-seed -1))
         (alist (list (cons "mode" (if (eq mode :img2img) "img2img" "txt2img"))
                      (cons "prompt" (or prompt ""))
                      (cons "negative_prompt" (or negative-prompt ""))
                      (cons "width" (or (getf params :width) 832))
                      (cons "height" (or (getf params :height) 640))
                      (cons "steps" (or (getf params :steps) 8))
                      (cons "cfg_scale" (float (or (getf params :cfg-scale) 1.0f0) 1.0f0))
                      (cons "sampler" (or (getf params :sampler) "euler"))
                      (cons "scheduler" (or (getf params :scheduler) "discrete"))
                      (cons "seed" seed))))
    (when (eq mode :img2img)
      (setf alist (append alist
                          (list (cons "denoising_strength"
                                      (float (or (getf params :denoising-strength) 0.65f0) 1.0f0)))))
      (when (and (stringp src-image-uri) (plusp (length src-image-uri)))
        (setf alist (append alist (list (cons "src_image_b64" src-image-uri))))))
    alist))
