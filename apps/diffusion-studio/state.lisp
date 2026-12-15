;;;; Generix Diffusion Studio — Pure-CL Base64 & JSON serializer, local cache &
;;;; atomic state persistence (~/.local/share/generix/diffusion-studio.sexp),
;;;; SilverBullet Markdown clipping, and REPL batch-sweep helper.

(in-package #:generix.diffusion-studio)

;;; ---------------------------------------------------------------------------
;;; 1. Pure Common Lisp Base64 Encoder & Decoder (RFC 4648)
;;; ---------------------------------------------------------------------------

(defparameter +b64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defparameter +b64-decode-table+
  (let ((tbl (make-array 256 :element-type 'fixnum :initial-element -1)))
    (dotimes (i 64)
      (setf (aref tbl (char-code (char +b64-alphabet+ i))) i))
    tbl))

(defun base64-encode-octets (octets)
  "Encode an octet vector into a standard RFC 4648 Base64 string."
  (let* ((data (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                   octets
                   (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (len (length data))
         (out-len (* 4 (ceiling len 3)))
         (out (make-string out-len))
         (alpha +b64-alphabet+)
         (oi 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) data)
             (type fixnum len out-len oi))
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

(defun base64-decode-string (text)
  "Decode a standard RFC 4648 Base64 string (optionally stripping a data:*;base64, prefix) into octets."
  (let* ((raw (or text ""))
         (comma (and (uiop:string-prefix-p "data:" raw) (position #\, raw)))
         (str (if comma (subseq raw (1+ comma)) raw))
         (len (length str))
         (tbl +b64-decode-table+)
         (out (make-array (max 0 (floor (* len 3) 4))
                          :element-type '(unsigned-byte 8)
                          :adjustable t :fill-pointer 0))
         (buf 0)
         (bits 0))
    (declare (type fixnum len buf bits))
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
;;; 2. Pure Common Lisp JSON Serializer (for curl --data-binary @-)
;;; ---------------------------------------------------------------------------

(defun %write-json-string (str stream)
  (write-char #\" stream)
  (loop for ch across str
        for code = (char-code ch) do
          (cond
            ((char= ch #\") (write-string "\\\"" stream))
            ((char= ch #\\) (write-string "\\\\" stream))
            ((char= ch #\Backspace) (write-string "\\b" stream))
            ((char= ch #\Page) (write-string "\\f" stream))
            ((char= ch #\Newline) (write-string "\\n" stream))
            ((char= ch #\Return) (write-string "\\r" stream))
            ((char= ch #\Tab) (write-string "\\t" stream))
            ((< code 32) (format stream "\\u~4,'0X" code))
            (t (write-char ch stream))))
  (write-char #\" stream))

(defun %write-json-number (num stream)
  (cond
    ((integerp num) (format stream "~D" num))
    (t
     (let* ((d (float num 1.0d0))
            (s (format nil "~,4F" d)))
       ;; Trim trailing fractional zeroes while keeping at least one digit after '.'
       (let ((end (length s)))
         (loop while (and (> end 2)
                          (char= (char s (1- end)) #\0)
                          (char/= (char s (- end 2)) #\.))
               do (decf end))
         (write-string s stream :end end))))))

(defun %json-alist-p (obj)
  (and (consp obj)
       (every (lambda (x) (and (consp x) (or (stringp (car x)) (symbolp (car x))))) obj)))

(defun %write-json-value (obj stream)
  (cond
    ((null obj) (write-string "null" stream))
    ((eq obj t) (write-string "true" stream))
    ((eq obj :false) (write-string "false" stream))
    ((eq obj :empty-array) (write-string "[]" stream))
    ((eq obj :empty-object) (write-string "{}" stream))
    ((stringp obj) (%write-json-string obj stream))
    ((numberp obj) (%write-json-number obj stream))
    ((hash-table-p obj)
     (write-char #\{ stream)
     (let ((first t))
       (maphash (lambda (k v)
                  (unless first (write-char #\, stream))
                  (setf first nil)
                  (%write-json-string (if (stringp k) k (string-downcase (princ-to-string k))) stream)
                  (write-char #\: stream)
                  (%write-json-value v stream))
                obj))
     (write-char #\} stream))
    ((vectorp obj)
     (write-char #\[ stream)
     (dotimes (i (length obj))
       (when (plusp i) (write-char #\, stream))
       (%write-json-value (aref obj i) stream))
     (write-char #\] stream))
    ((%json-alist-p obj)
     (write-char #\{ stream)
     (loop for (k . v) in obj for idx from 0 do
       (when (plusp idx) (write-char #\, stream))
       (%write-json-string (if (stringp k) k (string-downcase (symbol-name k))) stream)
       (write-char #\: stream)
       (%write-json-value v stream))
     (write-char #\} stream))
    ((listp obj)
     (write-char #\[ stream)
     (loop for elem in obj for idx from 0 do
       (when (plusp idx) (write-char #\, stream))
       (%write-json-value elem stream))
     (write-char #\] stream))
    ((symbolp obj)
     (%write-json-string (string-downcase (symbol-name obj)) stream))
    (t
     (%write-json-string (princ-to-string obj) stream))))

(defun diffusion-json-encode (obj)
  "Encode Lisp object OBJ (hash-tables, alists, vectors, strings, numbers, t/:false/nil) as JSON."
  (with-output-to-string (out)
    (%write-json-value obj out)))

;;; ---------------------------------------------------------------------------
;;; 3. Cache & Persistent Local State (~/.local/share/generix/diffusion-studio.sexp)
;;; ---------------------------------------------------------------------------

(defvar *diffusion-cache-dir* nil
  "Optional override for cached rendered PNGs. Defaults to ~/.cache/generix/diffusion-studio/.")

(defun resolve-diffusion-cache-dir ()
  "Return the ensured pathname for cached rendered PNGs."
  (let ((dir (uiop:ensure-directory-pathname
              (or *diffusion-cache-dir*
                  (merge-pathnames ".cache/generix/diffusion-studio/"
                                   (user-homedir-pathname))))))
    (ensure-directories-exist (merge-pathnames ".keep" dir))
    dir))

(defvar *diffusion-state-path* nil
  "Optional override for persistent Diffusion Studio state path.
Defaults to ~/.local/share/generix/diffusion-studio.sexp.")

(defun resolve-diffusion-state-path ()
  (if *diffusion-state-path*
      (pathname *diffusion-state-path*)
      (merge-pathnames ".local/share/generix/diffusion-studio.sexp" (user-homedir-pathname))))

(defclass diffusion-local-state ()
  ((endpoint-id :initarg :endpoint-id :initform "bc250-playground" :accessor diff-state-endpoint-id)
   (last-params :initarg :last-params :initform nil :accessor diff-state-last-params)
   (history :initarg :history :initform nil :accessor diff-state-history))
  (:documentation "Persistent local Diffusion Studio preferences, last prompt/params, and local render history."))

(defun make-diffusion-local-state (&rest initargs)
  (apply #'make-instance 'diffusion-local-state initargs))

(defun %job-to-plist (job)
  (list :id (job-id job)
        :status (job-status job)
        :mode (job-mode job)
        :endpoint-id (job-endpoint-id job)
        :model (job-model job)
        :prompt (job-prompt job)
        :negative-prompt (job-negative-prompt job)
        :width (job-width job)
        :height (job-height job)
        :steps (job-steps job)
        :cfg-scale (float (job-cfg-scale job) 1.0f0)
        :sampler (job-sampler job)
        :scheduler (job-scheduler job)
        :seed (job-seed job)
        :denoising-strength (float (job-denoising-strength job) 1.0f0)
        :src-image-path (and (job-src-image-path job) (namestring (job-src-image-path job)))
        :image-path (and (job-image-path job) (namestring (job-image-path job)))
        :remote-image-url (job-remote-image-url job)
        :elapsed-s (float (job-elapsed-s job) 1.0f0)
        :error-text (job-error-text job)
        :created-at (job-created-at job)))

(defun %plist-to-job (pl)
  (when (and (listp pl) (getf pl :id))
    (make-diffusion-job
     :id (princ-to-string (getf pl :id))
     :status (or (getf pl :status) :done)
     :mode (or (getf pl :mode) :txt2img)
     :endpoint-id (or (getf pl :endpoint-id) "bc250-playground")
     :model (or (getf pl :model) "")
     :prompt (or (getf pl :prompt) "")
     :negative-prompt (or (getf pl :negative-prompt) "")
     :width (or (getf pl :width) 832)
     :height (or (getf pl :height) 640)
     :steps (or (getf pl :steps) 24)
     :cfg-scale (or (getf pl :cfg-scale) 6.5f0)
     :sampler (or (getf pl :sampler) "euler_a")
     :scheduler (or (getf pl :scheduler) "karras")
     :seed (or (getf pl :seed) -1)
     :denoising-strength (or (getf pl :denoising-strength) 0.65f0)
     :src-image-path (getf pl :src-image-path)
     :image-path (getf pl :image-path)
     :remote-image-url (getf pl :remote-image-url)
     :elapsed-s (or (getf pl :elapsed-s) 0.0f0)
     :error-text (getf pl :error-text)
     :created-at (or (getf pl :created-at) (diff-now-unix)))))

(defun load-diffusion-state (&optional (path (resolve-diffusion-state-path)))
  "Load DIFFUSION-LOCAL-STATE safely with *READ-EVAL* bound to NIL."
  (let ((state (make-diffusion-local-state)))
    (when (and path (probe-file path))
      (ignore-errors
        (let ((form (with-open-file (in path :external-format :utf-8)
                      (with-standard-io-syntax
                        (let ((*read-eval* nil)
                              (*package* (find-package '#:generix.diffusion-studio)))
                          (read in nil nil))))))
          (when (and (listp form) (integerp (getf form :version)))
            (when (stringp (getf form :endpoint-id))
              (setf (diff-state-endpoint-id state) (getf form :endpoint-id)))
            (when (listp (getf form :last-params))
              (setf (diff-state-last-params state) (getf form :last-params)))
            (let ((hist nil))
              (dolist (pl (getf form :history))
                (let ((j (%plist-to-job pl)))
                  (when j (push j hist))))
              (setf (diff-state-history state) (nreverse hist)))))))
    state))

(defun save-diffusion-state (state &optional (path (resolve-diffusion-state-path)))
  "Atomically persist DIFFUSION-LOCAL-STATE to PATH via temp file + rename."
  (when (and state path)
    (let ((target (pathname path)))
      (ensure-directories-exist target)
      (let* ((trimmed (subseq (diff-state-history state)
                              0 (min 120 (length (diff-state-history state)))))
             (plists (mapcar #'%job-to-plist trimmed)))
        (uiop:with-temporary-file (:stream out :pathname tmp
                                   :directory (uiop:pathname-directory-pathname target)
                                   :direction :output :prefix ".diffusion-state-"
                                   :external-format :utf-8)
          (with-standard-io-syntax
            (let ((*print-pretty* t)
                  (*print-readably* nil)
                  (*print-escape* t)
                  (*package* (find-package '#:generix.diffusion-studio)))
              (write (list :version 1
                           :endpoint-id (diff-state-endpoint-id state)
                           :last-params (diff-state-last-params state)
                           :history plists)
                     :stream out)
              (terpri out)))
          (finish-output out)
          (close out)
          (uiop:rename-file-overwriting-target tmp target))
        target))))

;;; ---------------------------------------------------------------------------
;;; 4. SilverBullet Markdown Clipping
;;; ---------------------------------------------------------------------------

(defvar *diffusion-notes-directory* nil
  "Optional override for Diffusion Studio SilverBullet clippings directory.")

(defvar *diffusion-open-note-fn* nil
  "Optional hook (PATH GEN-IMAGE) called after clipping a render to SilverBullet Notes.")

(defun resolve-diffusion-notes-directory ()
  "Return the directory pathname for Diffusion Studio SilverBullet clippings."
  (let* ((wb-pkg (find-package :generix.workbench))
         (wb-sym (and wb-pkg (find-symbol "*NOTES-DIR*" wb-pkg)))
         (wb-dir (and wb-sym (boundp wb-sym) (symbol-value wb-sym)))
         (base (or *diffusion-notes-directory*
                   (and wb-dir (merge-pathnames "Clippings/Diffusion/"
                                                (uiop:ensure-directory-pathname wb-dir)))
                   (merge-pathnames "Documents/SilverBulletAiMemory/Clippings/Diffusion/"
                                    (user-homedir-pathname)))))
    (uiop:ensure-directory-pathname base)))

(defun %sanitize-silverbullet-text (text)
  "Prevent literal SilverBullet live-Lua opening sequences in clipped prose."
  (let ((s (or text ""))
        (needle (concatenate 'string "$" "{")))
    (if (not (search needle s))
        s
        (with-output-to-string (out)
          (loop with start = 0
                for hit = (search needle s :start2 start)
                while hit do
                  (write-string s out :start start :end hit)
                  (write-string "$ {" out)
                  (setf start (+ hit 2))
                finally (write-string s out :start start))))))

(defun %slugify-prompt (text &optional (max-len 36))
  (let ((raw (with-output-to-string (out)
               (loop with prev-dash = t
                     for ch across (string-downcase (or text "render")) do
                       (cond
                         ((or (and (char<= #\a ch) (char<= ch #\z))
                              (and (char<= #\0 ch) (char<= ch #\9)))
                          (write-char ch out)
                          (setf prev-dash nil))
                         ((not prev-dash)
                          (write-char #\- out)
                          (setf prev-dash t)))))))
    (let* ((trimmed (string-trim "-" raw))
           (clipped (subseq trimmed 0 (min max-len (length trimmed)))))
      (if (plusp (length clipped)) clipped "render"))))

(defun format-generation-markdown (job-or-image)
  "Format a GENERATED-IMAGE or DIFFUSION-JOB as valid SilverBullet Markdown."
  (let* ((job (if (typep job-or-image 'generated-image)
                  (gen-image-job job-or-image)
                  job-or-image))
         (path (or (and (typep job-or-image 'generated-image) (gen-image-path job-or-image))
                   (and job (job-image-path job))))
         (prompt (%sanitize-silverbullet-text (if job (job-prompt job) "")))
         (neg (%sanitize-silverbullet-text (if job (job-negative-prompt job) "")))
         (iso (diff-format-iso-date))
         (native-path (and path (sb-ext:native-namestring (pathname path)))))
    (with-output-to-string (out)
      (format out "---~%")
      (format out "tags: [clipping, diffusion-studio]~%")
      (format out "date: ~A~%" iso)
      (when job
        (format out "job_id: ~A~%" (job-id job))
        (format out "model: \"~A\"~%" (%sanitize-silverbullet-text (job-model job)))
        (format out "seed: ~D~%" (job-seed job))
        (format out "size: ~Dx~D~%" (job-width job) (job-height job)))
      (format out "---~%")
      (format out "# Diffusion Render ~@[#~A~]~%~%" (and job (job-id job)))
      (when native-path
        (format out "- **Image File:** [~A](file://~A)~%"
                (file-namestring (pathname path)) native-path))
      (when job
        (format out "- **Endpoint:** `~A`  |  **Mode:** `~(~A~)`~%"
                (job-endpoint-id job) (job-mode job))
        (format out "- **Model:** `~A`~%" (%sanitize-silverbullet-text (job-model job)))
        (format out "- **Settings:** `~Dx~D` · `~D steps` · `CFG ~,2F` · `~A / ~A` · `seed ~D`~%"
                (job-width job) (job-height job) (job-steps job)
                (float (job-cfg-scale job) 1.0f0)
                (job-sampler job) (job-scheduler job) (job-seed job))
        (when (eq (job-mode job) :img2img)
          (format out "- **img2img:** denoising `~,2F` · source `~A`~%"
                  (float (job-denoising-strength job) 1.0f0)
                  (or (job-src-image-path job) "(none)")))
        (format out "- **Render Time:** `~,2Fs`~%~%" (float (job-elapsed-s job) 1.0f0)))
      (format out "## Prompt~%~%> ~A~%" prompt)
      (when (plusp (length neg))
        (format out "~%## Negative Prompt~%~%> ~A~%" neg)))))

(defun clip-generation-to-notes (job-or-image &key (directory (resolve-diffusion-notes-directory)))
  "Atomically write JOB-OR-IMAGE's prompt, settings, seed, model, and local PNG link to SilverBullet Notes.
Returns (VALUES PATHNAME MARKDOWN)."
  (let* ((job (if (typep job-or-image 'generated-image)
                  (gen-image-job job-or-image)
                  job-or-image))
         (dir (uiop:ensure-directory-pathname directory))
         (jid (if job (job-id job) (diff-format-timestamp)))
         (slug (%slugify-prompt (if job (job-prompt job) "render")))
         (fname (format nil "diff-~A-~A.md" (%slugify-prompt jid 20) slug))
         (path (merge-pathnames fname dir))
         (md (format-generation-markdown job-or-image)))
    (ensure-directories-exist path)
    (uiop:with-temporary-file (:stream out :pathname tmp
                               :directory dir :direction :output :prefix ".diff-clip-"
                               :external-format :utf-8)
      (write-string md out)
      (finish-output out)
      (close out)
      (uiop:rename-file-overwriting-target tmp path))
    (when *diffusion-open-note-fn*
      (funcall *diffusion-open-note-fn* path job-or-image))
    (values path md)))

;;; ---------------------------------------------------------------------------
;;; 5. REPL Batch-Sweep Helper (e.g., sweep seeds, CFG scales, or steps)
;;; ---------------------------------------------------------------------------

(defun diffusion-batch-sweep (backend base-params &key (key :seed) values)
  "Submit one job per value in VALUES by overriding KEY in BASE-PARAMS plist.
Example:
  (diffusion-batch-sweep backend '(:prompt \"chroma litho lighthouse\" :steps 20)
                         :key :cfg-scale :values '(5.0 6.5 8.0))
Returns the flat list of submitted DIFFUSION-JOB instances."
  (let ((submitted nil))
    (dolist (val values (nreverse submitted))
      (let ((p (copy-list base-params)))
        (setf (getf p key) val)
        (dolist (j (diff-submit-job backend p :batch-count 1))
          (push j submitted))))))
