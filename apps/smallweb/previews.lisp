;;;; Passive reading aids. Never inherit a subscription, a session or an HTTP header.
(in-package #:generix.smallweb)

(defstruct card title summary thumbnail image)
(defvar *preview-fetch* nil) ; offline fixture transport
(defconstant +preview-pixels+ 4194304)

(defun preview-url-p (url)
  (and (stringp url) (web-p url) (ignore-errors (endpoint url))))

(defun image-link-p (url)
  (let ((path (subseq url 0 (position-if (lambda (ch) (find ch "?#")) url))))
    (some (lambda (suffix) (uiop:string-suffix-p (string-downcase path) suffix))
          '(".png" ".jpg" ".jpeg" ".gif" ".webp"))))

(defun link-metadata (bytes url)
  ;; Read only the beginning of the document. No HTML gets passed to a web view.
  (let* ((head (sb-ext:octets-to-string bytes :end (min 131072 (length bytes))
                 :external-format '(:utf-8 :replacement #\?)))
         (meta nil) (title nil) (skip nil))
    (loop repeat 1024 with i = 0 for a = (position #\< head :start i) while a
          for b = (position #\> head :start a) while b
          for tag = (trim (subseq head (1+ a) b))
          for name = (string-downcase (subseq tag 0 (position-if #'whitespace tag))) do
      (setf i (1+ b))
      (cond (skip (when (equal name skip) (setf skip nil)))
            ((member name '("script" "style" "template") :test #'equal) (setf skip (cat "/" name)))
            ((member name '("/head" "body") :test #'equal) (return))
            ((equal name "title")
             (let ((end (position #\< head :start i)))
               (when end (setf title (unentity (subseq head i end) t)))))
            ((equal name "meta")
             (let ((key (or (html-attr tag "property") (html-attr tag "name")))
                   (value (html-attr tag "content")))
               (when (and key value (nonempty value))
                 (push (cons (string-downcase key) (safe-label (trim value))) meta))))))
    (flet ((field (name) (cdr (assoc name meta :test #'equal))))
      (let* ((headline (or (field "og:title") (and title (nonempty (safe-label title)))))
             (summary (or (field "og:description") (field "description")))
             (image (link-target (make-instance 'feed) url (field "og:image"))))
        (required (or headline summary) "No preview metadata.")
        (make-card :title (short (or headline "") 180) :summary (short (or summary "") 420)
                   :thumbnail (and (preview-url-p image) image))))))

(defun preview-image (bytes)
  (required (<= 12 (length bytes) 4194304) "Invalid image size.")
  (flet ((magic (vector &optional (i 0))
           (not (mismatch vector bytes :start2 i :end2 (+ i (length vector)))))
         (u32 (i) (loop with v = 0 repeat 4 do (setf v (+ (* v 256) (aref bytes i))) (incf i)
                        finally (return v))))
    (cond
      ((magic #(137 80 78 71 13 10 26 10))
       (required (and (>= (length bytes) 33) (<= 1 (u32 16) 8192) (<= 1 (u32 20) 8192)
                      (<= (* (u32 16) (u32 20)) +preview-pixels+))
                 "Image dimensions exceed the preview limit.")
       (generix.image:decode-png-octets bytes))
      (t
       ;; An explicit still-image demuxer, decoder and file-only protocol
       ;; exclude playlists, network protocols and external resource loads.
       (let ((codec (cond ((magic #(255 216 255)) "mjpeg")
                          ((and (magic #(82 73 70 70)) (magic #(87 69 66 80) 8)) "webp")
                          ((magic #(71 73 70 56)) "gif"))))
         (required (and codec (find-executable-in-path "ffmpeg")) "Unsupported image format.")
         (uiop:with-temporary-file (:stream out :pathname tmp :direction :output
                                     :element-type '(unsigned-byte 8) :prefix "folio-image-")
           (sb-posix:chmod tmp #o600)
           (write-sequence bytes out) (close out)
           (generix.image:decode-png-octets
             (bounded (list "ffmpeg" "-nostdin" "-loglevel" "error" "-protocol_whitelist" "file"
                            "-f" "image2pipe" "-threads" "1" "-max_pixels" (princ-to-string +preview-pixels+)
                            "-c:v" codec "-i" (namestring tmp) "-frames:v" "1" "-threads" "1"
                            "-pix_fmt" "rgba" "-f" "image2pipe" "-c:v" "png" "-")
                      5 (* 18 1024 1024)))))))))

(defun fetch-preview (req url image-only)
  (let ((backend (or *preview-fetch* (make-instance 'feed))) (target url))
    (loop repeat 4 do
      (checkpoint req)
      (required (preview-url-p target) "Invalid preview URL.")
      (let ((r (sw-fetch backend (make-request :url target :cancelled (request-cancelled req)))))
        (checkpoint req)
        (case (result-status r)
          (:redirect
           (let ((next (link-target backend target (result-meta r))))
             (required (and (preview-url-p next)
                            (string-equal (nth-value 4 (endpoint target)) (nth-value 4 (endpoint next))))
                       "Preview redirect left the approved site.")
             (setf target next)))
          (:ok
           (let ((data (result-data r)) (type (string-downcase (or (result-mime r) ""))))
             (required (<= (length data) 4194304) "Preview too large.")
             (return-from fetch-preview
               (cond ((or image-only (prefix "image/" type))
                      (make-card :image (preview-image data)))
                     ((or (prefix "text/html" type) (prefix "application/xhtml+xml" type))
                      (link-metadata data target))
                     (t (error "Not an image or an article."))))))
          (otherwise (error "No preview.")))))
    (error "Too many preview redirects.")))

(defun sync-preview-buttons (app)
  ;; Keep the current selection, caret and scroll position on network changes.
  (labels ((update (node)
             (let ((id (ui-id node)))
               (when (and (consp id) (eq (first id) :load-preview))
                 (setf (ui-enabled-p node) (not (offline-p app)))))
             (mapc #'update (ui-active-children node))))
    (update (widget app :scroll))))

(defun preview-controls (app)
  (cancel-load app)
  (prompt app "Previews"
    (list (text-block "Images and links" :title)
          (make-instance 'ui-segmented-bar :id :preview-choice
            :options '((:inline "Inline") (:ask "Ask first") (:text "Text only"))
            :value (preview-mode app)
            :on-change (lambda (n mode)
                         (declare (ignore n))
                         (setf (preview-mode app) mode (expanded app) nil
                               (ui-label-text (widget app :previews))
                               (ecase mode (:inline "Previews / Inline") (:ask "Previews / Ask") (:text "Text only")))
                         (draw-page app nil (before-prompt app))))
          (text-block "Inline shows supplied descriptions and local images. Ask first folds local previews. Text only keeps links and alt text.")
          (text-block "Every download needs your approval, including thumbnails. Previews stay in this window." :caption)
          (ui-btn "Clear downloaded previews"
            (lambda () (setf (previews app) nil (expanded app) nil)
                       (draw-page app nil (before-prompt app)))))))

(defun preview-position (app owner)
  (let* ((id (list :preview owner))
         (n (widget app id))
         (bottom (when n (- (+ (ui-y n) (ui-h n)) (ui-y (widget app :scroll))))))
    (if (and bottom (<= bottom 0)) (list id bottom (offset app)) (offset app))))

(defun prompt-preview (app url image-only &optional (owner url))
  (safely app
    (required (not (offline-p app)) "Offline. No preview requested.")
    (required (preview-url-p url) "Invalid preview address.")
    (let ((backend *preview-fetch*))
      (prompt app "Load once?"
        (remove nil (list (text-block (authority url) :title) (text-block url :code)
              (text-block "This site will see your network address. Folio sends no cookies, account credentials or referring page.")
              (when (prefix "http://" url) (text-block "This connection is unencrypted." :warning))))
        "Load once"
        (lambda ()
          (draw-page app nil (before-prompt app))
          (safely app
            (status app "Loading preview...")
            (reader-task app :preview
              (lambda (req) (let ((*preview-fetch* backend)) (fetch-preview req url image-only)))
              (lambda (reader result)
                (cond ((eq :ok (result-status result))
                       (push (cons url (result-data result)) (previews reader))
                       (when (nthcdr 6 (previews reader)) (setf (cdr (nthcdr 5 (previews reader))) nil))
                       (pushnew url (expanded reader) :test #'equal)
                       (unless (modal-p reader)
                         (draw-page reader (hints reader) (preview-position reader owner))
                         (status reader "Preview loaded." :ok)))
                      (t (status reader "Preview unavailable. Check the format, size or destination." :warn)))))))))))

(defun preview-nodes (app url &key alt supplied local image)
  (let* ((mode (preview-mode app))
         (cached (cdr (assoc url (previews app) :test #'equal)))
         (details (or cached supplied))
         (photo (or image local (and details (card-image details)) (image-link-p url)))
         (open (or (eq mode :inline) (member url (expanded app) :test #'equal)))
         (thumb (and details (card-thumbnail details)))
         (loaded (and thumb (cdr (assoc thumb (previews app) :test #'equal))))
         (caption (and alt (nonempty alt))))
    (labels ((line (s style) (when (and s (nonempty s)) (text-block s style)))
             (load-button (label target image-p)
               (ui-row :padding 0
                 (ui-btn (cat label "  " (short (authority target) 20))
                   (lambda () (prompt-preview app target image-p url))
                   :id (list :load-preview target) :enabled-p (not (offline-p app)))))
             (figure (image) (when image (make-instance 'ui-article-image :image image))))
      (cond ((eq mode :text) (when caption (text-block caption :caption)))
            ((and (not open) (or details local caption))
             (ui-row :padding 0
               (ui-btn (if photo "Show image details" "Show link details")
                 (lambda () (pushnew url (expanded app) :test #'equal)
                            (draw-page app (hints app) (offset app))) :id (list :show-preview url))))
            (t
             (ui-col :padding 0 :gap 5 :id (list :preview url)
               (figure (or local (and details (card-image details))))
               (line caption :caption)
               (when details (line (card-title details) :heading))
               (when details (line (card-summary details) :caption))
               (when (and thumb (preview-url-p thumb))
                 (or (and loaded (figure (card-image loaded))) (load-button "Load thumbnail" thumb t)))
               (unless (or local details)
                 (load-button (if photo "Load image" "Preview link") url photo))))))))

(defun heading-preview (app url supplied)
  "Return a small picture to sit beside a heading, a summary, and a (label function id) action.
Any of them is NIL when there is nothing to show. Nothing here sends a request."
  (let* ((cached (cdr (assoc url (previews app) :test #'equal)))
         (details (or cached supplied)) (thumb (and details (card-thumbnail details)))
         (target (cond ((image-link-p url) url) ((preview-url-p thumb) thumb)))
         (loaded (and target (cdr (assoc target (previews app) :test #'equal))))
         (image (or (and details (card-image details)) (and loaded (card-image loaded))))
         (summary (and details (nonempty (or (card-summary details) ""))))
         (open (or (eq :inline (preview-mode app)) (member url (expanded app) :test #'equal))))
    (flet ((expand () (pushnew url (expanded app) :test #'equal)
                      (draw-page app (hints app) (offset app))))
      (unless (eq :text (preview-mode app))
        (values
          (when (or target image)
            (make-instance 'picture-box :id (list :preview url) :children
              (cond ((and image open) (list (make-instance 'ui-article-image :image image)))
                    (image (list (ui-btn "Show image" #'expand :id (list :show-preview url))))
                    (t (list (ui-btn "Load image" (lambda () (prompt-preview app target t url))
                                     :id (list :load-preview target) :enabled-p (not (offline-p app)))
                             (ui-lbl (cat "from " (short (nth-value 1 (endpoint target)) 20))
                                     :font :mono-small :color-role :muted :align :center))))))
          (when open summary)
          (cond ((and (null details) (not target))
                 (list "Preview link" (lambda () (prompt-preview app url nil url)) (list :load-preview url)))
                ((and summary (not open) (not image))
                 (list "Link details" #'expand (list :show-preview url)))))))))

(defun supplied-card (title summary image)
  (flet ((clean (s n) (and (stringp s) (nonempty (short (safe-label s) n)))))
    (let ((name (clean title 180)) (body (clean summary 420)) (url (and (preview-url-p image) image)))
      (when (or name body url) (make-card :title name :summary body :thumbnail url)))))
