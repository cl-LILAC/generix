(in-package #:generix.handbook)

(defclass passage (ui-rich-text)
  ((keys :initarg :keys :reader passage-keys)))

(defun paragraph (parts &key (style :body) keys follow id)
  (make-instance 'passage :parts (if (stringp parts) (vector parts) parts)
                          :style style :keys keys :follow follow :id id))

(defun map-markup (text emit)
  ;; Only local emphasis and inline code have syntax in the interchange.
  ;; Unmatched punctuation is literal, including lone backquote key names.
  (loop with start = 0 while (< start (length text)) do
    (let* ((code (position #\` text :start start))
           (bold (search "**" text :start2 start))
           (mono (and code (or (not bold) (< code bold))))
           (open (if mono code bold))
           (end (and open (if mono (position #\` text :start (1+ open))
                              (search "**" text :start2 (+ 2 open))))))
      (unless end (funcall emit (subseq text start) :plain) (return))
      (funcall emit (subseq text start open) :plain)
      (funcall emit (subseq text (+ open (if mono 1 2)) end) (if mono :mono :bold))
      (setf start (+ end (if mono 1 2))))))

(defmethod map-text-runs ((node passage) emit)
  (let ((code (eq (passage-style node) :code)))
    (loop for part across (passage-parts node) do
          (cond (code (funcall emit part :mono))
                ((stringp part) (map-markup part emit))
                ((equal (item-kind part) "anchor"))
                (t (funcall emit (part-text part (passage-keys node))
                         (if (member (item-kind part) '("sym" "key" "cmd" "setting" "mcp") :test #'equal)
                             :mono :bold)
                               part))))))

;;;; The page owns decoded images. History holds a destination and an offset,
;;;; never an old widget tree or a stack of full-resolution screenshots.
(defclass illustration (ui-article-image) ())

(defun load-illustration (book figure)
  (let* ((root (uiop:pathname-directory-pathname (edition-path book)))
         (path (merge-pathnames (format nil "figures/~A.png" (json-field figure "name")) root)))
    (ignore-errors
      (let ((file (probe-file path)))
        (when (and file (uiop:subpathp file root))
          (make-instance 'illustration :image (generix.image:load-image-file file)
                         :tooltip "Open in Image Viewer"))))))

(defmethod ui-handle-pointer ((node illustration) phase x y button mods)
  (declare (ignore x y mods))
  (when (and (= button 272) (eq phase :press))
    (let ((cmd (find "OPEN-IMAGE-VIEWER" (list-commands) :key #'command-name :test #'string=)))
      (when cmd (invoke-command (command-name cmd) (article-image node)) t))))
