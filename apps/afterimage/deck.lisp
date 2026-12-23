;;;; LispAmp supplies the audio clock and output surface. A player owns its
;;;; own graph, envelopes, score and history, even for the same saved patch.
(in-package #:generix.afterimage)

(declaim (ftype function copy-input-image clear-media))

(defun saved-patch-keys ()
  ;; @ never occurs in a saved patch name. Both versions of a customized
  ;; factory patch remain reachable and neither needs a rename.
  (loop for path in (uiop:directory-files (patch-directory) "*.sexp")
        for name = (pathname-name path)
        when (ignore-errors (check-patch-name name)) collect name))

(defun deck-library ()
  (append (saved-patch-keys) '("@Nightshift" "@Prismatica" "@Reflections" "@Corona")))

(defun deck-document (name)
  (if (and (stringp name) (plusp (length name)) (char= #\@ (char name 0)))
      (let ((preset (subseq name 1)))
        (values (preset-patch preset) nil (when (string= preset "Nightshift") (nightshift))))
      (load-patch name)))

(defun play-on-deck (key)
  (multiple-value-bind (patch layout mix) (deck-document key)
    (declare (ignore layout))
    (let* ((app (make-instance 'afterimage-app :player-patch patch :player-mix mix))
           (view (preview app)) (clock (audio-clock app))
           (media (uses-media-p patch)) (cover nil))
      (values
       (patch-program patch)
       (lambda (surface program theme)
         ;; Read only the decoded cover already published by this deck.
         ;; A track change needs one upload. No file or network work here.
         (when (and media surface)
           (let ((next (amp:album-art (amp::view-deck surface))))
             (unless (eq next cover)
               (if next (copy-input-image app next t) (clear-media app))
               (setf cover next))))
         (snapshot app)
         (uniforms view program theme))
       (lambda (surface program backend error)
         (declare (ignore program backend))
         (when (and (not error) (last-frame view) (shader-view-canvas surface))
           (blit-bgra-canvas-scaled (last-frame view) (shader-view-canvas surface) 0 0 640 360)))
       (lambda (pcm) (unless (closed-p app) (feed clock pcm)))
       (lambda () (win:app-window-closing app nil))))))

(defun edit-deck-document (key &optional player)
  (if key
      ;; Compile before creating the new window. A missing or broken file
      ;; leaves the old picture on the deck and any open editor alone.
      (multiple-value-bind (patch layout mix) (deck-document key)
        (let* ((window (open-afterimage nil)) (app (and window (win:native-window-app window)))
               (factory (char= #\@ (char key 0))))
          (when app
            (install-patch app patch :replace-text t :layout layout :score mix)
            (set-patch-name app (if factory (subseq key 1) key))
            (unless factory (setf (loaded-name app) key))
            (mark-clean app)
            (let* ((deck (and (uses-media-p patch) (or player (amp::active-deck))))
                   (cover (and deck (amp:album-art deck))))
              (when cover (copy-input-image app cover t)))
            (message-line app "Editing a copy. Save and use Connect to send the new mapping back to LispAmp."))
          window))
      (open-afterimage nil)))

;; These variables are optional in older generations. Installing callbacks
;; also works when the two live packages load in reverse order.
(setf (symbol-value 'amp::*patch-library*) #'deck-library
      (symbol-value 'amp::*patch-loader*) #'play-on-deck
      (symbol-value 'amp::*patch-editor*) #'edit-deck-document)
