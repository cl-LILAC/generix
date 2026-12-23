;;;; A desktop patch is a small directed graph. An inlet has one upstream
;;;; outlet, an outlet may feed several inlets. No application state here.
(defpackage #:generix.conductor
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:patch #:generix.patch) (#:sh #:generix.shelf)
                    (#:win #:generix.windows) (#:wm #:generix.tier1)
                    (#:session #:generix.session) (#:json #:generix.json))
  (:export #:conductor #:conductor-app #:open-conductor #:open-for-target
           #:swatch-hue))
(in-package #:generix.conductor)

(defstruct (spec (:constructor spec (op name input output help &optional choices)))
  op name input output help choices)

(defparameter *operators*
  (list (spec :pin "Shelf pin" nil :pin
              "Listen for explicit pins. Browsing Recent and copying text stay private.")
        (spec :swatch "Is swatch?" :pin :color
              "Pass the exact RGBA sample. All other pins stop here.")
        (spec :hue "Hue" :color :level
              "Map one color wheel to 0..1. Gray has no hue and stops here.")
        (spec :lightness "Lightness" :color :level
              "Map HSL lightness to 0..1, from black to white.")
        (spec :saturation "Saturation" :color :level
              "Map HSL saturation to 0..1, from gray to vivid.")
        (spec :invert "Invert" :level :level
              "Subtract the incoming level from 1. Preserve glide time.")
        (spec :above "At least" :level :level
              "Pass only levels at or above the selected percentage." '(50 75 90 10 25))
        (spec :glide "Glide" :level :level
              "Set transition time. Afterimage animates on its own clock." '(3000 0 250 500 1000 1500 2000))
        (spec :afterimage "Afterimage" :level nil
              "Drive a chosen control until Stop. Double-click to edit it in Afterimage.")
        (spec :notify "Notify" :color nil
              "Show a desktop notification with the swatch's hex value when armed.")))

(defconstant +max-parts+ 32)
(defstruct (part (:constructor part (id op x y &optional from param)))
  id op x y from param)

(defun description (node) (find (part-op node) *operators* :key #'spec-op))
(defun inlet (node) (spec-input (description node)))
(defun outlet (node) (spec-output (description node)))
(defun title (node) (spec-name (description node)))
(defun by-id (parts id) (find id parts :key #'part-id))
(defun by-op (parts op) (find op parts :key #'part-op))
(defun copy-graph (parts) (mapcar #'copy-part parts))

(defun play-a-color ()
  (list (part 1 :pin 0 0) (part 2 :swatch 178 92 1)
        (part 3 :hue 356 0 2) (part 4 :glide 534 92 3 3000)
        (part 5 :afterimage 712 0 4)))

(defun graph-order (parts &key complete)
  ;; Incomplete drafts are editable and saveable. Only complete graphs
  ;; may consume desktop events. Validate before replacing a working draft.
  (when (> (length parts) +max-parts+) (error "Use at most ~D modules." +max-parts+))
  (let ((order nil) (seen nil))
    (dolist (node parts)
      (unless (and (typep (part-id node) '(integer 1 65535))
                   (typep (part-from node) '(or null (integer 1 65535)))
                   (typep (part-x node) '(integer -65536 65536))
                   (typep (part-y node) '(integer -65536 65536))
                   (description node)
                   (let ((options (spec-choices (description node))))
                     (if options (member (part-param node) options) (null (part-param node)))))
        (error "Invalid module or parameter."))
      (when (member (part-id node) seen) (error "Duplicate module ID."))
      (push (part-id node) seen)
      (when (and (or (null (inlet node)) (null (outlet node)))
                 (not (eq node (by-op parts (part-op node)))))
        (error "The board already has ~A." (title node))))
    (labels ((visit (node trail)
               (when (member node trail) (error "That cable would make an event loop."))
               (unless (member node order)
                 (let ((from (part-from node)))
                   (cond (from
                          (let ((source (by-id parts from)))
                            (unless source (error "Missing upstream module."))
                            (unless (and (inlet node) (eq (outlet source) (inlet node)))
                              (error "~A cannot feed ~A. Check socket types." (title source) (title node)))
                            (visit source (cons node trail))))
                         ((and complete (inlet node)) (error "Connect an input to ~A." (title node)))))
                 (push node order))))
      (dolist (node parts) (visit node nil)))
    (when complete
      (unless (by-op parts :pin) (error "Add a Shelf pin event first."))
      (dolist (node parts)
        (when (and (outlet node) (not (find (part-id node) parts :key #'part-from)))
          (error "Connect the output of ~A." (title node)))))
    (nreverse order)))

(defun hsl (rgba)
  (let* ((r (ldb (byte 8 24) rgba)) (g (ldb (byte 8 16) rgba)) (b (ldb (byte 8 8) rgba))
         (hi (max r g b)) (lo (min r g b)) (span (- hi lo)) (sum (+ hi lo)))
    (values (unless (zerop span)
              (/ (mod (cond ((= hi r) (- g b)) ((= hi g) (+ (* 2 span) (- b r)))
                            (t (+ (* 4 span) (- r g)))) (* 6 span))
                 (* 6f0 span)))
            (if (zerop span) 0f0 (float (/ span (min sum (- 510 sum))) 1f0))
            (/ sum 510f0))))

(defun swatch-hue (rgba)
  "Return hue in turns [0,1) for packed RRGGBBAA, or NIL for an achromatic swatch."
  (values (hsl rgba)))

(defun param-label (node)
  (case (part-op node)
    (:glide (if (zerop (part-param node)) "Instant" (format nil "~D ms" (part-param node))))
    (:above (format nil ">= ~D%" (part-param node)))))

;; Only packed color or :OTHER crosses the Shelf boundary. A trace never
;; holds a Shelf entry, text, a filename, a resolver or a live Lisp object.
(defstruct (reading (:constructor reading (node value label &optional (ms 0))))
  node value label ms)

(defun color-text (rgba) (format nil "#~6,'0X" (ash rgba -8)))
(defun level-text (v) (format nil "~,1F%" (* v 100)))
(defun filtered-p (record) (null (reading-value record)))

(defun evaluate-part (node sample upstream)
  "Compute one trace entry without invoking any desktop action."
  (let ((v (and upstream (reading-value upstream)))
        (ms (if upstream (reading-ms upstream) 0)))
    (flet ((level (n) (reading node n (level-text n) ms))
           (stop (reason) (reading node nil reason)))
      (case (part-op node)
        (:pin (reading node sample (if (eq sample :other) "Other pin" "Swatch")))
        (:swatch (if (eq v :other) (stop "No swatch") (reading node v (color-text v))))
        (:hue (let ((h (swatch-hue v)))
                (if h (reading node h (format nil "~D deg" (mod (round (* h 360)) 360)))
                    (stop "No hue"))))
        (:lightness (level (nth-value 2 (hsl v))))
        (:saturation (level (nth-value 1 (hsl v))))
        (:invert (level (- 1f0 v)))
        (:above (if (>= (* 100 v) (part-param node)) (level v) (stop "Below gate")))
        (:glide (reading node v (param-label node) (part-param node)))
        (:afterimage (level v))
        (:notify (reading node v (color-text v)))))))

(defstruct (run (:constructor start-run (remaining sample)))
  remaining sample records)

(defun record-for (run id)
  (when run (find id (run-records run) :key (lambda (r) (part-id (reading-node r))))))

(defun step-run (run)
  ;; Trim descendants of a blocked inlet now. The next Step must always
  ;; reveal a new reading, including on a surviving parallel branch.
  (when (run-remaining run)
    (let* ((node (pop (run-remaining run)))
           (record (evaluate-part node (run-sample run) (record-for run (part-from node)))))
      (push record (run-records run))
      (loop for next = (first (run-remaining run))
            while next
            for parent = (record-for run (part-from next))
            until (and parent (not (filtered-p parent)))
            do (pop (run-remaining run)))
      record)))
