;;;; A board owns documents. Afterimage owns each independent renderer and
;;;; editor window. Tickets and drive handles are never part of the document.
(in-package #:generix.conductor)

(defstruct (route (:constructor route (key target))) key target meter)
(defstruct (studio (:constructor studio (id text ticket))) id text ticket routes stamp (next-frame 0))

(declaim (ftype function change-graph))

(defun control-key (descriptor)
  (let ((id (getf descriptor :id)))
    (unless (keywordp id) (error "Missing Afterimage control ID."))
    (symbol-name id)))

(defun find-control (key descriptors)
  (find key descriptors :key #'control-key :test #'string=))

(defun snapshot-data (snapshot &optional previous)
  ;; Keep edits by stable key, including when GLisp reorders uniforms.
  ;; Never silently cut a cable or transfer it to another exposed knob.
  (let* ((ports (getf snapshot :ports))
         (old (and previous (instrument-knobs previous)))
         (data (instrument (getf snapshot :name) (check-instrument-size (getf snapshot :text)) nil)))
    (unless ports (error "This picture has no exposed controls. Expose a knob in Afterimage first."))
    (dolist (k old)
      (when (and (knob-from k) (not (find-control (knob-key k) ports)))
        (error "Unplug ~A on the board before removing that input." (knob-label k))))
    (let* ((hue (find-control "HUE" ports))
           (ordered (if hue (cons hue (remove hue ports)) ports))
           (knobs
             (loop for d in ordered for i from 0 for key = (control-key d)
                   for match = (find key old :key #'knob-key :test #'string=)
                   collect (knob key (getf d :label)
                                 (if old (and match (knob-shown match)) (< i 4))
                                 (and match (knob-from match))))))
      (unless (some #'knob-shown knobs) (setf (knob-shown (first knobs)) t))
      (setf (instrument-knobs data) knobs))
    (unless (valid-instrument-p (part 1 :instrument 0 0 nil data))
      (error "Invalid Afterimage controls."))
    data))

(defun library-instrument (key)
  (snapshot-data (studio-call "INSTRUMENT-SNAPSHOT" key)))

(defun color-duet ()
  (let ((data (library-instrument "@Corona")))
    (dolist (k (instrument-knobs data))
      (let ((from (cond ((string= (knob-key k) "HUE") 5) ((string= (knob-key k) "GLOW") 6))))
        (setf (knob-shown k) (not (null from)) (knob-from k) from)))
    (let ((nodes (list (part 1 :pin 0 82) (part 2 :swatch 178 82 1)
                       (part 3 :hue 356 0 2) (part 4 :lightness 356 164 2)
                       (part 5 :glide 534 0 3 3000) (part 6 :glide 534 164 4 500)
                       (part 7 :instrument 718 8 nil data))))
      (graph-order nodes :complete t)
      nodes)))

(defun node-studio (app node)
  (find (part-id node) (editors app) :key #'studio-id))

(defun current-studio-p (studio)
  (and studio (ignore-errors (studio-call "INSTRUMENT-EDITOR-VALID-P" (studio-ticket studio)))))

(defun editor-for-control (app descriptor active-only)
  (loop for studio in (editors app)
        thereis (if active-only
                    (some (lambda (r) (and (same-control-p descriptor (route-target r))
                                           (valid-target-p (route-target r)))) (studio-routes studio))
                    (and (current-studio-p studio)
                         (some (lambda (d) (same-control-p descriptor d))
                               (studio-call "INSTRUMENT-EDITOR-TARGETS" (studio-ticket studio)))))))

(defun release-instruments (app)
  (dolist (studio (editors app))
    (dolist (r (studio-routes studio))
      (ignore-errors (studio-call "RELEASE-LIVE-TARGET" (getf (route-target r) :handle))))
    (setf (studio-routes studio) nil)))

(defun detach-editors (app &optional keep)
  ;; Drop the relationship, not the user's window or any unsaved work.
  (setf (editors app)
        (delete-if (lambda (studio)
                     (let ((node (by-id keep (studio-id studio))))
                       (unless (and node (instrument-node-p node)
                                    (eq (studio-text studio) (instrument-text (part-param node))))
                         (ignore-errors (studio-call "DETACH-INSTRUMENT-EDITOR" (studio-ticket studio)))
                         t)))
                   (editors app))))

(defun accept-instrument (ticket snapshot)
  ;; The editor retains a function designator, never a closure over a
  ;; board. Resolve the exact ticket each time, including after undo.
  (when (sh:available-p session:*active-session*)
    (do-studios (app session:*active-session*)
      (let ((studio (find ticket (editors app) :key #'studio-ticket)))
        (when (current-studio-p studio)
          (handler-case
              (let* ((id (studio-id studio)) (node (by-id (parts app) id)))
                (when snapshot
                  (require-stopped app)
                  (let* ((new (snapshot-data snapshot (part-param node)))
                         (copy (copy-graph (parts app))))
                    (setf (part-param (by-id copy id)) new)
                    (graph-order copy)
                    (unless (same-graph-p (parts app) copy)
                      (setf (studio-text studio) (instrument-text new))
                      (change-graph app copy id :fit t))))
                (setf (selected app) id)
                (refresh app)
                (message-line app (if snapshot "Instrument applied. Save the board to keep this copy."
                                      "Back on the board. Apply edits in Afterimage to keep them here."))
                (reveal-board app)
                (return-from accept-instrument t))
            (error (c) (return-from accept-instrument (values nil (princ-to-string c)))))))))
  (values nil "That board is no longer connected."))

(defun ensure-studio (app node)
  (let ((existing (node-studio app node)))
    (when (current-studio-p existing) (return-from ensure-studio existing))
    (when existing (setf (editors app) (delete existing (editors app))))
    (require-stopped app)
    (let* ((text (instrument-text (part-param node)))
           (ticket (studio-call "OPEN-INSTRUMENT-EDITOR" (title node) text #'accept-instrument)))
      (unless ticket (error "Afterimage could not open this instrument."))
      (let ((studio (studio (part-id node) text ticket)))
        (push studio (editors app))
        (ui-invalidate (board app))
        studio))))

(defun edit-inside (app node)
  (with-feedback (app)
    (let ((studio (ensure-studio app node)))
      (multiple-value-bind (ok why)
          (studio-call "REVEAL-INSTRUMENT-EDITOR" (studio-ticket studio))
        (unless ok (error "~A" (or why "Could not reveal this instrument.")))))))

(defun prepare-instruments (app plan)
  ;; Resolve all destinations before listening. Opening, stepping and
  ;; testing a document never call this function.
  (let ((prepared nil))
    (dolist (node plan)
      (when (instrument-node-p node)
        (let* ((studio (ensure-studio app node))
               (controls (studio-call "INSTRUMENT-EDITOR-TARGETS" (studio-ticket studio)))
               (routes nil))
          (dolist (k (node-knobs node))
            (when (knob-from k)
              (let ((d (find-control (knob-key k) controls)))
                (unless (and (valid-target-p d) (equal (knob-label k) (getf d :label)))
                  (error "Check ~A in Afterimage. Return to the top level and apply edits." (knob-label k)))
                (when (or (same-control-p (target app) d) (bound-window d :active-only t))
                  (error "~A is already connected. Stop the other rule first." (knob-label k)))
                (push (route (knob-key k) d) routes))))
          (push (cons studio routes) prepared))))
    (dolist (pair prepared) (setf (studio-routes (car pair)) (cdr pair)))))

(defun drive-instrument (app record)
  (let ((studio (node-studio app (reading-node record))))
    (unless (current-studio-p studio) (error "Instrument closed."))
    (dolist (route (studio-routes studio))
      (let ((input (cdr (assoc (route-key route) (reading-inputs record) :test #'equal))))
        (when input
          (multiple-value-bind (ok why)
              (studio-call "DRIVE-LIVE-TARGET" (getf (route-target route) :handle)
                           (reading-value input) :glide-ms (reading-ms input))
            (unless ok (error "~A" (or why "Control unavailable.")))))))))

(defun studio-picture (studio)
  (when studio (ignore-errors (studio-call "INSTRUMENT-EDITOR-CANVAS" (studio-ticket studio)))))

(defun refresh-picture (app studio now)
  ;; Sample the editor's frame counter at most ten times per second. A
  ;; stopped renderer does not wake the board. Never retain its canvas.
  (when (>= now (studio-next-frame studio))
    (setf (studio-next-frame studio) (+ now (floor internal-time-units-per-second 10)))
    (let ((stamp (nth-value 1 (studio-picture studio))))
      (unless (eql stamp (studio-stamp studio))
        (setf (studio-stamp studio) stamp)
        (ui-invalidate (board app))))))

(defun check-editors (app)
  (let ((now (get-internal-real-time)))
    (dolist (studio (editors app))
      (cond
        ((not (current-studio-p studio))
         (stop-patch app)
         (setf (editors app) (remove studio (editors app)))
         (message-line app "Instrument closed or replaced. Arm again to open the board's copy."))
        (t
         (dolist (r (studio-routes studio))
           (unless (valid-target-p (route-target r))
             (stop-patch app)
             (message-line app "Instrument changed. Check its controls before arming again.")
             (return))
           (let* ((v (studio-call "LIVE-TARGET-LEVEL" (getf (route-target r) :handle)))
                  (mark (when v (round (* v 100)))))
             (unless (eql mark (route-meter r))
               (setf (route-meter r) mark)
               (ui-invalidate (board app)))))
         (refresh-picture app studio now))))))
