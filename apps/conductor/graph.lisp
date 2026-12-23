;;;; A desktop patch is a small directed graph. An inlet has one upstream
;;;; outlet, an outlet may feed several inlets. No application state here.
(defpackage #:generix.conductor
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:patch #:generix.patch) (#:sh #:generix.shelf)
                    (#:win #:generix.windows) (#:wm #:generix.tier1)
                    (#:session #:generix.session) (#:json #:generix.json)
                    (#:fp #:generix.front-panel) (#:ed #:generix.editor))
  (:export #:conductor #:conductor-app #:open-conductor #:open-for-target
           #:open-conductor-resident #:stop-all-conductor-rules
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
        (spec :lisp "Lisp" :level :level
              "Pure, fuel-bounded Lisp transform. Double-click to edit live against samples.")
        (spec :afterimage "Afterimage" :level nil
              "Drive a chosen control until Stop. Double-click to edit it in Afterimage.")
        (spec :instrument "Instrument" :level nil
              "Embed a copy of an Afterimage patch. Wire its inputs or double-click to edit inside.")
        (spec :module "Module" nil nil
              "Group filters and transforms with named sockets. Double-click to edit inside.")
        (spec :module-in "Input" nil nil
              "Boundary input socket inside a module. Drag to reorder without breaking cables.")
        (spec :module-out "Output" nil nil
              "Boundary output socket inside a module. Drag to reorder without breaking cables.")
        (spec :notify "Notify" :color nil
              "Show a desktop notification with the swatch's hex value when armed.")
        (spec :build "Build finished" nil :build
              "Listen for completed MicroBench builds. Flash and Erase stay separate.")
        (spec :succeeded "Succeeded?" :build :build
              "Pass successful builds with their project, duration and output.")
        (spec :failed "Failed?" :build :build
              "Pass failed builds, including toolchain errors.")
        (spec :pulse "Pulse" :trigger :level
              "Raise the level to 100% for this long, then release the control." '(1500 3000 5000 250 500 1000))
        (spec :announce "Build notice" :build nil
              "Show the project and build result in a desktop notification.")
        (spec :offer-log "Offer log" :build nil
              "Click the notification to see the output from this exact build.")
        (spec :window "Window" nil :event
              "Follow native and Wayland windows opening and closing. Only the app ID is shared.")
        (spec :activity "Activity" nil :event
              "Follow switches between activities. Filter on the name you enter.")
        (spec :display "Display" nil :event
              "Follow monitor connections and disconnections. The name is the resolution.")
        (spec :port "Serial port" nil :event
              "Follow ttyACM and ttyUSB ports appearing or disappearing. The port stays closed.")
        (spec :folder "Folder" nil :event
              "Listen for saves, moves and deletions in one directory. Only visible file names pass.")
        (spec :timer "Timer" nil :event
              "Tick once per interval while armed. Late ticks never trigger a burst."
              '(5 15 30 60 300 900 1500 3600))
        (spec :arrives "Arrives?" :event :event
              "Pass opens, connections, saves, moves in, activity switches and ticks.")
        (spec :leaves "Leaves?" :event :event
              "Pass closes, disconnections, deletes and moves out.")
        (spec :contains "Name has" :event :event
              "Match part of a name, ignoring case. Text is literal and saved in the patch.")
        (spec :image-ready "Image ready?" :event :event
              "Pass added or saved PNG, JPEG, WebP, GIF, BMP, TIFF and AVIF names. No file is opened.")
        (spec :notice "Event notice" :event nil
              "Show the event and name. Click the notification to inspect this exact run.")))

(defparameter *port-kinds* '(:pin :color :level :build :event :trigger))
(defparameter *lisp-output-kinds* '(:color :level :build :event))

(defun desktop-source-p (op)
  (member op '(:window :activity :display :port :folder :timer)))

(defun desktop-operator-p (op)
  (or (desktop-source-p op) (member op '(:arrives :leaves :contains :image-ready :notice))))

(defun accepts-p (input output)
  ;; A pulse needs only a trigger. A desktop event cannot stand in for
  ;; compiler output, nor can a build flow into a name filter.
  (and input (or (eq input output) (and (eq input :trigger) (member output '(:build :event))))))

(defstruct (observation (:constructor observation (source action name &optional detail)))
  source action name detail)

(defun action-label (event)
  (ecase (observation-action event)
    (:opened "Opened") (:closed "Closed") (:entered "Entered")
    (:connected "Connected") (:disconnected "Disconnected")
    (:saved "Saved") (:moved-in "Moved in") (:moved-out "Moved out")
    (:deleted "Deleted") (:tick "Tick")))

(defun leaving-p (event)
  (member (observation-action event) '(:closed :disconnected :deleted :moved-out)))

(defun image-ready-p (event)
  (and (eq (observation-source event) :folder) (not (leaving-p event))
       (let* ((name (observation-name event)) (dot (position #\. name :from-end t)))
         (and dot (member (subseq name (1+ dot))
                          '("png" "jpg" "jpeg" "webp" "gif" "bmp" "tif" "tiff" "avif")
                          :test #'string-equal)))))

(defun interval-label (seconds)
  (if (< seconds 60) (format nil "~D sec" seconds) (format nil "~D min" (truncate seconds 60))))

(defstruct build-result status project exit-code elapsed-ms lines truncated-p)

(defun passed-p (result) (eq :success (build-result-status result)))

(defun result-label (result)
  (if (passed-p result) "Success" "Failed"))

(defun build-operator-p (op)
  (member op '(:build :succeeded :failed :pulse :announce :offer-log)))

(defconstant +max-parts+ 32)
(defconstant +max-instruments+ 4)
(defconstant +max-modules+ 8)
(defconstant +max-inputs+ 6)
(defconstant +max-instrument-bytes+ 524288)
(defconstant +max-lisp-bytes+ 4096)

;; Snapshot text is immutable. Neither undo history nor a saved patch owns
;; a running editor. A cable names a stable control or port ID, never its row number.
(defstruct (knob (:constructor knob (key label shown &optional from)))
  key label shown from)
(defstruct (instrument (:constructor instrument (name text knobs))) name text knobs)
(defstruct (lisp-code (:constructor lisp-code (name input output source)))
  name input output source)
(defstruct (mport (:constructor mport (key label kind &optional from)))
  key label kind from)
(defstruct (subpatch (:constructor subpatch (name inputs outputs parts)))
  name inputs outputs parts)
(defstruct (part (:constructor part (id op x y &optional from param)))
  id op x y from param)

;;; Wire references: NIL (unwired), integer ID (default sole output),
;;; or (id . port-key) addressing one named output of a :module card.
(defun wire-id (ref)
  (if (consp ref) (car ref) ref))

(defun wire-port (ref)
  (when (consp ref) (cdr ref)))

(defun make-wire (id &optional port)
  (if port (cons id port) id))

(defun short-text-p (text max)
  (and (stringp text) (<= 1 (length text) max) (every #'graphic-char-p text)))

(defun valid-wire-ref-p (ref)
  (or (null ref)
      (typep ref '(integer 1 65535))
      (and (consp ref)
           (typep (car ref) '(integer 1 65535))
           (short-text-p (cdr ref) 64))))

(defun description (node) (find (part-op node) *operators* :key #'spec-op))
(defun lisp-node-p (node) (eq :lisp (part-op node)))
(defun inlet (node)
  (if (and (lisp-node-p node) (lisp-code-p (part-param node)))
      (lisp-code-input (part-param node))
      (spec-input (description node))))
(defun outlet (node)
  (if (and (lisp-node-p node) (lisp-code-p (part-param node)))
      (lisp-code-output (part-param node))
      (spec-output (description node))))
(defun instrument-node-p (node) (eq :instrument (part-op node)))
(defun module-node-p (node) (eq :module (part-op node)))
(defun boundary-node-p (node) (member (part-op node) '(:module-in :module-out)))
(defun module-interior-op-p (op)
  (let ((s (find op *operators* :key #'spec-op)))
    (and s (spec-input s) (spec-output s)
         (not (member op '(:module :module-in :module-out))))))
(defun event-source-node-p (node)
  (and (not (module-node-p node)) (not (boundary-node-p node)) (null (inlet node))))
(defun node-knobs (node) (and (instrument-node-p node) (instrument-knobs (part-param node))))
(defun visible-knobs (node) (count-if #'knob-shown (node-knobs node)))
(defun knob-by-key (node key) (find key (node-knobs node) :key #'knob-key :test #'equal))
(defun module-inputs (node) (and (module-node-p node) (subpatch-inputs (part-param node))))
(defun module-outputs (node) (and (module-node-p node) (subpatch-outputs (part-param node))))
(defun module-input-by-key (node key) (find key (module-inputs node) :key #'mport-key :test #'string=))
(defun module-output-by-key (node key) (find key (module-outputs node) :key #'mport-key :test #'string=))
(defun title (node)
  (cond ((instrument-node-p node) (instrument-name (part-param node)))
        ((module-node-p node) (subpatch-name (part-param node)))
        ((and (lisp-node-p node) (lisp-code-p (part-param node))) (lisp-code-name (part-param node)))
        (t (spec-name (description node)))))
(defun by-id (parts id) (find id parts :key #'part-id))
(defun by-op (parts op) (find op parts :key #'part-op))
(defun source-node (parts) (find-if #'event-source-node-p parts))

(defun clone-subpatch (data)
  (subpatch (copy-seq (subpatch-name data))
            (mapcar (lambda (p) (mport (copy-seq (mport-key p)) (copy-seq (mport-label p))
                                       (mport-kind p)
                                       (let ((f (mport-from p)))
                                         (if (consp f) (cons (car f) (copy-seq (cdr f))) f))))
                    (subpatch-inputs data))
            (mapcar (lambda (p) (mport (copy-seq (mport-key p)) (copy-seq (mport-label p))
                                       (mport-kind p)))
                    (subpatch-outputs data))
            (mapcar #'clone-node (subpatch-parts data))))

(defun clone-node (node)
  (let ((new (copy-part node)))
    (when (consp (part-from new))
      (setf (part-from new) (cons (car (part-from new)) (copy-seq (cdr (part-from new))))))
    (cond
      ((instrument-node-p node)
       (let ((data (part-param node)))
         (setf (part-param new)
               (instrument (instrument-name data) (instrument-text data)
                           (mapcar (lambda (k)
                                     (let ((c (copy-knob k)))
                                       (when (consp (knob-from c))
                                         (setf (knob-from c)
                                               (cons (car (knob-from c)) (copy-seq (cdr (knob-from c))))))
                                       c))
                                   (instrument-knobs data))))))
      ((module-node-p node)
       (setf (part-param new) (clone-subpatch (part-param node))))
      ((and (lisp-node-p node) (lisp-code-p (part-param node)))
       (let ((c (part-param node)))
         (setf (part-param new)
               (lisp-code (copy-seq (lisp-code-name c)) (lisp-code-input c)
                          (lisp-code-output c) (copy-seq (lisp-code-source c))))))
      ((stringp (part-param new))
       (setf (part-param new) (copy-seq (part-param new)))))
    new))

(defun copy-graph (parts) (mapcar #'clone-node parts))

(defun same-mport-p (a b)
  (and (string= (mport-key a) (mport-key b))
       (string= (mport-label a) (mport-label b))
       (eq (mport-kind a) (mport-kind b))
       (equal (mport-from a) (mport-from b))))

(defun same-subpatch-p (a b)
  (and (subpatch-p a) (subpatch-p b)
       (string= (subpatch-name a) (subpatch-name b))
       (= (length (subpatch-inputs a)) (length (subpatch-inputs b)))
       (= (length (subpatch-outputs a)) (length (subpatch-outputs b)))
       (every #'same-mport-p (subpatch-inputs a) (subpatch-inputs b))
       (every #'same-mport-p (subpatch-outputs a) (subpatch-outputs b))
       (same-graph-p (subpatch-parts a) (subpatch-parts b))))

(defun same-lisp-code-p (a b)
  (and (lisp-code-p a) (lisp-code-p b)
       (string= (lisp-code-name a) (lisp-code-name b))
       (eq (lisp-code-input a) (lisp-code-input b))
       (eq (lisp-code-output a) (lisp-code-output b))
       (string= (lisp-code-source a) (lisp-code-source b))))

(defun same-graph-p (a b)
  ;; EQUALP alone would miss case-only edits to shader strings, port keys, Lisp source and labels.
  (and (= (length a) (length b))
       (equalp a b)
       (loop for n in a for m in b
             always (and (equal (part-from n) (part-from m))
                         (cond ((instrument-node-p n)
                                (and (string= (title n) (title m))
                                     (string= (instrument-text (part-param n)) (instrument-text (part-param m)))
                                     (loop for x in (node-knobs n) for y in (node-knobs m)
                                           always (and (string= (knob-key x) (knob-key y))
                                                       (string= (knob-label x) (knob-label y))
                                                       (equal (knob-from x) (knob-from y))))))
                               ((module-node-p n)
                                (same-subpatch-p (part-param n) (part-param m)))
                               ((lisp-node-p n)
                                (same-lisp-code-p (part-param n) (part-param m)))
                               (t (equal (part-param n) (part-param m))))))))

(defun source-wires (node)
  (cond ((instrument-node-p node)
         (loop for k in (node-knobs node) when (knob-from k) collect (knob-from k)))
        ((module-node-p node)
         (loop for p in (module-inputs node) when (mport-from p) collect (mport-from p)))
        ((part-from node) (list (part-from node)))))

(defun source-ids (node)
  (mapcar #'wire-id (source-wires node)))

(defun valid-name-p (name)
  (and (stringp name) (<= 1 (length name) 40)
       (string= name (string-trim " " name))
       (every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z)
                              (char<= #\0 c #\9) (find c " -_")))
              name)))

(defun valid-instrument-p (node)
  (let ((data (part-param node)))
    (and (instrument-p data) (null (part-from node))
         (short-text-p (instrument-name data) 40)
         (every (lambda (ch) (or (alphanumericp ch) (find ch "-_"))) (instrument-name data))
         (stringp (instrument-text data))
         (<= 1 (length (instrument-text data)) +max-instrument-bytes+)
         (<= 1 (length (node-knobs node)) 56)
         (<= 1 (visible-knobs node) +max-inputs+)
         (loop for (k . rest) on (node-knobs node)
               always (and (short-text-p (knob-key k) 128)
                           (short-text-p (knob-label k) 128)
                           (not (find (knob-key k) rest :key #'knob-key :test #'equal))
                           (valid-wire-ref-p (knob-from k))
                           (or (knob-shown k) (not (knob-from k))))))))

(defun valid-lisp-source-text-p (text)
  (and (stringp text) (<= 1 (length text) +max-lisp-bytes+)
       (<= (length (sb-ext:string-to-octets text :external-format :utf-8)) +max-lisp-bytes+)
       (every (lambda (c) (or (graphic-char-p c) (member c '(#\Newline #\Tab #\Return)))) text)))

(defun valid-lisp-code-p (node)
  ;; Structural check only — opening or saving a board never parses or runs Lisp source.
  (let ((data (part-param node)))
    (and (lisp-code-p data)
         (short-text-p (lisp-code-name data) 32)
         (member (lisp-code-input data) *port-kinds*)
         (member (lisp-code-output data) *lisp-output-kinds*)
         (valid-lisp-source-text-p (lisp-code-source data)))))

(declaim (ftype function valid-subpatch-p subpatch-has-op-p expanded-part-count evaluate-module
                compile-lisp-transform evaluate-lisp-part))

(defun output-kind (node &optional port-key)
  (cond ((module-node-p node)
         (let ((p (and port-key (module-output-by-key node port-key))))
           (and p (mport-kind p))))
        ((null port-key) (outlet node))))

(defun play-a-color ()
  (list (part 1 :pin 0 0) (part 2 :swatch 178 92 1)
        (part 3 :hue 356 0 2) (part 4 :glide 534 92 3 3000)
        (part 5 :afterimage 712 0 4)))

(defun wire-dest-pairs (node)
  ;; Return ((wire-ref . required-inlet-kind) ...) for validation.
  (cond ((instrument-node-p node)
         (loop for k in (node-knobs node) when (knob-from k) collect (cons (knob-from k) :level)))
        ((module-node-p node)
         (loop for p in (module-inputs node) when (mport-from p) collect (cons (mport-from p) (mport-kind p))))
        ((part-from node) (list (cons (part-from node) (inlet node))))))

(defun graph-order (parts &key complete)
  ;; Incomplete drafts are editable and saveable. Only complete graphs
  ;; may consume desktop events. Validate before replacing a working draft.
  (when (> (length parts) +max-parts+) (error "Use at most ~D modules." +max-parts+))
  (when (> (count-if #'instrument-node-p parts) +max-instruments+)
    (error "Use at most ~D instruments per board." +max-instruments+))
  (when (> (count-if #'module-node-p parts) +max-modules+)
    (error "Use at most ~D reusable modules per board." +max-modules+))
  (when (> (expanded-part-count parts) +max-parts+)
    (error "Expanded board exceeds ~D modules." +max-parts+))
  (let ((order nil) (seen nil) (source nil))
    (dolist (node parts)
      (when (boundary-node-p node) (error "Boundary sockets belong inside a module."))
      (unless (and (typep (part-id node) '(integer 1 65535))
                   (valid-wire-ref-p (part-from node))
                   (typep (part-x node) '(integer -65536 65536))
                   (typep (part-y node) '(integer -65536 65536))
                   (description node)
                   (let ((options (spec-choices (description node))))
                     (cond ((instrument-node-p node) (valid-instrument-p node))
                           ((module-node-p node) (valid-subpatch-p node :complete complete))
                           ((lisp-node-p node) (valid-lisp-code-p node))
                           ((eq (part-op node) :contains)
                            (or (equal "" (part-param node)) (short-text-p (part-param node) 48)))
                           (options (member (part-param node) options))
                           (t (null (part-param node))))))
        (error "Invalid module or parameter."))
      (when (and complete (lisp-node-p node))
        (compile-lisp-transform (part-param node)))
      (when (member (part-id node) seen) (error "Duplicate module ID."))
      (push (part-id node) seen)
      (when (event-source-node-p node)
        (when source (error "Use one event per board. Put the other event on another board."))
        (setf source node))
      (when (and complete (eq (part-op node) :contains)
                 (zerop (length (string-trim " " (part-param node)))))
        (error "Enter text for Name has before testing or arming."))
      (when (and (not (instrument-node-p node)) (not (module-node-p node))
                 (or (null (inlet node)) (null (outlet node)))
                 (not (eq node (by-op parts (part-op node)))))
        (error "The board already has ~A." (title node))))
    (labels ((visit (node trail)
               (when (member node trail) (error "That cable would make an event loop."))
               (unless (member node order)
                 (let ((pairs (wire-dest-pairs node)))
                   (when (and complete
                              (or (and (inlet node) (null pairs))
                                  (and (module-node-p node) (null pairs))))
                     (error "Connect an input to ~A." (title node)))
                   (dolist (pair pairs)
                     (let* ((ref (car pair)) (need (cdr pair))
                            (up (by-id parts (wire-id ref)))
                            (have (and up (output-kind up (wire-port ref)))))
                       (unless up (error "Missing upstream module."))
                       (unless (accepts-p need have)
                         (error "~A cannot feed ~A. Check socket types." (title up) (title node)))
                       (visit up (cons node trail)))))
                 (push node order))))
      (dolist (node parts) (visit node nil)))
    (when complete
      (unless source (error "Start with an event source."))
      (when (and (or (by-op parts :image-ready)
                     (some (lambda (n) (and (module-node-p n) (subpatch-has-op-p (part-param n) :image-ready)))
                           parts))
                 (not (eq :folder (part-op source))))
        (error "Image ready? needs a Folder source."))
      (dolist (node parts)
        (when (or (outlet node) (module-node-p node))
          (unless (some (lambda (dest) (member (part-id node) (source-ids dest))) parts)
            (error "Connect the output of ~A." (title node))))))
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
    (:timer (interval-label (part-param node)))
    ((:glide :pulse) (if (zerop (part-param node)) "Instant" (format nil "~D ms" (part-param node))))
    (:above (format nil ">= ~D%" (part-param node)))))

;; The Shelf boundary admits only packed color or :OTHER. A build reading
;; points at the same bounded snapshot throughout both branches.
;; A :module reading carries per-output readings in OUTPUTS and the recorded
;; interior run in SUBRUN so traces drill down with zero live effects.
(defstruct (reading (:constructor reading (node value label &optional (ms 0) inputs hold-ms outputs subrun)))
  node value label ms inputs hold-ms outputs subrun)

(defun color-text (rgba) (format nil "#~6,'0X" (ash rgba -8)))
(defun level-text (v) (format nil "~,1F%" (* v 100)))
(defun filtered-p (record) (null (reading-value record)))

(defun evaluate-part (node sample upstream)
  "Compute one trace entry without invoking any desktop action."
  (let ((v (and upstream (reading-value upstream)))
        (ms (if upstream (reading-ms upstream) 0))
        (hold (and upstream (reading-hold-ms upstream))))
    (flet ((level (n) (reading node n (level-text n) ms nil hold))
           (stop (reason) (reading node nil reason)))
      (case (part-op node)
        ((:window :activity :display :port :folder :timer)
         (reading node sample (action-label sample)))
        (:arrives (if (leaving-p v) (stop "Leaving") (reading node v "Arrived")))
        (:leaves (if (leaving-p v) (reading node v "Left") (stop "Arriving")))
        (:contains (if (search (part-param node) (observation-name v) :test #'char-equal)
                       (reading node v "Matched") (stop "No match")))
        (:image-ready (if (image-ready-p v) (reading node v "Image") (stop "No image")))
        (:notice (reading node v "Notify"))
        (:build (reading node sample (result-label sample)))
        (:succeeded (if (passed-p v) (reading node v "Matched") (stop "No match")))
        (:failed (if (passed-p v) (stop "No match") (reading node v "Matched")))
        (:pulse (reading node 1f0 (param-label node) 0 nil (part-param node)))
        (:announce (reading node v "Notify"))
        (:offer-log (reading node v "View log"))
        (:pin (reading node sample (if (eq sample :other) "Other pin" "Swatch")))
        (:swatch (if (eq v :other) (stop "No swatch") (reading node v (color-text v))))
        (:hue (let ((h (swatch-hue v)))
                (if h (reading node h (format nil "~D deg" (mod (round (* h 360)) 360)))
                    (stop "No hue"))))
        (:lightness (level (nth-value 2 (hsl v))))
        (:saturation (level (nth-value 1 (hsl v))))
        (:invert (level (- 1f0 v)))
        (:above (if (>= (* 100 v) (part-param node)) (level v) (stop "Below gate")))
        (:glide (reading node v (param-label node) (part-param node) nil hold))
        (:lisp (evaluate-lisp-part node upstream))
        (:afterimage (level v))
        (:notify (reading node v (color-text v)))
        (:module-out (if upstream
                         (reading node v (reading-label upstream) ms nil hold)
                         (stop "No signal")))))))

(defstruct (run (:constructor start-run (remaining sample)))
  remaining sample records number time notifications)

(defun record-for (run id)
  (when run (find id (run-records run) :key (lambda (r) (part-id (reading-node r))))))

(defun reading-for-wire (run ref)
  (when (and run ref)
    (let ((r (record-for run (wire-id ref))))
      (when r
        (let ((port (wire-port ref)))
          (if port
              (cdr (assoc port (reading-outputs r) :test #'string=))
              r))))))

(defun evaluate-instrument (node run)
  ;; A gray pin can stop at Hue and still reach Glow through Lightness.
  (let ((inputs (loop for k in (node-knobs node) for r = (reading-for-wire run (knob-from k))
                      when (and r (not (filtered-p r))) collect (cons (knob-key k) r))))
    (reading node (and inputs (reading-value (cdar inputs)))
             (format nil "~D active input~:P" (length inputs)) 0 inputs)))

(defun step-run (run)
  ;; Trim descendants of a blocked inlet now. The next Step must always
  ;; reveal a new reading, including on a surviving parallel branch.
  (when (run-remaining run)
    (let* ((node (pop (run-remaining run)))
           (record (cond ((instrument-node-p node) (evaluate-instrument node run))
                         ((module-node-p node) (evaluate-module node run))
                         (t (evaluate-part node (run-sample run)
                                           (reading-for-wire run (part-from node)))))))
      (push record (run-records run))
      (loop for next = (first (run-remaining run))
            while next
            until (loop for ref in (source-wires next) for parent = (reading-for-wire run ref)
                        thereis (and parent (not (filtered-p parent))))
            do (pop (run-remaining run)))
      record)))
