(defpackage #:generix.litho-overlays
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.canvas #:generix.theme #:generix.windows #:generix.front-panel)
  (:export
   ;; Presentation Hover Peek Card
   #:*hover-peek-enabled*
   #:*hover-peek-dwell-ms*
   #:hover-peek-enabled-p
   #:hover-peek-visible-p
   #:note-pointer-hover
   #:note-pointer-motion
   #:dismiss-hover-peek
   #:hover-peek-rect
   ;; First-class Toolkit Tooltips (shared zero-extra-texture surface)
   #:*tooltip-dwell-ms*
   #:tooltip-visible-p
   #:tooltip-rect
   #:note-widget-tooltip
   #:show-ui-tooltip
   #:hide-ui-tooltip
   ;; Structural X-Ray Overlay
   #:*xray-mode-p*
   #:xray-mode-p
   #:set-xray-mode
   #:toggle-xray-mode-state
   ;; Compositor sync & lifecycle
   #:sync-litho-overlays
   #:release-litho-overlays
   #:litho-overlays-dwelling-p))

(in-package #:generix.litho-overlays)

;;; ---------------------------------------------------------------------------
;;; Constants & Zero-Cons Monotonic Clock
;;; ---------------------------------------------------------------------------

(defconstant +ticks-per-ms+ (max 1 (truncate internal-time-units-per-second 1000)))

(defconstant +hover-peek-w+ 280)
(defconstant +hover-peek-h+ 118)
(defconstant +hover-peek-shadow+ 3)
(defconstant +hover-peek-canvas-w+ (+ +hover-peek-w+ +hover-peek-shadow+))
(defconstant +hover-peek-canvas-h+ (+ +hover-peek-h+ +hover-peek-shadow+))

(defconstant +tooltip-shadow+ 3)
(defconstant +tooltip-pad-l+ 13)
(defconstant +tooltip-pad-r+ 10)
(defconstant +tooltip-max-text-w+ 268)
(defconstant +tooltip-min-w+ 72)

(defconstant +xray-cyan+ #x57C7FFFF)
(defconstant +xray-cyan-line+ #x57C7FF99)
(defconstant +xray-cyan-inner+ #x57C7FF66)
(defconstant +xray-tag-bg+ #x14161AFF)
(defconstant +xray-tag-fg+ #xE2F3FFFF)

(declaim (inline %now-ms %clamped-scale-fp %surface-matches-p %upload-overlay-surface))

(defun %now-ms ()
  "Return monotonic milliseconds as a fixnum (0 B GC)."
  (declare (optimize (speed 3) (safety 1)))
  (the fixnum (values (truncate (get-internal-real-time) +ticks-per-ms+))))

(defun %clamped-scale-fp (output)
  "Return OUTPUT's 16.16 HiDPI scale-fp clamped to >= +OUTPUT-SCALE-FP-ONE+ (0 B GC)."
  (declare (optimize (speed 3) (safety 1)))
  (let ((sfp (if output (output-entry-scale-fp (the output-entry output)) +output-scale-fp-one+)))
    (declare (type (unsigned-byte 32) sfp))
    (if (> sfp +output-scale-fp-one+) sfp +output-scale-fp-one+)))

(defun %find-output-at (engine x y)
  "Return the active OUTPUT-ENTRY containing logical (X, Y), or panel output fallback (0 B GC)."
  (declare (type tier1-engine engine) (type fixnum x y)
           (optimize (speed 3) (safety 1)))
  (let ((outputs (engine-outputs engine))
        (n (engine-output-count engine)))
    (declare (type simple-vector outputs) (type fixnum n))
    (dotimes (i n (engine-panel-output engine))
      (let ((o (the output-entry (svref outputs i))))
        (when (and (output-entry-active-p o)
                   (<= (output-entry-x o) x) (< x (+ (output-entry-x o) (the fixnum (output-entry-width o))))
                   (<= (output-entry-y o) y) (< y (+ (output-entry-y o) (the fixnum (output-entry-height o)))))
          (return o))))))

(defun %surface-matches-p (canvas tex w h scale-fp)
  "True when CANVAS and HAL texture TEX match logical (W, H) and SCALE-FP (0 B GC)."
  (declare (type fixnum w h)
           (type (unsigned-byte 32) scale-fp)
           (type (unsigned-byte 64) tex)
           (optimize (speed 3) (safety 1)))
  (and canvas
       (/= tex +hal-handle-null+)
       (= (the fixnum (canvas-width (the rgba-canvas canvas))) w)
       (= (the fixnum (canvas-height (the rgba-canvas canvas))) h)
       (= (the (unsigned-byte 32) (canvas-scale-fp (the rgba-canvas canvas))) scale-fp)))

(defun %recreate-overlay-surface (backend canvas tex w h scale-fp)
  "Cold path: destroy stale canvas/texture and create a matched HiDPI pair."
  (when (/= tex +hal-handle-null+)
    (ignore-errors (backend-destroy-texture backend tex)))
  (when canvas
    (ignore-errors (destroy-rgba-canvas canvas)))
  (let* ((fresh-c (make-rgba-canvas w h :scale-fp scale-fp))
         (fresh-t (backend-create-texture backend
                                          (canvas-pixel-width fresh-c)
                                          (canvas-pixel-height fresh-c))))
    (values fresh-c fresh-t t)))

(defun %ensure-overlay-surface (backend canvas tex w h scale-fp)
  "Reuse CANVAS and TEX with 0 B GC when size and HiDPI scale match; recreate otherwise."
  (let ((sfp (if (and (integerp scale-fp) (> scale-fp +canvas-scale-fp-one+))
                 scale-fp
                 +canvas-scale-fp-one+)))
    (declare (type (unsigned-byte 32) sfp))
    (if (%surface-matches-p canvas tex w h sfp)
        (values canvas tex nil)
        (%recreate-overlay-surface backend canvas tex w h sfp))))

(defun %upload-overlay-surface (backend tex canvas)
  "Upload CANVAS's full physical backing buffer into HAL texture TEX (0 B GC)."
  (backend-upload-texture backend tex
                          0 0 (canvas-pixel-width canvas) (canvas-pixel-height canvas)
                          (canvas-sap canvas) (canvas-stride canvas)))

;;; ---------------------------------------------------------------------------
;;; Overlay State (Pre-Allocated, Strictly 0 B Steady-State GC)
;;; ---------------------------------------------------------------------------

;; Feature A: Presentation Hover Peek Card
(defvar *hover-peek-enabled* t
  "When non-NIL and Chroma Lithograph theme is active, show Presentation Hover Peek cards after dwell.")
(defvar *hover-peek-dwell-ms* 260
  "Hover dwell time in milliseconds before showing the Presentation Hover Peek card.")
(declaim (type fixnum *hover-peek-dwell-ms*))

(defvar *hover-peek-pending-obj* nil)
(defvar *hover-peek-ptype* nil)
(defvar *hover-peek-label* nil)
(defvar *hover-peek-left* nil)
(defvar *hover-peek-mid* nil)
(defvar *hover-peek-right* nil)
(defvar *hover-peek-detail* nil)
(defvar *hover-peek-anchor-x* 0)
(defvar *hover-peek-anchor-y* 0)
(defvar *hover-peek-dwell-start-ms* 0)
(declaim (type fixnum *hover-peek-anchor-x* *hover-peek-anchor-y* *hover-peek-dwell-start-ms*))

(defvar *hover-peek-active-p* nil)
(defvar *hover-peek-visible-p* nil)
(defvar *hover-peek-was-visible-p* nil)
(defvar *hover-peek-dirty-p* nil)
(defvar *hover-peek-pos-dirty-p* nil)
(defvar *hover-peek-needs-engine-dirty* nil)
(defvar *hover-peek-theme-gen* -1)
(declaim (type fixnum *hover-peek-theme-gen*))

(defvar *hover-peek-canvas* nil)
(defvar *hover-peek-tex* 0)
(declaim (type (unsigned-byte 64) *hover-peek-tex*))
(defvar *hover-peek-rect*
  (make-array 4 :element-type 'single-float :initial-element 0.0f0)
  "Pre-allocated #(x y w h) screen quad for Hover Peek / Toolkit Tooltip emission (0 B GC).")
(declaim (type (simple-array single-float (4)) *hover-peek-rect*))

;; Feature A2: First-Class Toolkit Tooltips (shares *hover-peek-canvas* & *hover-peek-tex*, 0 extra GPU textures)
(defvar *tooltip-dwell-ms* 320
  "Hover dwell time in milliseconds before showing a widget Toolkit Tooltip.")
(declaim (type fixnum *tooltip-dwell-ms*))

(defvar *tooltip-owner* nil)
(defvar *tooltip-spec* nil)
(defvar *tooltip-imperative-p* nil)
(defvar *tooltip-anchor-x* 0)
(defvar *tooltip-anchor-y* 0)
(defvar *tooltip-dwell-start-ms* 0)
(declaim (type fixnum *tooltip-anchor-x* *tooltip-anchor-y* *tooltip-dwell-start-ms*))

(defvar *tooltip-active-p* nil)
(defvar *tooltip-visible-p* nil)
(defvar *tooltip-was-visible-p* nil)
(defvar *tooltip-dirty-p* nil)
(defvar *tooltip-pos-dirty-p* nil)
(defvar *tooltip-needs-engine-dirty* nil)

(defvar *card-surface-mode* :none
  "Which card currently owns the shared *HOVER-PEEK-CANVAS*/*HOVER-PEEK-TEX*: :NONE, :HOVER-PEEK, or :TOOLTIP.")
(defvar *card-w* +hover-peek-canvas-w+)
(defvar *card-h* +hover-peek-canvas-h+)
(declaim (type fixnum *card-w* *card-h*))

;; Feature B: Structural X-Ray Overlay (Super+Shift+X)
(defvar *xray-mode-p* nil
  "When non-NIL, render live Mockup-3 cyan X-Ray structural outlines and geometry tags.")
(defvar *xray-was-active-p* nil)
(defvar *xray-canvas* nil)
(defvar *xray-tex* 0)
(declaim (type (unsigned-byte 64) *xray-tex*))
(defvar *xray-rect*
  (make-array 4 :element-type 'single-float :initial-element 0.0f0)
  "Pre-allocated #(x y w h) screen quad for X-Ray label overlay emission (0 B GC).")
(declaim (type (simple-array single-float (4)) *xray-rect*))
(defvar *xray-origin-x* 0)
(defvar *xray-origin-y* 0)
(defvar *xray-last-sig* -1)
(defvar *xray-titlebar-h* 28)
(declaim (type fixnum *xray-origin-x* *xray-origin-y* *xray-last-sig* *xray-titlebar-h*))

(defvar *litho-overlay-emit-installed-p* nil)

;;; ---------------------------------------------------------------------------
;;; Public State Predicates & Controls
;;; ---------------------------------------------------------------------------

(defun %hover-peek-mode ()
  "Return the active :hover-peek-mode setting (:xray-only, :always, or :off) with 0 B GC."
  (if (find-setting :hover-peek-mode)
      (setting-value :hover-peek-mode)
      :xray-only))

(defun hover-peek-enabled-p ()
  "True when automatic Presentation Hover Peek is permitted under :hover-peek-mode (0 B GC)."
  (when *hover-peek-enabled*
    (case (%hover-peek-mode)
      (:off nil)
      (:always (litho-theme-p (active-theme)))
      (otherwise *xray-mode-p*))))

(defun hover-peek-visible-p ()
  "True when the Presentation Hover Peek card is currently visible (0 B GC)."
  *hover-peek-visible-p*)

(defun hover-peek-rect ()
  "Return the pre-allocated 4-element single-float screen rect #(x y w h) of the Hover Peek card."
  *hover-peek-rect*)

(defun tooltip-visible-p ()
  "True when a Toolkit Tooltip card is currently visible (and not superseded by Hover Peek) (0 B GC)."
  (and *tooltip-visible-p*
       (or *tooltip-imperative-p*
           (not (and *hover-peek-visible-p* (hover-peek-enabled-p))))))

(defun tooltip-rect ()
  "Return the pre-allocated 4-element single-float screen rect #(x y w h) of the active Tooltip card."
  *hover-peek-rect*)

(defun litho-overlays-dwelling-p ()
  "True during the brief dwell countdown before a pending Hover Peek or Toolkit Tooltip appears (0 B GC)."
  (or (and *hover-peek-pending-obj*
           (not *hover-peek-visible-p*)
           (hover-peek-enabled-p))
      (and *tooltip-spec*
           (not *tooltip-visible-p*)
           (not *tooltip-imperative-p*))))

(defun xray-mode-p ()
  "Return T when Structural X-Ray blueprint diagnostics are active (0 B GC)."
  *xray-mode-p*)

(defun set-xray-mode (on-p)
  "Enable or disable Structural X-Ray blueprint diagnostics."
  (let ((flag (not (null on-p))))
    (unless (eq flag *xray-mode-p*)
      (setf *xray-mode-p* flag
            *xray-last-sig* -1)
      (when (and (not flag) (not (hover-peek-enabled-p)))
        (dismiss-hover-peek)))
    flag))

(defun toggle-xray-mode-state ()
  "Toggle Structural X-Ray blueprint diagnostics and return the new boolean state."
  (set-xray-mode (not *xray-mode-p*)))

;;; ---------------------------------------------------------------------------
;;; Feature A — Presentation Hover Peek Input & Dismissal (0 B Steady-State GC)
;;; ---------------------------------------------------------------------------

(defun dismiss-hover-peek ()
  "Immediately hide any visible or pending Presentation Hover Peek card (0 B GC)."
  (when (or *hover-peek-visible-p* *hover-peek-active-p* *hover-peek-pending-obj*)
    (when *hover-peek-visible-p*
      (setf *hover-peek-needs-engine-dirty* t))
    (setf *hover-peek-visible-p* nil
          *hover-peek-active-p* nil
          *hover-peek-pending-obj* nil
          *hover-peek-ptype* nil
          *hover-peek-label* nil
          *hover-peek-left* nil
          *hover-peek-mid* nil
          *hover-peek-right* nil
          *hover-peek-detail* nil
          *hover-peek-dwell-start-ms* 0
          *hover-peek-dirty-p* nil
          *hover-peek-pos-dirty-p* nil))
  nil)

(defun note-pointer-motion (sx sy)
  "Zero-cons anchor update when pointer moves over the SAME hovered object or tooltip owner (> 18px threshold)."
  (when (or *hover-peek-pending-obj* (and *tooltip-spec* (not *tooltip-imperative-p*)))
    (let ((ix (if (typep sx 'fixnum) (the fixnum sx) (the fixnum (truncate sx))))
          (iy (if (typep sy 'fixnum) (the fixnum sy) (the fixnum (truncate sy)))))
      (declare (type fixnum ix iy))
      (when *hover-peek-pending-obj*
        (when (> (+ (abs (- ix *hover-peek-anchor-x*))
                    (abs (- iy *hover-peek-anchor-y*)))
                 18)
          (setf *hover-peek-anchor-x* ix
                *hover-peek-anchor-y* iy)
          (when *hover-peek-visible-p*
            (setf *hover-peek-pos-dirty-p* t))))
      (when (and *tooltip-spec* (not *tooltip-imperative-p*))
        (when (> (+ (abs (- ix *tooltip-anchor-x*))
                    (abs (- iy *tooltip-anchor-y*)))
                 18)
          (setf *tooltip-anchor-x* ix
                *tooltip-anchor-y* iy)
          (when *tooltip-visible-p*
            (setf *tooltip-pos-dirty-p* t))))))
  nil)

(defun hide-ui-tooltip (&optional owner)
  "Dismiss any active or pending Toolkit Tooltip (or only if owned by OWNER when non-NIL) (0 B GC)."
  (when (and owner (not (eq owner *tooltip-owner*)))
    (return-from hide-ui-tooltip nil))
  (when (or *tooltip-visible-p* *tooltip-active-p* *tooltip-owner* *tooltip-spec* *tooltip-imperative-p*)
    (when *tooltip-visible-p*
      (setf *tooltip-needs-engine-dirty* t))
    (setf *tooltip-visible-p* nil
          *tooltip-active-p* nil
          *tooltip-owner* nil
          *tooltip-spec* nil
          *tooltip-imperative-p* nil
          *tooltip-dwell-start-ms* 0
          *tooltip-dirty-p* nil
          *tooltip-pos-dirty-p* nil))
  nil)

(defun %tooltip-spec-empty-p (spec)
  "True when tooltip SPEC has no displayable content (0 B GC)."
  (cond
    ((null spec) t)
    ((stringp spec) (zerop (length spec)))
    ((and (consp spec) (keywordp (car spec)))
     (let ((ti (getf spec :title))
           (bo (getf spec :body))
           (sh (getf spec :shortcut)))
       (not (or (and (stringp ti) (plusp (length ti)))
                (and (stringp bo) (plusp (length bo)))
                (and (stringp sh) (plusp (length sh)))))))
    (t nil)))

(defun show-ui-tooltip (spec x y &optional owner)
  "Display a Toolkit Tooltip SPEC (string or plist) immediately at logical (X, Y) with no dwell."
  (when (%tooltip-spec-empty-p spec)
    (hide-ui-tooltip owner)
    (return-from show-ui-tooltip nil))
  (let ((ix (if (typep x 'fixnum) (the fixnum x) (the fixnum (truncate x))))
        (iy (if (typep y 'fixnum) (the fixnum y) (the fixnum (truncate y)))))
    (declare (type fixnum ix iy))
    (setf *tooltip-owner* owner
          *tooltip-spec* spec
          *tooltip-imperative-p* t
          *tooltip-anchor-x* ix
          *tooltip-anchor-y* iy
          *tooltip-dwell-start-ms* 0
          *tooltip-visible-p* t
          *tooltip-active-p* t
          *tooltip-dirty-p* t
          *tooltip-pos-dirty-p* t
          *tooltip-needs-engine-dirty* t)
    (when (and (boundp 'generix.session:*active-session*) generix.session:*active-session*)
      (let ((eng (generix.session:session-engine generix.session:*active-session*)))
        (when eng (engine-mark-dirty eng))))
    t))

(defun note-widget-tooltip (owner spec sx sy &optional now-ms)
  "Record hovered widget OWNER and its tooltip SPEC at logical (SX, SY).
Strictly 0 B GC when SPEC is NIL (already hidden) or OWNER/SPEC are EQ to the last tooltip."
  (when (%tooltip-spec-empty-p spec)
    (unless *tooltip-imperative-p*
      (hide-ui-tooltip))
    (return-from note-widget-tooltip nil))
  (let ((ix (if (typep sx 'fixnum) (the fixnum sx) (the fixnum (truncate sx))))
        (iy (if (typep sy 'fixnum) (the fixnum sy) (the fixnum (truncate sy)))))
    (declare (type fixnum ix iy))
    (when (and owner (eq owner *tooltip-owner*) (eq spec *tooltip-spec*) (not *tooltip-imperative-p*))
      (when (> (+ (abs (- ix *tooltip-anchor-x*))
                  (abs (- iy *tooltip-anchor-y*)))
               18)
        (setf *tooltip-anchor-x* ix
              *tooltip-anchor-y* iy)
        (when *tooltip-visible-p*
          (setf *tooltip-pos-dirty-p* t)))
      (return-from note-widget-tooltip nil))
    (let ((was-visible *tooltip-visible-p*)
          (t-now (if now-ms
                     (if (typep now-ms 'fixnum) (the fixnum now-ms) (the fixnum (truncate now-ms)))
                     (%now-ms))))
      (declare (type fixnum t-now))
      (setf *tooltip-owner* owner
            *tooltip-spec* spec
            *tooltip-imperative-p* nil
            *tooltip-anchor-x* ix
            *tooltip-anchor-y* iy
            *tooltip-dwell-start-ms* t-now
            *tooltip-visible-p* nil
            *tooltip-active-p* nil
            *tooltip-dirty-p* t
            *tooltip-pos-dirty-p* t)
      (when was-visible
        (setf *tooltip-needs-engine-dirty* t))
      t)))

(defun note-pointer-hover (obj ptype label left mid right sx sy &optional now-ms)
  "Record hovered presentation OBJ and pointer anchor (SX, SY).
0 B GC when OBJ is NIL (when already dismissed) or EQ to the last hovered object."
  (unless (hover-peek-enabled-p)
    (when (or *hover-peek-active-p* *hover-peek-pending-obj*)
      (dismiss-hover-peek))
    (return-from note-pointer-hover nil))
  (when (null obj)
    (dismiss-hover-peek)
    (return-from note-pointer-hover nil))
  (let ((ix (if (typep sx 'fixnum) (the fixnum sx) (the fixnum (truncate sx))))
        (iy (if (typep sy 'fixnum) (the fixnum sy) (the fixnum (truncate sy)))))
    (declare (type fixnum ix iy))
    (when (eq obj *hover-peek-pending-obj*)
      ;; Same object: preserve dwell timer; smoothly re-anchor only if moved > 18px (0 B GC).
      (when (> (+ (abs (- ix *hover-peek-anchor-x*))
                  (abs (- iy *hover-peek-anchor-y*)))
               18)
        (setf *hover-peek-anchor-x* ix
              *hover-peek-anchor-y* iy)
        (when *hover-peek-visible-p*
          (setf *hover-peek-pos-dirty-p* t)))
      (return-from note-pointer-hover nil))
    ;; New presentation object: arm dwell timer and hide previous card until dwell completes.
    (let ((was-visible *hover-peek-visible-p*)
          (t-now (if now-ms
                     (if (typep now-ms 'fixnum) (the fixnum now-ms) (the fixnum (truncate now-ms)))
                     (%now-ms))))
      (declare (type fixnum t-now))
      (setf *hover-peek-pending-obj* obj
            *hover-peek-ptype* ptype
            *hover-peek-label* label
            *hover-peek-left* left
            *hover-peek-mid* mid
            *hover-peek-right* right
            *hover-peek-detail* nil
            *hover-peek-anchor-x* ix
            *hover-peek-anchor-y* iy
            *hover-peek-dwell-start-ms* t-now
            *hover-peek-visible-p* nil
            *hover-peek-active-p* nil
            *hover-peek-dirty-p* t
            *hover-peek-pos-dirty-p* t)
      (when was-visible
        (setf *hover-peek-needs-engine-dirty* t))
      t)))

;;; ---------------------------------------------------------------------------
;;; Feature A — Live Metadata & Card Rendering (Cold Path Only When Dirty)
;;; ---------------------------------------------------------------------------

(defun %sanitize-single-line (str)
  "Normalize newlines/tabs in STR to single spaces for compact card typography."
  (if (not (stringp str))
      ""
      (let* ((len (length str))
             (out (make-string len))
             (k 0)
             (prev-space t))
        (dotimes (i len)
          (let ((ch (char str i)))
            (if (or (char= ch #\Newline) (char= ch #\Return) (char= ch #\Tab) (char= ch #\Space))
                (unless prev-space
                  (setf (char out k) #\Space
                        prev-space t)
                  (incf k))
                (progn
                  (setf (char out k) ch
                        prev-space nil)
                  (incf k)))))
        (when (and (> k 0) (char= (char out (1- k)) #\Space))
          (decf k))
        (subseq out 0 k))))

(defun %count-activity-windows (engine activity-name)
  "Count active surfaces assigned to ACTIVITY-NAME in ENGINE."
  (if (null engine)
      0
      (let ((n (engine-surface-count engine))
            (count 0))
        (dotimes (i n count)
          (let ((e (engine-surface-at engine i)))
            (when (and (surface-entry-active-p e)
                       (eq (surface-entry-activity e) activity-name))
              (incf count)))))))

(defun %describe-peek-detail (obj &optional engine)
  "Compute a concise live metadata line describing presentation object OBJ."
  (handler-case
      (typecase obj
        (null "")
        (command-descriptor
         (let ((doc (%sanitize-single-line (command-documentation obj)))
               (kb (where-is-chord (command-name obj) :keymaps '(:global-wm) :arg nil)))
           (cond
             ((and (plusp (length doc)) (stringp kb) (plusp (length kb)))
              (format nil "[~A] ~A" kb doc))
             ((plusp (length doc)) doc)
             (t (format nil "Command ~(~A~)" (command-name obj))))))
        (surface-entry
         (let* ((aid (surface-entry-app-id obj))
                (app (cond
                       ((plusp (length aid)) aid)
                       ((eq (surface-entry-kind obj) :native) "generix.native")
                       (t "wayland")))
                (w (surface-entry-width obj))
                (h (surface-render-height obj))
                (act (surface-entry-activity obj))
                (placement (if (surface-entry-floating-p obj) "FLOAT" "TILED")))
           (format nil "~A · ~D×~D · ~S · ~A" app w h act placement)))
        (desktop-window-base
         (let ((entry (window-entry obj)))
           (if entry
               (%describe-peek-detail entry engine)
               (format nil "Desktop Window · ~A" (or (window-title obj) "")))))
        (activity-descriptor
         (let* ((aname (activity-name obj))
                (cnt (%count-activity-windows engine aname))
                (lay (activity-layout obj)))
           (format nil "Activity ~S · ~D window~:P · ~:@(~A~)" aname cnt lay)))
        (setting-descriptor
         (let ((doc (%sanitize-single-line (setting-documentation obj))))
           (if (plusp (length doc))
               doc
               (format nil "Setting ~S = ~S" (setting-name obj) (setting-value (setting-name obj))))))
        (application-descriptor
         (let ((doc (%sanitize-single-line (application-documentation obj))))
           (if (plusp (length doc))
               doc
               (format nil "Application · ~A" (application-title obj)))))
        (protocol-descriptor
         (let ((doc (%sanitize-single-line (protocol-documentation obj))))
           (if (plusp (length doc))
               doc
               (format nil "Protocol · ~A" (protocol-name obj)))))
        (presentation-box
         (let ((inner (presentation-box-object obj)))
           (if (and inner (not (eq inner obj)))
               (%describe-peek-detail inner engine)
               (%sanitize-single-line (or (presentation-box-label obj) "Presentation Box")))))
        (cons
         (if (eq (first obj) :drawer)
             (format nil "Front Panel drawer · ~S" (second obj))
             (format nil "CONS · ~A" (truncate-text (%sanitize-single-line (princ-to-string obj)) 44))))
        (keyword
         (if (eq *hover-peek-ptype* 'desktop-activity)
             (format nil "Activity ~S · ~D window~:P" obj (%count-activity-windows engine obj))
             (format nil "KEYWORD · ~S" obj)))
        (t
         (format nil "~A · ~A"
                 (class-name (class-of obj))
                 (truncate-text (%sanitize-single-line (princ-to-string obj)) 40))))
    (error ()
      (format nil "~A" (class-name (class-of obj))))))

(defun %fit-text-to-px (canvas text max-px font)
  "Truncate TEXT with '..' until CANVAS-MEASURE-TEXT fits within MAX-PX."
  (let ((s (if (stringp text) text "")))
    (when (or (zerop (length s)) (<= max-px 8))
      (return-from %fit-text-to-px ""))
    (if (<= (canvas-measure-text canvas s :font font) max-px)
        s
        (let ((lo 0)
              (hi (length s)))
          (loop while (< lo hi) do
            (let* ((mid (ceiling (+ lo hi) 2))
                   (cand (truncate-text s mid)))
              (if (<= (canvas-measure-text canvas cand :font font) max-px)
                  (setf lo mid)
                  (setf hi (1- mid)))))
          (truncate-text s (max 2 lo))))))

(defun %wrap-two-lines (canvas text max-px font)
  "Split TEXT into at most two lines fitting MAX-PX on CANVAS."
  (let ((clean (%sanitize-single-line text)))
    (when (zerop (length clean))
      (return-from %wrap-two-lines (values "" nil)))
    (when (<= (canvas-measure-text canvas clean :font font) max-px)
      (return-from %wrap-two-lines (values clean nil)))
    ;; Find the longest prefix fitting MAX-PX, preferring a word boundary.
    (let ((lo 1)
          (hi (length clean)))
      (loop while (< lo hi) do
        (let* ((mid (ceiling (+ lo hi) 2))
               (sub (subseq clean 0 mid)))
          (if (<= (canvas-measure-text canvas sub :font font) max-px)
              (setf lo mid)
              (setf hi (1- mid)))))
      (let* ((cut lo)
             (space-pos (position #\Space clean :end cut :from-end t))
             (split (if (and space-pos (> space-pos (floor cut 2))) space-pos cut))
             (line1 (string-right-trim '(#\Space) (subseq clean 0 split)))
             (rest-str (string-left-trim '(#\Space) (subseq clean split)))
             (line2 (when (plusp (length rest-str))
                      (%fit-text-to-px canvas rest-str max-px font))))
        (values line1 line2)))))

(defun %format-ptype-heading (ptype obj)
  "Return uppercase presentation type heading string for the Hover Peek header."
  (let ((sym (or ptype
                 (typecase obj
                   (surface-entry 'desktop-window)
                   (desktop-window-base 'desktop-window)
                   (activity-descriptor 'desktop-activity)
                   (command-descriptor 'desktop-command)
                   (setting-descriptor 'desktop-setting)
                   (application-descriptor 'desktop-application)
                   (protocol-descriptor 'desktop-protocol)
                   (t 'presentation-object)))))
    (string-upcase (if (symbolp sym) (symbol-name sym) (princ-to-string sym)))))

(defun %compute-card-position (engine card-w card-h ax ay)
  "Compute clamped logical (X, Y) for a CARD-W x CARD-H overlay card above Front Panel and store in *HOVER-PEEK-RECT* (0 B GC)."
  (declare (type tier1-engine engine)
           (type fixnum card-w card-h ax ay)
           (optimize (speed 3) (safety 1)))
  (let* ((out (%find-output-at engine ax ay))
         (ox (if out (output-entry-x out) 0))
         (oy (if out (output-entry-y out) 0))
         (ow (if out (the fixnum (output-entry-width out)) (the fixnum (engine-output-width engine))))
         (oh (if out (the fixnum (output-entry-height out)) (the fixnum (engine-output-height engine))))
         (right-edge (+ ox ow))
         (min-y (+ oy 6))
         (max-y (- (+ oy oh) 6)))
    (declare (type fixnum ox oy ow oh right-edge min-y max-y))
    ;; Respect Top Strip if visible on this output
    (when (/= (engine-top-bar-texture engine) +hal-handle-null+)
      (let* ((tr (engine-top-bar-rect engine))
             (tx (the fixnum (truncate (aref tr 0))))
             (ty (the fixnum (truncate (aref tr 1))))
             (th (the fixnum (truncate (aref tr 3)))))
        (declare (type (simple-array single-float (4)) tr)
                 (type fixnum tx ty th))
        (when (and (> th 0) (<= ox tx) (< tx right-edge))
          (let ((below (+ ty th 6)))
            (when (> below min-y)
              (setf min-y below))))))
    ;; Stay strictly above Front Panel if visible on this output (40px, 64px, or 94px)
    (when (/= (engine-front-panel-texture engine) +hal-handle-null+)
      (let* ((fr (engine-front-panel-rect engine))
             (fx (the fixnum (truncate (aref fr 0))))
             (fy (the fixnum (truncate (aref fr 1))))
             (fh (the fixnum (truncate (aref fr 3)))))
        (declare (type (simple-array single-float (4)) fr)
                 (type fixnum fx fy fh))
        (when (and (> fh 0) (<= ox fx) (< fx right-edge))
          (let ((above (- fy 6)))
            (when (< above max-y)
              (setf max-y above))))))
    ;; Default offset (+16, +18) from cursor, flipping cleanly if near right/bottom edges
    (let ((px (+ ax 16))
          (py (+ ay 18)))
      (declare (type fixnum px py))
      (when (> (+ px card-w 6) right-edge)
        (setf px (- ax card-w 12)))
      (when (> (+ py card-h) max-y)
        (setf py (- ay card-h 12)))
      ;; Clamp strictly inside output bounds & above Front Panel
      (let ((max-x (max (+ ox 6) (- right-edge card-w 6)))
            (clamped-max-y (max min-y (- max-y card-h))))
        (declare (type fixnum max-x clamped-max-y))
        (setf px (max (+ ox 6) (min px max-x))
              py (max min-y (min py clamped-max-y)))
        (let ((r *hover-peek-rect*))
          (declare (type (simple-array single-float (4)) r))
          (setf (aref r 0) (float px 1.0f0)
                (aref r 1) (float py 1.0f0)
                (aref r 2) (float card-w 1.0f0)
                (aref r 3) (float card-h 1.0f0))))))
  nil)

(defun %compute-hover-peek-position (engine)
  "Compute clamped logical (X, Y) for the Hover Peek card above Front Panel and store in *HOVER-PEEK-RECT* (0 B GC)."
  (%compute-card-position engine +hover-peek-canvas-w+ +hover-peek-canvas-h+
                          *hover-peek-anchor-x* *hover-peek-anchor-y*))

(defun %paint-hover-peek-card (canvas engine theme)
  "Paint the 280x118 Chroma Lithograph Presentation Hover Peek card + 3x3 hard shadow onto CANVAS."
  (let* ((w +hover-peek-w+)
         (h +hover-peek-h+)
         (sh +hover-peek-shadow+)
         (obj *hover-peek-pending-obj*)
         (ptype *hover-peek-ptype*)
         (ptype-str (%format-ptype-heading ptype obj))
         (accent (theme-presentation-accent theme (or ptype
                                                      (typecase obj
                                                        (surface-entry 'desktop-window)
                                                        (desktop-window-base 'desktop-window)
                                                        (activity-descriptor 'desktop-activity)
                                                        (command-descriptor 'desktop-command)
                                                        (t 'presentation-object)))))
         (raw-label (or (and (stringp *hover-peek-label*) (plusp (length *hover-peek-label*)) *hover-peek-label*)
                        (nth-value 1 (present-object obj))
                        "#<OBJECT>"))
         (detail (or *hover-peek-detail*
                     (setf *hover-peek-detail* (%describe-peek-detail obj engine))))
         (l-act (or *hover-peek-left* "Select"))
         (m-act (or *hover-peek-mid* "—"))
         (r-act (or *hover-peek-right* "Inspect"))
         (footer-raw (format nil "[L] ~A · [M] ~A · [R] ~A" l-act m-act r-act))
         (text-x 13)
         (text-w (- w text-x 10))
         (footer-y 88))
    ;; Transparent background + 3x3 hard graphic offset shadow
    (canvas-clear canvas #x00000000)
    (canvas-fill-rect canvas sh sh w h (theme-shadow-rgba theme))
    ;; Card body (well-base upper sheet + chrome-base footer strip)
    (canvas-fill-rect canvas 0 0 w h (theme-well-base theme))
    (canvas-fill-rect canvas 6 (1+ footer-y) (- w 8) (- h footer-y 3) (theme-chrome-base theme))
    ;; 1px muted hairline above action footer
    (canvas-fill-rect canvas 6 footer-y (- w 8) 1 (theme-rule-muted theme))
    ;; 4px left presentation-type accent bar
    (canvas-fill-rect canvas 2 2 4 (- h 4) accent)
    ;; 2px crisp ink outer border
    (canvas-stroke-rect canvas 0 0 w h 2 (theme-hairline theme))
    ;; Row 1: Tracked uppercase presentation type in signal accent (:mono-small)
    (let ((pt-fit (%fit-text-to-px canvas ptype-str text-w :mono-small)))
      (with-canvas-clip (canvas text-x 8 text-w 18)
        (canvas-draw-text canvas pt-fit text-x 10 (theme-signal-accent theme) :font :mono-small)))
    ;; Row 2: Bold object title in well-fg (:ui-bold)
    (let ((title-fit (%fit-text-to-px canvas (%sanitize-single-line raw-label) text-w :ui-bold)))
      (with-canvas-clip (canvas text-x 26 text-w 22)
        (canvas-draw-text canvas title-fit text-x 27 (theme-well-fg theme) :font :ui-bold)))
    ;; Row 3: Live metadata detail (1-2 crisp lines in muted-fg :mono-small)
    (multiple-value-bind (d1 d2) (%wrap-two-lines canvas detail text-w :mono-small)
      (with-canvas-clip (canvas text-x 49 text-w 36)
        (when (plusp (length d1))
          (canvas-draw-text canvas d1 text-x 51 (theme-muted-fg theme) :font :mono-small))
        (when (and d2 (plusp (length d2)))
          (canvas-draw-text canvas d2 text-x 67 (theme-muted-fg theme) :font :mono-small))))
    ;; Bottom row: [L] / [M] / [R] action footer in muted ink (:mono-small)
    (let ((foot-fit (%fit-text-to-px canvas footer-raw text-w :mono-small)))
      (with-canvas-clip (canvas text-x (+ footer-y 2) text-w (- h footer-y 4))
        (canvas-draw-text canvas foot-fit text-x (+ footer-y 6)
                          (theme-chrome-muted-fg theme) :font :mono-small))))
  canvas)

;;; ---------------------------------------------------------------------------
;;; Feature A2 — First-Class Toolkit Tooltip Layout & Rendering (Cold Path Only)
;;; ---------------------------------------------------------------------------

(defun %fit-text-at-scale (text max-px font scale-fp)
  "Truncate TEXT with '..' until MEASURE-TEXT-AT-SCALE fits within MAX-PX."
  (let ((s (if (stringp text) text "")))
    (when (or (zerop (length s)) (<= max-px 8))
      (return-from %fit-text-at-scale ""))
    (if (<= (measure-text-at-scale s scale-fp :font font) max-px)
        s
        (let ((lo 0)
              (hi (length s)))
          (loop while (< lo hi) do
            (let* ((mid (ceiling (+ lo hi) 2))
                   (cand (truncate-text s mid)))
              (if (<= (measure-text-at-scale cand scale-fp :font font) max-px)
                  (setf lo mid)
                  (setf hi (1- mid)))))
          (truncate-text s (max 2 lo))))))

(defun %wrap-lines-at-scale (text max-px font scale-fp &optional (max-lines 3))
  "Word-wrap TEXT into at most MAX-LINES lines fitting MAX-PX at SCALE-FP."
  (let ((rem (%sanitize-single-line text))
        (lines nil))
    (when (zerop (length rem))
      (return-from %wrap-lines-at-scale nil))
    (loop for idx from 1 to max-lines
          while (plusp (length rem)) do
            (cond
              ((<= (measure-text-at-scale rem scale-fp :font font) max-px)
               (push rem lines)
               (setf rem ""))
              ((= idx max-lines)
               (push (%fit-text-at-scale rem max-px font scale-fp) lines)
               (setf rem ""))
              (t
               (let ((lo 1)
                     (hi (length rem)))
                 (loop while (< lo hi) do
                   (let* ((mid (ceiling (+ lo hi) 2))
                          (sub (subseq rem 0 mid)))
                     (if (<= (measure-text-at-scale sub scale-fp :font font) max-px)
                         (setf lo mid)
                         (setf hi (1- mid)))))
                 (let* ((cut lo)
                        (sp (position #\Space rem :end cut :from-end t))
                        (split (if (and sp (> sp (floor cut 2))) sp cut))
                        (head (string-right-trim '(#\Space) (subseq rem 0 split))))
                   (push (if (plusp (length head)) head (subseq rem 0 cut)) lines)
                   (setf rem (string-left-trim '(#\Space) (subseq rem split))))))))
    (nreverse lines)))

(defun %parse-tooltip-spec (spec)
  "Normalize tooltip SPEC (plain string or plist) into (VALUES TITLE BODY SHORTCUT ACCENT)."
  (cond
    ((stringp spec)
     (let ((clean (%sanitize-single-line spec)))
       (values nil (when (plusp (length clean)) clean) nil nil)))
    ((and (consp spec) (keywordp (car spec)))
     (let* ((raw-t (getf spec :title))
            (raw-b (getf spec :body))
            (raw-s (getf spec :shortcut))
            (acc   (getf spec :accent))
            (title (when (and (stringp raw-t) (plusp (length raw-t))) (%sanitize-single-line raw-t)))
            (body  (when (and (stringp raw-b) (plusp (length raw-b))) (%sanitize-single-line raw-b)))
            (short (when (and (stringp raw-s) (plusp (length raw-s))) (%sanitize-single-line raw-s))))
       (values (when (and title (plusp (length title))) title)
               (when (and body (plusp (length body))) body)
               (when (and short (plusp (length short))) short)
               acc)))
    (spec
     (let ((clean (%sanitize-single-line (princ-to-string spec))))
       (values nil (when (plusp (length clean)) clean) nil nil)))
    (t (values nil nil nil nil))))

(defun %layout-tooltip-spec (spec scale-fp)
  "Measure and auto-size tooltip SPEC at SCALE-FP.
Returns (VALUES CARD-W CARD-H TITLE-FIT BODY-LINES SHORTCUT-FIT ACCENT-KW)."
  (multiple-value-bind (title body shortcut accent) (%parse-tooltip-spec spec)
    (let* ((max-tw +tooltip-max-text-w+)
           (title-fit (when title (%fit-text-at-scale title max-tw :ui-bold scale-fp)))
           (body-lines (when body (%wrap-lines-at-scale body max-tw :ui scale-fp 3)))
           (short-fit (when shortcut (%fit-text-at-scale shortcut max-tw :mono-small scale-fp)))
           (structured-p (or title-fit short-fit))
           (max-w 0))
      (when title-fit
        (setf max-w (max max-w (measure-text-at-scale title-fit scale-fp :font :ui-bold))))
      (dolist (line body-lines)
        (setf max-w (max max-w (measure-text-at-scale line scale-fp :font :ui))))
      (when short-fit
        (setf max-w (max max-w (measure-text-at-scale short-fit scale-fp :font :mono-small))))
      (let* ((min-w (if structured-p 110 +tooltip-min-w+))
             (card-w (max min-w (min (+ +tooltip-pad-l+ max-tw +tooltip-pad-r+)
                                     (+ +tooltip-pad-l+ max-w +tooltip-pad-r+))))
             (line-h 17)
             (y (if structured-p 8 7)))
        (when title-fit
          (incf y 20))
        (when body-lines
          (when title-fit (incf y 1))
          (incf y (* (length body-lines) line-h)))
        (unless (or title-fit body-lines)
          (incf y line-h))
        (incf y (if structured-p 6 7))
        (when short-fit
          (incf y 24))
        (values card-w (max 28 y) title-fit body-lines short-fit accent)))))

(defun %paint-tooltip-card (canvas theme card-w card-h title-fit body-lines short-fit accent-kw)
  "Paint a crisp auto-sized Litho/Motif Toolkit Tooltip card + 3x3 hard shadow onto CANVAS."
  (let* ((sh +tooltip-shadow+)
         (accent (if accent-kw
                     (theme-presentation-accent theme accent-kw)
                     (theme-signal-accent theme)))
         (text-x +tooltip-pad-l+)
         (text-w (max 16 (- card-w +tooltip-pad-l+ +tooltip-pad-r+)))
         (footer-h (if short-fit 24 0))
         (footer-y (- card-h footer-h))
         (structured-p (or title-fit short-fit))
         (y (if structured-p 8 7)))
    ;; Transparent background + 3x3 hard graphic offset shadow
    (canvas-clear canvas #x00000000)
    (canvas-fill-rect canvas sh sh card-w card-h (theme-shadow-rgba theme))
    ;; Card body sheet
    (canvas-fill-rect canvas 0 0 card-w card-h (theme-well-base theme))
    ;; Optional shortcut footer strip + 1px divider
    (when short-fit
      (canvas-fill-rect canvas 5 (1+ footer-y) (- card-w 7) (- card-h footer-y 3) (theme-chrome-base theme))
      (canvas-fill-rect canvas 5 footer-y (- card-w 7) 1 (theme-rule-muted theme)))
    ;; 3px left accent bar
    (canvas-fill-rect canvas 2 2 3 (- card-h 4) accent)
    ;; 2px crisp outer border
    (canvas-stroke-rect canvas 0 0 card-w card-h 2 (theme-hairline theme))
    ;; Optional tracked bold title row
    (when title-fit
      (with-canvas-clip (canvas text-x (- y 1) text-w 20)
        (canvas-draw-text canvas title-fit text-x y (theme-well-fg theme) :font :ui-bold))
      (incf y 21))
    ;; Body lines (primary ink on plain pill, secondary muted ink below title)
    (when body-lines
      (let ((body-col (if title-fit (theme-muted-fg theme) (theme-well-fg theme))))
        (dolist (line body-lines)
          (with-canvas-clip (canvas text-x (- y 1) text-w 18)
            (canvas-draw-text canvas line text-x y body-col :font :ui))
          (incf y 17))))
    ;; Bottom shortcut hint strip
    (when short-fit
      (with-canvas-clip (canvas text-x (+ footer-y 2) text-w (- footer-h 4))
        (canvas-draw-text canvas short-fit text-x (+ footer-y 5)
                          (theme-chrome-muted-fg theme) :font :mono-small))))
  canvas)

;;; ---------------------------------------------------------------------------
;;; Feature B — Structural X-Ray Overlay (Super+Shift+X)
;;; ---------------------------------------------------------------------------

(declaim (inline %xray-entry-visible-p))

(defun %xray-entry-visible-p (engine entry stacked-p foc-id fs-id)
  "True when ENTRY is visible in the current activity and layout for X-Ray diagnostics (0 B GC)."
  (declare (type tier1-engine engine)
           (type surface-entry entry)
           (type (unsigned-byte 64) foc-id fs-id)
           (optimize (speed 3) (safety 1)))
  (let ((sid (surface-entry-id entry)))
    (declare (type (unsigned-byte 64) sid))
    (and (surface-entry-active-p entry)
         (eq (surface-entry-activity entry) (engine-active-activity engine))
         (or (= fs-id +hal-handle-null+)
             (= sid fs-id))
         (or (not stacked-p)
             (surface-entry-floating-p entry)
             (= sid foc-id)))))

(defun %compute-xray-signature (engine)
  "Compute a 0-B-GC fixnum signature over visible window geometry, layout, focus, and bars."
  (declare (type tier1-engine engine)
           (optimize (speed 3) (safety 1)))
  (let* ((mode (engine-layout-mode engine))
         (stacked-p (or (eq mode :monocle) (eq mode :tabbed)))
         (foc-id (engine-focused-surface-id engine))
         (fs-id (engine-fullscreen-surface-id engine))
         (n (engine-surface-count engine))
         (fpr (engine-front-panel-rect engine))
         (fp-h (if (/= (engine-front-panel-texture engine) +hal-handle-null+)
                   (the fixnum (truncate (aref fpr 3)))
                   0))
         (h (logand #x3FFFFFFF
                    (logxor (the fixnum (generix.tier1::engine-geometry-generation engine))
                            (ash (the fixnum (engine-output-generation engine)) 7)
                            (ash n 13)
                            (the fixnum (logand foc-id #xFFFFFF))
                            (the fixnum (logand fs-id #xFFFF))
                            (ash fp-h 17)
                            (if (/= (engine-top-bar-texture engine) +hal-handle-null+) #x1000000 0)
                            (if (/= (engine-front-panel-texture engine) +hal-handle-null+) #x2000000 0)))))
    (declare (type fixnum h n fp-h)
             (type (unsigned-byte 64) foc-id fs-id)
             (type (simple-array single-float (4)) fpr))
    (setf h (logand #x3FFFFFFF (logxor (the fixnum (* (logand h #x1FFFFF) 31))
                                       (logand #xFFFFFF (the fixnum (sxhash (engine-active-activity engine)))))))
    (setf h (logand #x3FFFFFFF (logxor (the fixnum (* (logand h #x1FFFFF) 31))
                                       (logand #xFFFFFF (the fixnum (sxhash mode))))))
    (dotimes (i n h)
      (let ((e (the surface-entry (engine-surface-at engine i))))
        (when (%xray-entry-visible-p engine e stacked-p foc-id fs-id)
          (let* ((sid (surface-entry-id e))
                 (step (logxor (the fixnum (surface-entry-x e))
                               (ash (the fixnum (surface-render-y e)) 5)
                               (ash (the fixnum (surface-entry-width e)) 10)
                               (ash (the fixnum (surface-render-height e)) 15)
                               (if (surface-entry-floating-p e) #x4000000 0)
                               (if (surface-shaded-p e) #x8000000 0)
                               (the fixnum (logand sid #xFFFF)))))
            (declare (type (unsigned-byte 64) sid)
                     (type fixnum step))
            (setf h (logand #x3FFFFFFF (logxor (the fixnum (* (logand h #x1FFFFF) 33)) step)))))))))

(defun %paint-xray-tag (canvas x y text max-w &key accent-bar-p)
  "Draw a single compact X-Ray blueprint tag (#14161AFF bg, 1px #57C7FFFF border, #E2F3FFFF mono-small)."
  (let* ((cw (canvas-width canvas))
         (ch (canvas-height canvas))
         (tag-h 19)
         (avail-w (min max-w (- cw x 4))))
    (when (and (>= avail-w 36) (>= y 0) (<= (+ y tag-h) ch))
      (let* ((pad-l (if accent-bar-p 8 6))
             (fit (%fit-text-to-px canvas text (- avail-w pad-l 6) :mono-small))
             (tw (canvas-measure-text canvas fit :font :mono-small))
             (tag-w (min avail-w (+ tw pad-l 6))))
        (canvas-fill-rect canvas x y tag-w tag-h +xray-tag-bg+)
        (when accent-bar-p
          (canvas-fill-rect canvas x y 3 tag-h +xray-cyan+))
        (canvas-stroke-rect canvas x y tag-w tag-h 1 +xray-cyan+)
        (with-canvas-clip (canvas (+ x pad-l -1) (+ y 1) (max 0 (- tag-w pad-l 3)) (- tag-h 2))
          (canvas-draw-text canvas fit (+ x pad-l) (+ y 3) +xray-tag-fg+ :font :mono-small))))))

(defun %paint-xray-overlay (canvas engine ox oy)
  "Paint compact blueprint tags for all visible windows + corner X-Ray HUD badge onto CANVAS."
  (canvas-clear canvas #x00000000)
  (let* ((cw (canvas-width canvas))
         (ch (canvas-height canvas))
         (mode (engine-layout-mode engine))
         (mode-str (string-upcase (symbol-name mode)))
         (stacked-p (or (eq mode :monocle) (eq mode :tabbed)))
         (foc-id (engine-focused-surface-id engine))
         (fs-id (engine-fullscreen-surface-id engine))
         (n (engine-surface-count engine))
         (win-idx 0)
         (top-bar-h (if (/= (engine-top-bar-texture engine) +hal-handle-null+)
                        (max 0 (round (aref (engine-top-bar-rect engine) 3)))
                        0)))
    ;; Per-window compact blueprint label tags at top-left of each visible window
    (dotimes (i n)
      (let ((e (engine-surface-at engine i)))
        (when (%xray-entry-visible-p engine e stacked-p foc-id fs-id)
          (incf win-idx)
          (let* ((wx (surface-entry-x e))
                 (wy (surface-render-y e))
                 (ww (surface-entry-width e))
                 (wh (surface-render-height e))
                 (lx (+ (- wx ox) 6))
                 (ly (+ (- wy oy) 4)))
            (when (and (>= lx 0) (< lx (- cw 36)) (>= ly 0) (< ly (- ch 20)))
              (let* ((aid (surface-entry-app-id e))
                     (ttl (surface-entry-title e))
                     (name (truncate-text (cond
                                            ((plusp (length aid)) aid)
                                            ((plusp (length ttl)) ttl)
                                            (t "window"))
                                          22))
                     (place (cond
                              ((= (surface-entry-id e) fs-id) "FULL")
                              ((surface-entry-floating-p e) "FLOAT")
                              (t mode-str)))
                     (tag (format nil "~A · ~D×~D · #~D · ~A" name ww wh win-idx place)))
                (%paint-xray-tag canvas lx ly tag (max 48 (- ww 12))
                                 :accent-bar-p (= (surface-entry-id e) foc-id))))))))
    ;; Front Panel structural geometry tag (positioned just above top-left of Front Panel)
    (when (/= (engine-front-panel-texture engine) +hal-handle-null+)
      (let* ((fpr (engine-front-panel-rect engine))
             (fpx (- (floor (aref fpr 0)) ox))
             (fpy (- (floor (aref fpr 1)) oy))
             (fpw (floor (aref fpr 2)))
             (fph (floor (aref fpr 3))))
        (when (and (plusp fpw) (plusp fph) (>= fpx 0) (< fpx cw) (> fpy 22) (<= fpy ch))
          (%paint-xray-tag canvas (+ fpx 6) (- fpy 21)
                           (format nil "FRONT-PANEL · ~D×~D" fpw fph)
                           (min 260 (- fpw 12))))))
    ;; Corner HUD badge: ◈ X-RAY ACTIVE · Super+Shift+X to exit
    (let* ((badge "◈ X-RAY ACTIVE · Super+Shift+X to exit")
           (bw (min (- cw 16) (+ (canvas-measure-text canvas badge :font :mono-small) 20)))
           (bh 22)
           (bx (max 8 (- cw bw 12)))
           (by (+ top-bar-h 10)))
      (canvas-fill-rect canvas bx by bw bh +xray-tag-bg+)
      (canvas-fill-rect canvas bx by 3 bh +xray-cyan+)
      (canvas-stroke-rect canvas bx by bw bh 1 +xray-cyan+)
      (with-canvas-clip (canvas (+ bx 7) (+ by 2) (max 0 (- bw 10)) (- bh 4))
        (canvas-draw-text canvas badge (+ bx 8) (+ by 4) +xray-tag-fg+ :font :mono-small))))
  canvas)

;;; ---------------------------------------------------------------------------
;;; Zero-Cons Compositor Emit Callback (*LITHO-OVERLAY-EMIT-FN*)
;;; ---------------------------------------------------------------------------

(defun %emit-xray-outlines (engine sap off)
  "Emit 1px cyan structural outlines for all visible windows, inner content rects, Front Panel, and Top Strip (0 B GC)."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer sap)
           (type (unsigned-byte 32) off)
           (optimize (speed 3) (safety 1)))
  (let* ((mode (engine-layout-mode engine))
         (stacked-p (or (eq mode :monocle) (eq mode :tabbed)))
         (foc-id (engine-focused-surface-id engine))
         (fs-id (engine-fullscreen-surface-id engine))
         (n (engine-surface-count engine))
         (default-title-h *xray-titlebar-h*)
         (foreign-top (engine-foreign-inset-top engine)))
    (declare (type fixnum n default-title-h foreign-top)
             (type (unsigned-byte 64) foc-id fs-id))
    (dotimes (i n)
      (let ((e (the surface-entry (engine-surface-at engine i))))
        (when (%xray-entry-visible-p engine e stacked-p foc-id fs-id)
          (let ((x (float (the fixnum (surface-entry-x e)) 1.0f0))
                (y (float (the fixnum (surface-render-y e)) 1.0f0))
                (w (float (the fixnum (surface-entry-width e)) 1.0f0))
                (h (float (the fixnum (surface-render-height e)) 1.0f0)))
            (declare (type single-float x y w h))
            (when (and (> w 2.0f0) (> h 2.0f0))
              ;; Outer 1px cyan structural bounding box
              (frame-buffer-emit-rect sap off x y w h
                                      :fill-rgba 0
                                      :border-rgba +xray-cyan+
                                      :border-w 1.0f0)
              ;; Subtle inner titlebar separator + content-rect outline
              (unless (or (surface-shaded-p e)
                          (surface-client-decorated-p e)
                          (not (generix.theme:show-window-titlebars-p)))
                (let* ((th-px (if (eq (surface-entry-kind e) :foreign)
                                  (if (> foreign-top 0) foreign-top default-title-h)
                                  default-title-h))
                       (th-f (float th-px 1.0f0))
                       (inner-h (- h th-f 6.0f0))
                       (inner-w (- w 8.0f0)))
                  (declare (type fixnum th-px)
                           (type single-float th-f inner-h inner-w))
                  (when (and (> w 6.0f0) (> h (+ th-f 4.0f0)))
                    (frame-buffer-emit-rect sap off (+ x 2.0f0) (+ y th-f) (- w 4.0f0) 1.0f0
                                            :fill-rgba +xray-cyan-line+
                                            :border-rgba 0
                                            :border-w 0.0f0))
                  (when (and (> inner-w 4.0f0) (> inner-h 4.0f0))
                    (frame-buffer-emit-rect sap off (+ x 4.0f0) (+ y th-f 2.0f0) inner-w inner-h
                                            :fill-rgba 0
                                            :border-rgba +xray-cyan-inner+
                                            :border-w 1.0f0)))))))))
    ;; Front Panel structural outline
    (when (/= (engine-front-panel-texture engine) +hal-handle-null+)
      (let* ((r (engine-front-panel-rect engine))
             (fw (aref r 2))
             (fh (aref r 3)))
        (declare (type (simple-array single-float (4)) r)
                 (type single-float fw fh))
        (when (and (> fw 1.0f0) (> fh 1.0f0))
          (frame-buffer-emit-rect sap off (aref r 0) (aref r 1) fw fh
                                  :fill-rgba 0
                                  :border-rgba +xray-cyan+
                                  :border-w 1.0f0))))
    ;; Top Strip structural outline (if visible)
    (when (/= (engine-top-bar-texture engine) +hal-handle-null+)
      (let* ((r (engine-top-bar-rect engine))
             (tw (aref r 2))
             (th (aref r 3)))
        (declare (type (simple-array single-float (4)) r)
                 (type single-float tw th))
        (when (and (> tw 1.0f0) (> th 1.0f0))
          (frame-buffer-emit-rect sap off (aref r 0) (aref r 1) tw th
                                  :fill-rgba 0
                                  :border-rgba +xray-cyan+
                                  :border-w 1.0f0)))))
  nil)

(defun %emit-litho-overlays (engine sap off)
  "Zero-cons compositor callback installed into GENERIX.TIER1:*LITHO-OVERLAY-EMIT-FN*."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer sap)
           (type (unsigned-byte 32) off)
           (optimize (speed 3) (safety 1)))
  ;; 1) Structural X-Ray outlines + cached label tags
  (when *xray-mode-p*
    (%emit-xray-outlines engine sap off)
    (let ((xtex *xray-tex*))
      (declare (type (unsigned-byte 64) xtex))
      (when (/= xtex +hal-handle-null+)
        (let ((r *xray-rect*))
          (declare (type (simple-array single-float (4)) r))
          (frame-buffer-emit-textured-quad sap off xtex
                                           (aref r 0) (aref r 1)
                                           (aref r 2) (aref r 3))))))
  ;; 2) Shared Presentation Hover Peek Card OR Toolkit Tooltip (always above X-Ray outlines)
  (when (not (eq *card-surface-mode* :none))
    (let ((ptex *hover-peek-tex*))
      (declare (type (unsigned-byte 64) ptex))
      (when (/= ptex +hal-handle-null+)
        (let ((r *hover-peek-rect*))
          (declare (type (simple-array single-float (4)) r))
          (frame-buffer-emit-textured-quad sap off ptex
                                           (aref r 0) (aref r 1)
                                           (aref r 2) (aref r 3))))))
  nil)

;;; ---------------------------------------------------------------------------
;;; Synchronizer & Shutdown Cleanup
;;; ---------------------------------------------------------------------------

(defun %destroy-xray-surface (backend)
  "Free X-Ray label canvas and HAL texture when X-Ray turns off or session shuts down."
  (when (/= *xray-tex* +hal-handle-null+)
    (when backend
      (ignore-errors (backend-destroy-texture backend *xray-tex*)))
    (setf *xray-tex* +hal-handle-null+))
  (when *xray-canvas*
    (ignore-errors (destroy-rgba-canvas *xray-canvas*))
    (setf *xray-canvas* nil)))

(defun %destroy-hover-peek-surface (backend)
  "Free Hover Peek canvas and HAL texture on session shutdown."
  (when (/= *hover-peek-tex* +hal-handle-null+)
    (when backend
      (ignore-errors (backend-destroy-texture backend *hover-peek-tex*)))
    (setf *hover-peek-tex* +hal-handle-null+))
  (when *hover-peek-canvas*
    (ignore-errors (destroy-rgba-canvas *hover-peek-canvas*))
    (setf *hover-peek-canvas* nil)))

(defun release-litho-overlays (&optional backend)
  "Uninstall overlay emit hook, clear target lights, and release all cached canvases/textures."
  (when (eq generix.tier1:*litho-overlay-emit-fn* #'%emit-litho-overlays)
    (setf generix.tier1:*litho-overlay-emit-fn* nil))
  (setf *litho-overlay-emit-installed-p* nil)
  (clear-target-light-rects)
  (dismiss-hover-peek)
  (hide-ui-tooltip)
  (setf *hover-peek-was-visible-p* nil
        *hover-peek-needs-engine-dirty* nil
        *hover-peek-theme-gen* -1
        *tooltip-was-visible-p* nil
        *tooltip-needs-engine-dirty* nil
        *card-surface-mode* :none
        *card-w* +hover-peek-canvas-w+
        *card-h* +hover-peek-canvas-h+
        *xray-mode-p* nil
        *xray-was-active-p* nil
        *xray-last-sig* -1)
  (%destroy-hover-peek-surface backend)
  (%destroy-xray-surface backend)
  nil)

(defun sync-litho-overlays (session &optional now-ms)
  "Synchronize Chroma Lithograph Hover Peek Card, Toolkit Tooltips, and Structural X-Ray Overlay once per session-step.
STRICT 0 B GC FAST PATH when all overlays are inactive and idle."
  ;; Critical 0-B-GC fast path (~4 instructions when idle)
  (when (and (not *xray-mode-p*)
             (not *xray-was-active-p*)
             (not *hover-peek-active-p*)
             (not *hover-peek-was-visible-p*)
             (null *hover-peek-pending-obj*)
             (not *hover-peek-needs-engine-dirty*)
             (not *tooltip-active-p*)
             (not *tooltip-was-visible-p*)
             (null *tooltip-spec*)
             (not *tooltip-needs-engine-dirty*)
             (not *litho-overlay-emit-installed-p*))
    (return-from sync-litho-overlays nil))
  (when (null session)
    (return-from sync-litho-overlays nil))
  (multiple-value-bind (eng backend)
      (if (typep session 'tier1-engine)
          (values session (engine-backend session))
          (values (generix.session:session-engine session)
                  (generix.session:session-backend session)))
    (when (or (null eng) (null backend))
      (return-from sync-litho-overlays nil))
    (let ((changed nil))
      ;; ------------------------------------------------------------------
      ;; 1) Shared Card Surface: Presentation Hover Peek Card OR Toolkit Tooltip
      ;; ------------------------------------------------------------------
      (when (and (or *hover-peek-active-p* *hover-peek-pending-obj*)
                 (or (not (hover-peek-enabled-p)) (engine-locked-p eng)))
        (dismiss-hover-peek))
      (when (and (or *tooltip-active-p* *tooltip-spec*)
                 (engine-locked-p eng))
        (hide-ui-tooltip))
      ;; Advance dwell timers (0 B GC while counting down)
      (let ((need-clock (or (and *hover-peek-pending-obj*
                                 (not *hover-peek-visible-p*)
                                 (hover-peek-enabled-p))
                            (and *tooltip-spec*
                                 (not *tooltip-visible-p*)
                                 (not *tooltip-imperative-p*)))))
        (when need-clock
          (let ((t-now (if now-ms
                           (if (typep now-ms 'fixnum) (the fixnum now-ms) (the fixnum (truncate now-ms)))
                           (%now-ms))))
            (declare (type fixnum t-now))
            (when (and *hover-peek-pending-obj*
                       (not *hover-peek-visible-p*)
                       (hover-peek-enabled-p)
                       (>= (- t-now *hover-peek-dwell-start-ms*) *hover-peek-dwell-ms*))
              (setf *hover-peek-visible-p* t
                    *hover-peek-active-p* t
                    *hover-peek-dirty-p* t
                    *hover-peek-pos-dirty-p* t))
            (when (and *tooltip-spec*
                       (not *tooltip-visible-p*)
                       (not *tooltip-imperative-p*)
                       (>= (- t-now *tooltip-dwell-start-ms*) *tooltip-dwell-ms*))
              (setf *tooltip-visible-p* t
                    *tooltip-active-p* t
                    *tooltip-dirty-p* t
                    *tooltip-pos-dirty-p* t)))))
      ;; Priority: imperative show-tooltip wins immediately; otherwise X-Ray Hover Peek wins over widget tooltip.
      (let* ((show-peek-p (and *hover-peek-visible-p*
                               (hover-peek-enabled-p)
                               (not *tooltip-imperative-p*)))
             (show-tip-p  (and (not show-peek-p) *tooltip-visible-p*)))
        (cond
          (show-peek-p
           (unless (eq *card-surface-mode* :hover-peek)
             (setf *card-surface-mode* :hover-peek
                   *hover-peek-dirty-p* t
                   *hover-peek-pos-dirty-p* t))
           (let* ((out (%find-output-at eng *hover-peek-anchor-x* *hover-peek-anchor-y*))
                  (sfp (%clamped-scale-fp out))
                  (tgen (theme-generation)))
             (multiple-value-bind (c tex recreated-p)
                 (%ensure-overlay-surface backend *hover-peek-canvas* *hover-peek-tex*
                                          +hover-peek-canvas-w+ +hover-peek-canvas-h+ sfp)
               (when recreated-p
                 (setf *hover-peek-canvas* c
                       *hover-peek-tex* tex
                       *hover-peek-dirty-p* t))
               (setf *card-w* +hover-peek-canvas-w+
                     *card-h* +hover-peek-canvas-h+)
               (when (/= tgen *hover-peek-theme-gen*)
                 (setf *hover-peek-dirty-p* t))
               (when *hover-peek-dirty-p*
                 (%paint-hover-peek-card c eng (active-theme))
                 (%upload-overlay-surface backend tex c)
                 (setf *hover-peek-dirty-p* nil
                       *hover-peek-theme-gen* tgen
                       changed t))
               (when (or *hover-peek-pos-dirty-p* changed)
                 (%compute-card-position eng +hover-peek-canvas-w+ +hover-peek-canvas-h+
                                         *hover-peek-anchor-x* *hover-peek-anchor-y*)
                 (setf *hover-peek-pos-dirty-p* nil
                       changed t))
               (setf *hover-peek-was-visible-p* t
                     *hover-peek-needs-engine-dirty* nil))))
          (show-tip-p
           (unless (eq *card-surface-mode* :tooltip)
             (setf *card-surface-mode* :tooltip
                   *tooltip-dirty-p* t
                   *tooltip-pos-dirty-p* t))
           (let* ((out (%find-output-at eng *tooltip-anchor-x* *tooltip-anchor-y*))
                  (sfp (%clamped-scale-fp out))
                  (tgen (theme-generation)))
             (when (or (/= tgen *hover-peek-theme-gen*)
                       (null *hover-peek-canvas*)
                       (= *hover-peek-tex* +hal-handle-null+)
                       (/= (canvas-scale-fp *hover-peek-canvas*) sfp))
               (setf *tooltip-dirty-p* t))
             (when *tooltip-dirty-p*
               (multiple-value-bind (cw ch title-fit body-lines short-fit accent-kw)
                   (%layout-tooltip-spec *tooltip-spec* sfp)
                 (let ((canvas-w (+ cw +tooltip-shadow+))
                       (canvas-h (+ ch +tooltip-shadow+)))
                   (setf *card-w* canvas-w
                         *card-h* canvas-h)
                   (multiple-value-bind (c tex recreated-p)
                       (%ensure-overlay-surface backend *hover-peek-canvas* *hover-peek-tex*
                                                canvas-w canvas-h sfp)
                     (when recreated-p
                       (setf *hover-peek-canvas* c
                             *hover-peek-tex* tex))
                     (%paint-tooltip-card c (active-theme) cw ch
                                          title-fit body-lines short-fit accent-kw)
                     (%upload-overlay-surface backend tex c)
                     (setf *tooltip-dirty-p* nil
                           *hover-peek-theme-gen* tgen
                           changed t)))))
             (when (or *tooltip-pos-dirty-p* changed)
               (%compute-card-position eng *card-w* *card-h*
                                       *tooltip-anchor-x* *tooltip-anchor-y*)
               (setf *tooltip-pos-dirty-p* nil
                     changed t))
             (setf *tooltip-was-visible-p* t
                   *tooltip-needs-engine-dirty* nil)))
          (t
           (unless (eq *card-surface-mode* :none)
             (setf *card-surface-mode* :none
                   changed t))
           (when (or *hover-peek-was-visible-p* *hover-peek-needs-engine-dirty*
                     *tooltip-was-visible-p* *tooltip-needs-engine-dirty*)
             (setf *hover-peek-was-visible-p* nil
                   *hover-peek-needs-engine-dirty* nil
                   *tooltip-was-visible-p* nil
                   *tooltip-needs-engine-dirty* nil
                   changed t))))
        ;; ------------------------------------------------------------------
        ;; 2) Structural X-Ray Blueprint Overlay
        ;; ------------------------------------------------------------------
        (cond
          ((and *xray-mode-p* (not (engine-locked-p eng)))
           (let* ((out (engine-panel-output eng))
                  (ox (if out (output-entry-x out) 0))
                  (oy (if out (output-entry-y out) 0))
                  (ow (max 64 (if out (output-entry-width out) (engine-output-width eng))))
                  (oh (max 64 (if out (output-entry-height out) (engine-output-height eng))))
                  (sfp (%clamped-scale-fp out))
                  (sig (%compute-xray-signature eng)))
             (setf *xray-titlebar-h* (if (generix.theme:show-window-titlebars-p)
                                         (theme-titlebar-h (active-theme))
                                         0))
             (multiple-value-bind (xc xtex recreated-p)
                 (%ensure-overlay-surface backend *xray-canvas* *xray-tex* ow oh sfp)
               (when recreated-p
                 (setf *xray-canvas* xc
                       *xray-tex* xtex))
               (when (or recreated-p
                         (/= sig *xray-last-sig*)
                         (/= ox *xray-origin-x*)
                         (/= oy *xray-origin-y*))
                 (%paint-xray-overlay xc eng ox oy)
                 (%upload-overlay-surface backend xtex xc)
                 (let ((r *xray-rect*))
                   (declare (type (simple-array single-float (4)) r))
                   (setf (aref r 0) (float ox 1.0f0)
                         (aref r 1) (float oy 1.0f0)
                         (aref r 2) (float ow 1.0f0)
                         (aref r 3) (float oh 1.0f0)))
                 (setf *xray-origin-x* ox
                       *xray-origin-y* oy
                       *xray-last-sig* sig
                       changed t))
               (setf *xray-was-active-p* t))))
          (*xray-was-active-p*
           (%destroy-xray-surface backend)
           (setf *xray-was-active-p* nil
                 *xray-last-sig* -1
                 changed t)))
        ;; ------------------------------------------------------------------
        ;; 3) Install / Uninstall Tier-1 Zero-Cons Emit Callback
        ;; ------------------------------------------------------------------
        (let ((any-visible (or (and *xray-mode-p* (not (engine-locked-p eng)))
                               show-peek-p
                               show-tip-p)))
          (cond
            (any-visible
             (unless (and *litho-overlay-emit-installed-p*
                          (eq generix.tier1:*litho-overlay-emit-fn* #'%emit-litho-overlays))
               (setf generix.tier1:*litho-overlay-emit-fn* #'%emit-litho-overlays
                     *litho-overlay-emit-installed-p* t
                     changed t)))
            (*litho-overlay-emit-installed-p*
             (when (eq generix.tier1:*litho-overlay-emit-fn* #'%emit-litho-overlays)
               (setf generix.tier1:*litho-overlay-emit-fn* nil))
             (setf *litho-overlay-emit-installed-p* nil
                   changed t)))))
      (when changed
        (engine-mark-dirty eng)
        t))))

;; Wire first-class generix.ui toolkit tooltip hooks at load time
(setf generix.ui:*ui-tooltip-show-fn* #'show-ui-tooltip
      generix.ui:*ui-tooltip-hide-fn* #'hide-ui-tooltip)
