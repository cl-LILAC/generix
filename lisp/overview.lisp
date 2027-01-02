;;;; Mission Control: one screen with every Activity along the top and every
;;;; window of one Activity below it, each window as a live miniature.
;;;;
;;;; This file draws and decides; it owns no texture, no canvas and no input
;;;; source. A host wires it in like this:
;;;;
;;;;   state    (make-overview-state), one for the session.
;;;;   opening  OVERVIEW-TOGGLE from a key binding, or OVERVIEW-OPEN when
;;;;            OVERVIEW-CHECK-HOT-CORNER returns :TRIGGER for a pointer position.
;;;;   input    hand pointer motion, pointer buttons and keys to the three
;;;;            OVERVIEW-HANDLE- functions first. Each returns true when the
;;;;            overview took the event.
;;;;   frames   call OVERVIEW-STEP once per frame. While OVERVIEW-VISIBLE-P,
;;;;            paint OVERVIEW-RENDER-CHROME into a canvas the size of the output
;;;;            whenever OVERVIEW-DIRTY-P, show that canvas as one quad over the
;;;;            output, and then call OVERVIEW-EMIT-LIVE-THUMBNAILS so the live
;;;;            windows land on top of it.
;;;;
;;;; All rectangles are in desktop coordinates, the ones pointer events and
;;;; SURFACE-ENTRY use. Only OVERVIEW-RENDER-CHROME subtracts the origin of the
;;;; output, because its canvas starts there.
;;;;
;;;; The chrome leaves a transparent hole under every miniature and keeps its own
;;;; furniture outside those holes, so the picture is also right when a host
;;;; draws the miniatures first and the chrome over them.
;;;;
;;;; Cards live in arrays made with the state. Stepping, emitting miniatures,
;;;; testing the hot corner and moving the pointer over an unchanged target
;;;; allocate nothing. Laying out and painting chrome may allocate label strings.
;;;;
;;;; The overview belongs to the UI thread. It takes no lock.

(defpackage #:generix.overview
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.canvas
        #:generix.theme #:generix.motion #:generix.sound)
  (:export
   ;; State
   #:overview-state
   #:make-overview-state
   #:overview-active-p
   #:overview-visible-p
   #:overview-closing-p
   #:overview-dirty-p
   #:overview-selected-activity
   #:overview-hovered-window-id
   #:overview-hovered-activity
   #:overview-dragging-window-id
   #:overview-drag-moved-p
   #:overview-zoom
   ;; Life cycle
   #:overview-open
   #:overview-close
   #:overview-toggle
   #:overview-compute-layout
   #:overview-step
   #:overview-release-caches
   ;; Painting
   #:overview-render-chrome
   #:overview-render-secondary-cover
   #:overview-emit-live-thumbnails
   ;; Input
   #:overview-handle-pointer-motion
   #:overview-handle-pointer-button
   #:overview-handle-key
   #:overview-check-hot-corner #:overview-hot-corner-pending-p
   #:*overview-now-fn*
   ;; Reading the layout
   #:overview-window-card
   #:overview-window-count
   #:overview-window-card-id
   #:overview-window-card-entry
   #:overview-window-card-label
   #:overview-window-card-origin
   #:overview-window-card-target
   #:overview-window-card-frame
   #:overview-window-card-close-rect
   #:overview-window-card-rect-at
   #:overview-activity-card
   #:overview-activity-count
   #:overview-activity-card-rect
   #:overview-activity-card-activity
   #:overview-activity-card-window-count
   #:overview-activity-card-new-p
   #:overview-activity-card-label
   #:overview-activity-card-preview-count
   #:overview-activity-card-preview
   #:overview-stage-bounds))

(in-package #:generix.overview)

(define-setting :hot-corner-mission-control boolean t
  "Trigger Mission Control overview when resting pointer in the top-left hot corner.")

(define-setting :hot-corner-dwell-ms (integer 0 2000) 120
  "Milliseconds the pointer must dwell in the top-left corner before opening Mission Control.")

;;; ---------------------------------------------------------------------------
;;; 1. Measures, colours and keys
;;; ---------------------------------------------------------------------------

(defconstant +max-window-cards+ 64)
(defconstant +max-activity-cards+ 16)
(defconstant +max-previews+ 8)

(defconstant +strip-h+ 112)
(defconstant +activity-card-w+ 152)
(defconstant +activity-card-h+ 86)
(defconstant +new-card-w+ 96)
(defconstant +strip-gap+ 12)
(defconstant +strip-margin+ 16)

(defconstant +stage-top-gap+ 16)
(defconstant +stage-bottom-gap+ 24)
(defconstant +stage-side-gap+ 24)
(defconstant +cell-pad+ 14)
(defconstant +card-border+ 3)
(defconstant +card-header+ 22)
(defconstant +close-size+ 16)
(defconstant +single-percent+ 68)

(defconstant +drag-threshold+ 8)
(defconstant +drag-stage-w+ 200)
(defconstant +drag-strip-w+ 72)
(defconstant +corner-size+ 4)
(defconstant +corner-rearm+ 32)

(defconstant +scrim-rgb+ #x0B0F1800)
(defconstant +scrim-alpha+ #xD8)
(defconstant +well-rgba+ #x0B0D12FF)
(defconstant +tray-base+ #x161B26FF)
(defconstant +tray-hi+ #x2B3345FF)
(defconstant +tray-lo+ #x07090DFF)
(defconstant +preview-rgba+ #x566178FF)
(defconstant +hairline+ #x080A0EFF)

;; Below this zoom a card is still close to the window it came from, so it shows
;; its frame only; titles and close buttons appear once it has shrunk.
(defconstant +furnish-zoom+ 0.35f0)

(defconstant +left-button+ 272)
(defconstant +mod-shift+ #x01)
(defconstant +mod-super+ #x40)
(defconstant +key-escape+ #xFF1B)
(defconstant +key-return+ #xFF0D)
(defconstant +key-keypad-enter+ #xFF8D)
(defconstant +key-tab+ #xFF09)
(defconstant +key-back-tab+ #xFE20)
(defconstant +key-left+ #xFF51)
(defconstant +key-up+ #xFF52)
(defconstant +key-right+ #xFF53)
(defconstant +key-down+ #xFF54)
(defconstant +key-delete+ #xFFFF)

(defparameter *empty-hint* "Empty Activity — click another Activity above or press Esc")

;;; ---------------------------------------------------------------------------
;;; 2. Cards and state
;;; ---------------------------------------------------------------------------

(defstruct (overview-window-card (:constructor %make-window-card) (:conc-name wc-)
                                 (:copier nil) (:predicate nil))
  "One window on the stage: where it sits on the desktop, where its miniature
sits in the overview, and the close button of its card. Made once with the state
and refilled by every layout."
  (live-p nil :type boolean)
  (entry nil :type (or null surface-entry))
  (id 0 :type (unsigned-byte 64))
  (title "" :type string)                ; the window's own title object, to notice a change
  (label "" :type string)                ; the title cut to fit the card
  (label-w 0 :type fixnum)
  (ox 0 :type fixnum) (oy 0 :type fixnum) (ow 1 :type fixnum) (oh 1 :type fixnum)
  (tx 0 :type fixnum) (ty 0 :type fixnum) (tw 1 :type fixnum) (th 1 :type fixnum)
  (cx 0 :type fixnum) (cy 0 :type fixnum) (cw 0 :type fixnum) (ch 0 :type fixnum))

(defstruct (overview-activity-card (:constructor %make-activity-card) (:conc-name ac-)
                                   (:copier nil) (:predicate nil))
  "One card of the top strip: an Activity with small boxes for its windows, or
the card that makes a new Activity. Made once with the state and refilled by
every layout."
  (activity nil :type symbol)
  (new-p nil :type boolean)
  (window-count 0 :type fixnum)
  (label "" :type string)
  (label-w 0 :type fixnum)
  (x 0 :type fixnum) (y 0 :type fixnum) (w 0 :type fixnum) (h 0 :type fixnum)
  (preview-count 0 :type fixnum)
  (previews (make-array (* 4 +max-previews+) :element-type 'fixnum :initial-element 0)
            :type (simple-array fixnum (*))))

(defstruct (overview-state (:constructor %make-overview-state) (:conc-name ov-)
                           (:copier nil) (:predicate nil))
  "Everything Mission Control remembers: whether it is open, which Activity it
shows, what the pointer is over or dragging, the laid-out cards and the hot
corner. Make one with MAKE-OVERVIEW-STATE and keep it for the session."
  (active-p nil :type boolean)
  (closing-p nil :type boolean)
  (dirty-p t :type boolean)
  (animating-p nil :type boolean)
  (selected-activity nil :type symbol)
  ;; What the pointer or the keyboard has picked out.
  (hovered-window-id 0 :type (unsigned-byte 64))
  (hovered-close-p nil :type boolean)
  (hovered-activity nil :type symbol)
  (hovered-new-p nil :type boolean)
  ;; A press, and the drag that may grow out of it.
  (press-kind nil :type symbol)          ; :window :close :activity :new :backdrop
  (press-activity nil :type symbol)
  (press-window-id 0 :type (unsigned-byte 64))
  (press-x 0 :type fixnum) (press-y 0 :type fixnum)
  (dragging-window-id 0 :type (unsigned-byte 64))
  (drag-moved-p nil :type boolean)
  (drag-x 0 :type fixnum) (drag-y 0 :type fixnum)
  ;; The last layout.
  (output-x 0 :type fixnum) (output-y 0 :type fixnum)
  (output-w 1 :type fixnum) (output-h 1 :type fixnum)
  (stage-x 0 :type fixnum) (stage-y 0 :type fixnum)
  (stage-w 1 :type fixnum) (stage-h 1 :type fixnum)
  (grid-columns 1 :type fixnum)
  (window-count 0 :type fixnum)
  (window-cards #() :type simple-vector)
  (activity-count 0 :type fixnum)
  (activity-cards #() :type simple-vector) ; the Activities, then the New card
  (order (make-array +max-window-cards+ :element-type 'fixnum :initial-element 0)
         :type (simple-array fixnum (*)))
  (signature 0 :type (unsigned-byte 48))
  (layout-gen 0 :type fixnum)
  ;; Cached offscreen Activity strip canvas and signature.
  (strip-canvas nil)
  (strip-cache-valid-p nil :type boolean)
  (strip-cache-theme nil)
  (strip-cache-theme-gen -1 :type fixnum)
  (strip-cache-w 0 :type fixnum)
  (strip-cache-h 0 :type fixnum)
  (strip-cache-ox 0 :type fixnum)
  (strip-cache-oy 0 :type fixnum)
  (strip-cache-selected nil :type symbol)
  (strip-cache-hovered-activity nil :type symbol)
  (strip-cache-hovered-new-p nil :type boolean)
  (strip-cache-drop-target nil :type symbol)
  (strip-cache-activity-count 0 :type fixnum)
  (strip-cache-sig 0 :type (unsigned-byte 48))
  (strip-tray-x 0 :type fixnum)
  (strip-tray-y 0 :type fixnum)
  (strip-tray-w 0 :type fixnum)
  (strip-tray-h 0 :type fixnum)
  (strip-render-count 0 :type fixnum)
  ;; Previous rendered frame state for settled partial dirty-rect updates.
  (last-render-valid-p nil :type boolean)
  (last-render-canvas nil)
  (last-render-zoom -1f0 :type single-float)
  (last-render-motion-shadow-p nil :type boolean)
  (last-render-theme nil)
  (last-render-theme-gen -1 :type fixnum)
  (last-render-w 0 :type fixnum)
  (last-render-h 0 :type fixnum)
  (last-render-ox 0 :type fixnum)
  (last-render-oy 0 :type fixnum)
  (last-render-activity nil :type symbol)
  (last-render-layout-gen -1 :type fixnum)
  (last-render-strip-sig 0 :type (unsigned-byte 48))
  (last-render-hovered-id 0 :type (unsigned-byte 64))
  (last-render-hovered-close-p nil :type boolean)
  (last-render-focused-id 0 :type (unsigned-byte 64))
  (last-render-dragged-id 0 :type (unsigned-byte 64))
  (last-render-emittable-lo 0 :type fixnum)
  (last-render-emittable-hi 0 :type fixnum)
  (last-drag-has-p nil :type boolean)
  (last-drag-target nil :type symbol)
  (last-drag-x 0 :type fixnum)
  (last-drag-y 0 :type fixnum)
  (last-drag-w 0 :type fixnum)
  (last-drag-h 0 :type fixnum)
  ;; The hot corner.
  (corner-armed-p t :type boolean)
  (corner-since -1 :type fixnum))

(defun make-overview-state ()
  "A closed overview. Its 64 window cards and 16 Activity cards are allocated
here, once, so that later frames allocate nothing."
  (let ((windows (make-array +max-window-cards+))
        (activities (make-array (1+ +max-activity-cards+))))
    (dotimes (i +max-window-cards+) (setf (svref windows i) (%make-window-card)))
    (dotimes (i (1+ +max-activity-cards+)) (setf (svref activities i) (%make-activity-card)))
    (%make-overview-state :window-cards windows :activity-cards activities)))

(defun overview-active-p (ov)
  "True from OVERVIEW-OPEN until the closing animation has finished."
  (ov-active-p ov))

(defun overview-visible-p (ov)
  "True while the overview must be drawn, which includes the time it takes to
spring shut."
  (ov-active-p ov))

(defun overview-closing-p (ov)
  "True while the overview springs shut. It no longer takes input then."
  (ov-closing-p ov))

(defun overview-dirty-p (ov)
  "True when the chrome no longer matches the state and OVERVIEW-RENDER-CHROME
must run again. Rendering clears it; SETF it to force or to skip a repaint."
  (ov-dirty-p ov))

(defun (setf overview-dirty-p) (dirty ov)
  "Mark the chrome as needing a repaint, or as painted."
  (setf (ov-dirty-p ov) (and dirty t))
  dirty)

(defun overview-selected-activity (ov)
  "The Activity whose windows fill the stage. It starts as the engine's own
Activity and changes when another card of the strip is clicked."
  (ov-selected-activity ov))

(defun overview-hovered-window-id (ov)
  "The surface id of the window card the pointer is over or the keyboard has
highlighted, or 0."
  (ov-hovered-window-id ov))

(defun overview-hovered-activity (ov)
  "The Activity whose strip card the pointer is over, or NIL. During a drag this
is the Activity the window would be dropped on."
  (ov-hovered-activity ov))

(defun overview-dragging-window-id (ov)
  "The surface id of the window card held by the left button, or 0. It is set as
soon as the button goes down; see OVERVIEW-DRAG-MOVED-P."
  (ov-dragging-window-id ov))

(defun overview-drag-moved-p (ov)
  "True once the held card has travelled more than 8 pixels and has become a
drag. Before that, releasing the button is a click."
  (ov-drag-moved-p ov))

(declaim (inline overview-zoom))
(defun overview-zoom ()
  "How far the overview has sprung open: 0 with every miniature on its window, 1
with every miniature in its place on the stage. A spring passes a little over 1."
  (motion-value :mission-control 1f0))

;;; ---------------------------------------------------------------------------
;;; 3. Geometry
;;; ---------------------------------------------------------------------------

(declaim (inline px inside-p snap frame-of activity-well))

(defun px (value)
  "VALUE as a whole pixel. Pointer positions arrive as single floats."
  (cond ((typep value 'fixnum) value)
        ((typep value 'single-float) (if (< -1f9 value 1f9) (values (truncate value)) 0))
        (t (values (round value)))))

(defun inside-p (px py x y w h)
  (declare (type fixnum px py x y w h))
  (and (<= x px) (< px (+ x w)) (<= y py) (< py (+ y h))))

(defun snap (value)
  "VALUE rounded to a whole pixel, still a single float."
  (declare (type single-float value))
  (if (< -1f9 value 1f9) (float (the fixnum (values (round value))) 1f0) value))

(defun frame-of (x y w h)
  "The card around the miniature X Y W H: a border on three sides and a header on top."
  (declare (type fixnum x y w h))
  (values (- x +card-border+) (- y +card-header+)
          (+ w (* 2 +card-border+)) (+ h +card-header+ +card-border+)))

(defun activity-well (x y w h)
  "The part of the Activity card X Y W H that holds the window boxes."
  (declare (type fixnum x y w h))
  (values (+ x 6) (+ y 8) (max 0 (- w 12)) (max 0 (- h 30))))

(declaim (inline card-rect-at card-pixels-at drag-rect card-emittable-p))

(defun card-rect-at (card zoom)
  "The miniature of CARD at ZOOM as four single floats on whole pixels."
  (declare (type overview-window-card card) (type single-float zoom))
  (flet ((mix (from to)
           (declare (type fixnum from to))
           (snap (+ (float from 1f0) (* (float (- to from) 1f0) zoom)))))
    (declare (inline mix))
    (values (mix (wc-ox card) (wc-tx card)) (mix (wc-oy card) (wc-ty card))
            (max 1f0 (mix (wc-ow card) (wc-tw card))) (max 1f0 (mix (wc-oh card) (wc-th card))))))

(defun card-pixels-at (card zoom)
  "CARD-RECT-AT as four fixnums."
  (declare (type overview-window-card card) (type single-float zoom))
  (multiple-value-bind (x y w h) (card-rect-at card zoom)
    (values (px x) (px y) (px w) (px h))))

(defun drag-rect (ov card)
  "Where the miniature of the dragged CARD is drawn: smaller, under the pointer,
and smaller still over the strip, so that the card it would drop on stays in view."
  (declare (type overview-state ov) (type overview-window-card card))
  (let* ((tw (max 1 (wc-tw card)))
         (over-strip (< (ov-drag-y ov) (+ (ov-output-y ov) +strip-h+)))
         (w (max 24 (min (if over-strip +drag-strip-w+ +drag-stage-w+) (floor (* tw 3) 5))))
         (h (max 1 (floor (* (wc-th card) w) tw))))
    (declare (type fixnum tw w h))
    (values (- (ov-drag-x ov) (floor w 2)) (- (ov-drag-y ov) (floor h 2)) w h)))

(defun overview-window-p (entry)
  ;; Hidden reusable surfaces (including the pooled Meta-Run) still own
  ;; textures and an Activity, but are not selectable desktop windows.
  (and (surface-entry-active-p entry) (not (surface-entry-hidden-p entry))))

(defun current-window-card-p (card)
  (let ((entry (wc-entry card)))
    (and entry (overview-window-p entry) (= (surface-entry-id entry) (wc-id card)))))

(defun card-emittable-p (card)
  "True when CARD still stands for a window that has something to show."
  (declare (type overview-window-card card))
  (let ((entry (wc-entry card)))
    (and (wc-live-p card) (current-window-card-p card)
         (or (eq (surface-entry-kind entry) :foreign)
             (/= (surface-entry-texture-id entry) +hal-handle-null+)))))

;;; ---------------------------------------------------------------------------
;;; 4. Reading the layout
;;; ---------------------------------------------------------------------------

(defun overview-window-count (ov)
  "The number of window cards on the stage."
  (ov-window-count ov))

(defun overview-window-card (ov index)
  "Window card INDEX of the stage, counted from 0 in reading order."
  (assert (< -1 index (ov-window-count ov)) (index) "No window card ~D." index)
  (svref (ov-window-cards ov) index))

(defun overview-window-card-id (card)
  "The surface id of the window CARD stands for."
  (wc-id card))

(defun overview-window-card-entry (card)
  "The SURFACE-ENTRY of the window CARD stands for."
  (wc-entry card))

(defun overview-window-card-label (card)
  "The title drawn in the header of CARD, already cut to fit."
  (wc-label card))

(defun overview-window-card-origin (card)
  "The window's rectangle on the desktop as the values X Y W H."
  (values (wc-ox card) (wc-oy card) (wc-ow card) (wc-oh card)))

(defun overview-window-card-target (card)
  "The rectangle of the miniature on the stage as the values X Y W H. It has the
proportions of the window and is never larger than the window."
  (values (wc-tx card) (wc-ty card) (wc-tw card) (wc-th card)))

(defun overview-window-card-frame (card)
  "The rectangle of the whole card on the stage, header and border included, as
the values X Y W H. Cards never overlap and never leave the stage."
  (frame-of (wc-tx card) (wc-ty card) (wc-tw card) (wc-th card)))

(defun overview-window-card-close-rect (card)
  "The rectangle of the close button of CARD as the values X Y W H."
  (values (wc-cx card) (wc-cy card) (wc-cw card) (wc-ch card)))

(defun overview-window-card-rect-at (card zoom)
  "The rectangle of the miniature at ZOOM as four single floats on whole pixels:
the desktop rectangle at 0, the stage rectangle at 1, a straight line between."
  (card-rect-at card (float zoom 1f0)))

(defun overview-activity-count (ov)
  "The number of Activity cards in the strip, not counting the New card."
  (ov-activity-count ov))

(defun overview-activity-card (ov index)
  "Strip card INDEX, counted from the left. The card at OVERVIEW-ACTIVITY-COUNT
is the New card."
  (assert (<= 0 index (ov-activity-count ov)) (index) "No strip card ~D." index)
  (svref (ov-activity-cards ov) index))

(defun overview-activity-card-rect (card)
  "The rectangle of strip CARD as the values X Y W H."
  (values (ac-x card) (ac-y card) (ac-w card) (ac-h card)))

(defun overview-activity-card-activity (card)
  "The Activity keyword of strip CARD, or NIL for the New card."
  (ac-activity card))

(defun overview-activity-card-window-count (card)
  "The number of windows in the Activity of strip CARD."
  (ac-window-count card))

(defun overview-activity-card-new-p (card)
  "True for the card that makes a new Activity."
  (ac-new-p card))

(defun overview-activity-card-label (card)
  "The caption of strip CARD: the Activity's name and its window count."
  (ac-label card))

(defun overview-activity-card-preview-count (card)
  "The number of small window boxes drawn inside strip CARD, at most 8."
  (ac-preview-count card))

(defun overview-activity-card-preview (card index)
  "Small window box INDEX of strip CARD as the values X Y W H."
  (assert (< -1 index (ac-preview-count card)) (index) "No preview ~D." index)
  (let ((boxes (ac-previews card)) (at (* 4 index)))
    (values (aref boxes at) (aref boxes (+ at 1)) (aref boxes (+ at 2)) (aref boxes (+ at 3)))))

(defun overview-stage-bounds (ov)
  "The rectangle below the strip that the window cards are packed into, as the
values X Y W H."
  (values (ov-stage-x ov) (ov-stage-y ov) (ov-stage-w ov) (ov-stage-h ov)))

;;; ---------------------------------------------------------------------------
;;; 5. Layout
;;; ---------------------------------------------------------------------------

(defun fit-label (text max-w font)
  "TEXT, or a copy ending in two dots that is no wider than MAX-W pixels."
  (let* ((text (if (> (length text) 96) (subseq text 0 96) text))
         (len (length text)))
    (cond
      ((<= (measure-text text :font font) max-w) text)
      ((<= len 1) "")
      (t
       (let ((lo 1) (hi (1- len)) (best nil))
         (loop while (<= lo hi) do
           (let* ((mid (ash (+ lo hi) -1))
                  (cut (concatenate 'string (subseq text 0 mid) "..")))
             (if (<= (measure-text cut :font font) max-w)
                 (setf best cut
                       lo (1+ mid))
                 (setf hi (1- mid)))))
         (or best ""))))))

(defun fill-activity-card (ov engine card activity x y w h)
  "Make CARD the strip card of ACTIVITY at X Y W H: count its windows and place a
small box for each of the first eight where the window sits on the output."
  (declare (type overview-state ov) (type tier1-engine engine)
           (type overview-activity-card card) (type fixnum x y w h))
  (let ((count 0) (boxes 0) (previews (ac-previews card))
        (out-x (ov-output-x ov)) (out-y (ov-output-y ov))
        (out-w (ov-output-w ov)) (out-h (ov-output-h ov)))
    (declare (type fixnum count boxes))
    (multiple-value-bind (wx wy ww wh) (activity-well x y w h)
      (dotimes (i (engine-surface-count engine))
        (let ((entry (engine-surface-at engine i)))
          (declare (type surface-entry entry))
          (when (and (overview-window-p entry) (eq (surface-entry-activity entry) activity))
            (incf count)
            (when (and (< boxes +max-previews+) (> ww 6) (> wh 6))
              (flet ((scale (value span well) (floor (* (max 0 (min span value)) well) span)))
                (let* ((left (- (surface-entry-x entry) out-x))
                       (top (- (surface-entry-y entry) out-y))
                       (x0 (min (- ww 4) (scale left out-w ww)))
                       (y0 (min (- wh 4) (scale top out-h wh)))
                       (x1 (max (+ x0 4) (scale (+ left (surface-entry-width entry)) out-w ww)))
                       (y1 (max (+ y0 4) (scale (+ top (surface-entry-height entry)) out-h wh)))
                       (at (* 4 boxes)))
                  ;; One pixel of the well stays free around every box.
                  (setf (aref previews at) (+ wx x0 1)
                        (aref previews (+ at 1)) (+ wy y0 1)
                        (aref previews (+ at 2)) (- x1 x0 2)
                        (aref previews (+ at 3)) (- y1 y0 2))
                  (incf boxes))))))))
    (let ((label (fit-label (format nil "~:(~A~) (~D)" activity count) (- w 8) :ui-small)))
      (setf (ac-activity card) activity
            (ac-new-p card) nil
            (ac-window-count card) count
            (ac-preview-count card) boxes
            (ac-label card) label
            (ac-label-w card) (measure-text label :font :ui-small)
            (ac-x card) x (ac-y card) y (ac-w card) w (ac-h card) h))
    card))

(defun layout-strip (ov engine)
  "Place a card for every Activity, and the New card after them, in one centred
row. The row shrinks as a whole when the output is too narrow for it."
  (declare (type overview-state ov) (type tier1-engine engine))
  (let* ((activities (engine-activities engine))
         (n (min +max-activity-cards+ (length activities)))
         (out-w (ov-output-w ov))
         (full (+ (* n (+ +activity-card-w+ +strip-gap+)) +new-card-w+))
         (room (max 1 (min full (- out-w (* 2 +strip-margin+)))))
         (card-w (max 8 (floor (* +activity-card-w+ room) full)))
         (card-h (max 8 (floor (* +activity-card-h+ room) full)))
         (new-w (max 8 (floor (* +new-card-w+ room) full)))
         (gap (max 2 (floor (* +strip-gap+ room) full)))
         (x (+ (ov-output-x ov) (floor (- out-w (+ (* n (+ card-w gap)) new-w)) 2)))
         (y (+ (ov-output-y ov) (floor (- +strip-h+ card-h) 2)))
         (cards (ov-activity-cards ov)))
    (declare (type fixnum n out-w full room card-w card-h new-w gap x y))
    (loop for activity in activities
          for i fixnum from 0 below n
          do (fill-activity-card ov engine (svref cards i) activity x y card-w card-h)
             (incf x (+ card-w gap)))
    (let* ((card (svref cards n))
           (label (fit-label "New" (- new-w 8) :ui-small)))
      (declare (type overview-activity-card card))
      (setf (ac-activity card) nil
            (ac-new-p card) t
            (ac-window-count card) 0
            (ac-preview-count card) 0
            (ac-label card) label
            (ac-label-w card) (measure-text label :font :ui-small)
            (ac-x card) x (ac-y card) y (ac-w card) new-w (ac-h card) card-h))
    (setf (ov-activity-count ov) n)))

(defun grid-columns (n)
  "The number of columns that packs N cards into a balanced grid: 1, 2, 2, 2, 3, ..."
  (declare (type fixnum n))
  (let ((columns 1))
    (declare (type fixnum columns))
    (loop while (< (* columns columns) n) do (incf columns))
    columns))

(defun place-window-card (ov card entry cell-x cell-y cell-w cell-h single-p)
  "Make CARD the card of ENTRY, centred in its cell. The miniature keeps the
proportions of the window and is never drawn larger than the window."
  (declare (type overview-state ov) (type overview-window-card card) (type surface-entry entry)
           (type fixnum cell-x cell-y cell-w cell-h))
  (let* ((ow (max 1 (surface-entry-width entry)))
         (oh (max 1 (surface-entry-height entry)))
         (room-w (- cell-w (* 2 +cell-pad+) (* 2 +card-border+)))
         (room-h (- cell-h (* 2 +cell-pad+) +card-header+ +card-border+)))
    (declare (type fixnum ow oh room-w room-h))
    (when single-p
      (setf room-w (min room-w (- (floor (* (ov-stage-w ov) +single-percent+) 100)
                                  (* 2 +card-border+)))
            room-h (min room-h (- (floor (* (ov-stage-h ov) +single-percent+) 100)
                                  +card-header+ +card-border+))))
    (let* ((room-w (min ow (max 8 room-w)))
           (room-h (min oh (max 8 room-h)))
           (tall-p (<= (* ow room-h) (* oh room-w)))  ; the height runs out first
           (tw (if tall-p (max 1 (values (round (* ow room-h) oh))) room-w))
           (th (if tall-p room-h (max 1 (values (round (* oh room-w) ow)))))
           (frame-w (+ tw (* 2 +card-border+)))
           (frame-h (+ th +card-header+ +card-border+))
           (tx (+ cell-x (floor (- cell-w frame-w) 2) +card-border+))
           (ty (+ cell-y (floor (- cell-h frame-h) 2) +card-header+))
           (close (min +close-size+ tw))
           (title (surface-entry-title entry))
           (shown (cond ((plusp (length title)) title)
                        ((plusp (length (surface-entry-app-id entry))) (surface-entry-app-id entry))
                        (t "Window")))
           (label (fit-label shown (- tw close 14) :ui-small)))
      (declare (type fixnum room-w room-h tw th frame-w frame-h tx ty close))
      (setf (wc-live-p card) t
            (wc-entry card) entry
            (wc-id card) (surface-entry-id entry)
            (wc-title card) title
            (wc-label card) label
            (wc-label-w card) (measure-text label :font :ui-small)
            (wc-ox card) (surface-entry-x entry) (wc-oy card) (surface-entry-y entry)
            (wc-ow card) ow (wc-oh card) oh
            (wc-tx card) tx (wc-ty card) ty (wc-tw card) tw (wc-th card) th
            (wc-cx card) (- (+ tx tw) close) (wc-cy card) (- ty +card-header+ -3)
            (wc-cw card) close (wc-ch card) +close-size+))
    card))

(defun layout-stage (ov engine)
  "Pack the windows of the selected Activity into a grid of equal cells below
the strip, in reading order of their places on the desktop. A short last row is
centred."
  (declare (type overview-state ov) (type tier1-engine engine))
  (let* ((stage-x (+ (ov-output-x ov) +stage-side-gap+))
         (stage-y (+ (ov-output-y ov) +strip-h+ +stage-top-gap+))
         (stage-w (max 1 (- (ov-output-w ov) (* 2 +stage-side-gap+))))
         (stage-h (max 1 (- (+ (ov-output-y ov) (ov-output-h ov)) +stage-bottom-gap+ stage-y)))
         (activity (ov-selected-activity ov))
         (order (ov-order ov))
         (cards (ov-window-cards ov))
         (before (ov-window-count ov))
         (n 0))
    (declare (type fixnum stage-x stage-y stage-w stage-h before n))
    (setf (ov-stage-x ov) stage-x (ov-stage-y ov) stage-y
          (ov-stage-w ov) stage-w (ov-stage-h ov) stage-h)
    (dotimes (i (engine-surface-count engine))
      (let ((entry (engine-surface-at engine i)))
        (declare (type surface-entry entry))
        (when (and (< n +max-window-cards+) (overview-window-p entry)
                   (eq (surface-entry-activity entry) activity))
          (setf (aref order n) i)
          (incf n))))
    ;; A stable insertion sort by row and then column of the desktop position.
    (flet ((place (index)
             (let ((entry (engine-surface-at engine index)))
               (declare (type surface-entry entry))
               (+ (* 65536 (surface-entry-y entry)) (surface-entry-x entry)))))
      (loop for a fixnum from 1 below n
            do (let* ((index (aref order a)) (key (place index)) (b (1- a)))
                 (declare (type fixnum index key b))
                 (loop while (and (>= b 0) (> (place (aref order b)) key))
                       do (setf (aref order (1+ b)) (aref order b))
                          (decf b))
                 (setf (aref order (1+ b)) index))))
    (when (plusp n)
      (let* ((columns (grid-columns n))
             (rows (ceiling n columns))
             (cell-w (floor stage-w columns))
             (cell-h (floor stage-h rows)))
        (declare (type fixnum columns rows cell-w cell-h))
        (setf (ov-grid-columns ov) columns)
        (dotimes (k n)
          (let* ((row (floor k columns))
                 (in-row (if (= row (1- rows)) (- n (* row columns)) columns))
                 (row-x (+ stage-x (floor (- stage-w (* in-row cell-w)) 2))))
            (place-window-card ov (svref cards k) (engine-surface-at engine (aref order k))
                               (+ row-x (* (mod k columns) cell-w)) (+ stage-y (* row cell-h))
                               cell-w cell-h (= n 1))))))
    ;; Cards that fell out of use let go of their windows.
    (loop for k fixnum from n below before
          do (let ((card (svref cards k)))
               (declare (type overview-window-card card))
               (setf (wc-live-p card) nil (wc-entry card) nil (wc-id card) 0
                     (wc-title card) "" (wc-label card) "")))
    (setf (ov-window-count ov) n)))

(declaim (inline window-index-of))
(defun window-index-of (ov id)
  "The index of the card of surface ID, or -1."
  (declare (type overview-state ov) (type (unsigned-byte 64) id))
  (let ((cards (ov-window-cards ov)))
    (dotimes (i (ov-window-count ov) -1)
      (when (= id (wc-id (the overview-window-card (svref cards i)))) (return i)))))

(defun reconcile-pointer-state (ov)
  "Drop a hover, press or drag whose card the new layout no longer has."
  (declare (type overview-state ov))
  (when (and (/= 0 (ov-hovered-window-id ov))
             (minusp (window-index-of ov (ov-hovered-window-id ov))))
    (setf (ov-hovered-window-id ov) 0 (ov-hovered-close-p ov) nil))
  (when (and (/= 0 (ov-dragging-window-id ov))
             (minusp (window-index-of ov (ov-dragging-window-id ov))))
    (setf (ov-dragging-window-id ov) 0 (ov-drag-moved-p ov) nil (ov-press-kind ov) nil))
  (when (and (ov-hovered-activity ov)
             (not (find (ov-hovered-activity ov) (ov-activity-cards ov)
                        :key #'ac-activity :end (ov-activity-count ov))))
    (setf (ov-hovered-activity ov) nil)))

(defun scene-signature (ov engine)
  "A number that changes when a window or an Activity that the layout depends on
comes, goes, moves or changes size. Allocates nothing."
  (declare (type overview-state ov) (type tier1-engine engine))
  (let ((sig (logand #xFFFF (sxhash (ov-selected-activity ov)))))
    (declare (type (unsigned-byte 48) sig))
    (macrolet ((mix (term)
                 `(setf sig (logand #xFFFFFFFFFFFF
                                    (+ (* (logand sig #xFFFFFFFFFF) 33)
                                       (logand (the fixnum ,term) #xFFFFFFFF))))))
      (dolist (name (engine-activities engine)) (mix (sxhash (the symbol name))))
      (dotimes (i (engine-surface-count engine))
        (let ((entry (engine-surface-at engine i)))
          (declare (type surface-entry entry))
          (when (overview-window-p entry)
            (mix i)
            (mix (logand (surface-entry-id entry) #xFFFFFFF))
            (mix (sxhash (surface-entry-activity entry)))
            (mix (surface-entry-x entry))
            (mix (surface-entry-y entry))
            (mix (surface-entry-width entry))
            (mix (surface-entry-height entry))
            (mix (logand (surface-entry-texture-id entry) #xFFFFFFF))))))
    sig))

(defun layout-stale-p (ov engine)
  "True when the windows or Activities have changed since the last layout."
  (declare (type overview-state ov) (type tier1-engine engine))
  (or (/= (ov-signature ov) (scene-signature ov engine))
      (let ((cards (ov-window-cards ov)))
        (dotimes (i (ov-window-count ov) nil)
          (let* ((card (svref cards i)) (entry (wc-entry card)))
            (declare (type overview-window-card card))
            (when (and entry (not (eq (wc-title card) (surface-entry-title entry))))
              (return t)))))))

(defun overview-compute-layout (ov engine output-x output-y output-w output-h)
  "Lay the overview out on the output at OUTPUT-X OUTPUT-Y of size OUTPUT-W by
OUTPUT-H, in desktop pixels, and return the number of window cards.

The top 112 pixels hold the strip: one card per Activity of ENGINE and the New
card, in a centred row. The stage below holds one card per window of the
selected Activity, in a grid of 1, 2x1, 2x2, 3x2, 3x3 and so on. Each card
records the window's desktop rectangle, the rectangle of its miniature and its
close button.

OVERVIEW-OPEN and every action that changes the windows call this themselves.
Call it when the output changes size while the overview is open."
  (declare (type overview-state ov) (type tier1-engine engine))
  (setf (ov-output-x ov) (px output-x)
        (ov-output-y ov) (px output-y)
        (ov-output-w ov) (max 1 (px output-w))
        (ov-output-h ov) (max 1 (px output-h)))
  (unless (member (ov-selected-activity ov) (engine-activities engine))
    (setf (ov-selected-activity ov) (engine-active-activity engine)))
  (layout-strip ov engine)
  (layout-stage ov engine)
  (reconcile-pointer-state ov)
  (setf (ov-signature ov) (scene-signature ov engine)
        (ov-layout-gen ov) (logand (1+ (ov-layout-gen ov)) #x3FFFFFFF)
        (ov-dirty-p ov) t)
  (ov-window-count ov))

(defun relayout (ov engine)
  (overview-compute-layout ov engine (ov-output-x ov) (ov-output-y ov)
                           (ov-output-w ov) (ov-output-h ov)))

;;; ---------------------------------------------------------------------------
;;; 6. Opening, closing and stepping
;;; ---------------------------------------------------------------------------

(defun reset-pointer-state (ov)
  (declare (type overview-state ov))
  (setf (ov-hovered-window-id ov) 0 (ov-hovered-close-p ov) nil
        (ov-hovered-activity ov) nil (ov-hovered-new-p ov) nil
        (ov-press-kind ov) nil (ov-press-activity ov) nil (ov-press-window-id ov) 0
        (ov-dragging-window-id ov) 0 (ov-drag-moved-p ov) nil))

(defun primary-output-rect (engine)
  "The rectangle of the output that carries the panels, as the values X Y W H."
  (let ((output (engine-find-output engine (engine-output-id engine))))
    (if output
        (values (output-entry-x output) (output-entry-y output)
                (output-entry-width output) (output-entry-height output))
        (values 0 0 (engine-output-width engine) (engine-output-height engine)))))

(defun overview-open (ov engine)
  "Open the overview on the primary output of ENGINE, showing the Activity
ENGINE is in, and start the spring that carries every window to its card.
Returns true when it opened, NIL when it was already open. Opening while the
overview springs shut turns it around from where it is.

The window that holds the focus starts out highlighted, so Return goes straight
back to it."
  (declare (type overview-state ov) (type tier1-engine engine))
  (unless (and (ov-active-p ov) (not (ov-closing-p ov)))
    (reset-pointer-state ov)
    (setf (ov-active-p ov) t
          (ov-closing-p ov) nil
          (ov-animating-p ov) t
          (ov-selected-activity ov) (engine-active-activity engine)
          (ov-hovered-window-id ov) (engine-focused-surface-id engine))
    (multiple-value-bind (x y w h) (primary-output-rect engine)
      (overview-compute-layout ov engine x y w h))
    (motion-start :mission-control 0f0 1f0)
    (play-ui-sound :open)
    (engine-mark-dirty engine)
    t))

(defun overview-close (ov &optional engine)
  "Start springing the overview shut. Returns true when that began, NIL when the
overview was closed or closing already. OVERVIEW-STEP finishes the job once the
animation has run out; until then OVERVIEW-VISIBLE-P stays true.

With ENGINE, the cards are first pointed back at the windows of the Activity
ENGINE is in, so they fly home to where those windows now are."
  (declare (type overview-state ov))
  (when (and (ov-active-p ov) (not (ov-closing-p ov)))
    (reset-pointer-state ov)
    (when engine
      (setf (ov-selected-activity ov) (engine-active-activity engine))
      (relayout ov engine)
      (engine-mark-dirty engine))
    (setf (ov-closing-p ov) t
          (ov-animating-p ov) t
          (ov-dirty-p ov) t)
    (motion-start :mission-control 1f0 0f0
                  :profile (if (eq (setting-value :ui-motion-profile) :instant) :instant :snappy)
                  :duration-ms 150)
    (play-ui-sound :close)
    t))

(defun overview-toggle (ov engine)
  "Open the overview when it is closed or closing, close it when it is open.
Returns true when it is now opening."
  (cond ((and (ov-active-p ov) (not (ov-closing-p ov)))
         (overview-close ov engine)
         nil)
        (t (overview-open ov engine))))

(defun reset-render-tracking (ov)
  "Forget the previous rendered frame state so the next render paints in full."
  (declare (type overview-state ov))
  (setf (ov-last-render-valid-p ov) nil
        (ov-last-render-canvas ov) nil
        (ov-last-render-zoom ov) -1f0
        (ov-last-render-motion-shadow-p ov) nil
        (ov-last-render-theme ov) nil
        (ov-last-render-theme-gen ov) -1
        (ov-last-render-w ov) 0
        (ov-last-render-h ov) 0
        (ov-last-render-ox ov) 0
        (ov-last-render-oy ov) 0
        (ov-last-render-activity ov) nil
        (ov-last-render-layout-gen ov) -1
        (ov-last-render-strip-sig ov) 0
        (ov-last-render-hovered-id ov) 0
        (ov-last-render-hovered-close-p ov) nil
        (ov-last-render-focused-id ov) 0
        (ov-last-render-dragged-id ov) 0
        (ov-last-render-emittable-lo ov) 0
        (ov-last-render-emittable-hi ov) 0
        (ov-last-drag-has-p ov) nil
        (ov-last-drag-target ov) nil
        (ov-last-drag-x ov) 0
        (ov-last-drag-y ov) 0
        (ov-last-drag-w ov) 0
        (ov-last-drag-h ov) 0)
  nil)

(defun overview-release-caches (ov)
  "Release any cached offscreen canvases held by OV (such as the cached Activity
strip canvas) and reset incremental render tracking. Safe to call repeatedly."
  (declare (type overview-state ov))
  (when (ov-strip-canvas ov)
    (destroy-rgba-canvas (ov-strip-canvas ov))
    (setf (ov-strip-canvas ov) nil))
  (setf (ov-strip-cache-valid-p ov) nil
        (ov-strip-cache-theme ov) nil
        (ov-strip-cache-theme-gen ov) -1
        (ov-strip-cache-w ov) 0
        (ov-strip-cache-h ov) 0
        (ov-strip-cache-ox ov) 0
        (ov-strip-cache-oy ov) 0
        (ov-strip-cache-selected ov) nil
        (ov-strip-cache-hovered-activity ov) nil
        (ov-strip-cache-hovered-new-p ov) nil
        (ov-strip-cache-drop-target ov) nil
        (ov-strip-cache-activity-count ov) 0
        (ov-strip-cache-sig ov) 0
        (ov-strip-tray-x ov) 0
        (ov-strip-tray-y ov) 0
        (ov-strip-tray-w ov) 0
        (ov-strip-tray-h ov) 0)
  (reset-render-tracking ov)
  ov)

(defun finish-close (ov)
  (declare (type overview-state ov))
  (reset-pointer-state ov)
  (let ((cards (ov-window-cards ov)))
    (dotimes (i (ov-window-count ov))
      (let ((card (svref cards i)))
        (declare (type overview-window-card card))
        (setf (wc-live-p card) nil (wc-entry card) nil (wc-id card) 0))))
  (setf (ov-window-count ov) 0
        (ov-active-p ov) nil
        (ov-closing-p ov) nil
        (ov-animating-p ov) nil
        (ov-dirty-p ov) t)
  (overview-release-caches ov)
  (motion-cancel :mission-control))

(defun overview-step (ov &optional engine now-ms)
  "Advance the overview by one frame and return true when its picture changed.
Call it once per frame; on a closed overview it does nothing and allocates
nothing.

It advances the motion engine to NOW-MS (by default the motion clock), marks the
chrome dirty for as long as the zoom moves, and ends the overview once it has
sprung shut. With ENGINE it also lays the cards out again when a window or an
Activity has come, gone, moved or changed size, and marks ENGINE dirty whenever
it returns true."
  (declare (type overview-state ov))
  (when (ov-active-p ov)
    (if now-ms (motion-step-all now-ms) (motion-step-all))
    (let ((moving (and (motion-active-p :mission-control) t))
          (changed nil))
      (cond ((and (ov-closing-p ov) (not moving))
             (finish-close ov)
             (setf changed t))
            (t
             (when (or moving (ov-animating-p ov))
               (setf (ov-dirty-p ov) t changed t))
             (setf (ov-animating-p ov) moving)
             (when (and engine (not (ov-closing-p ov)) (layout-stale-p ov engine))
               (relayout ov engine)
               (setf changed t))))
      (when (and changed engine) (engine-mark-dirty engine))
      changed)))

;;; ---------------------------------------------------------------------------
;;; 7. Live miniatures
;;; ---------------------------------------------------------------------------

(declaim (inline emit-card))
(defun emit-card (engine card sap off x y w h)
  "Draw the window of CARD into the rectangle X Y W H. A foreign window with a
server-side frame is drawn as its frame texture with the client inside it, both
scaled, exactly as the desktop draws it."
  (declare (type tier1-engine engine) (type overview-window-card card)
           (type sb-sys:system-area-pointer sap) (type (unsigned-byte 32) off)
           (type single-float x y w h))
  (let ((entry (wc-entry card)))
    (declare (type surface-entry entry))
    (if (eq (surface-entry-kind entry) :foreign)
        (let ((frame (surface-entry-chrome-texture-id entry))
              (top (engine-foreign-inset-top engine)))
          (if (and (plusp top) (/= frame +hal-handle-null+)
                   (not (surface-client-decorated-p entry)))
              (let* ((kx (/ w (float (max 1 (wc-ow card)) 1f0)))
                     (ky (/ h (float (max 1 (wc-oh card)) 1f0)))
                     (side (* kx (float (engine-foreign-inset-x engine) 1f0)))
                     (above (* ky (float top 1f0)))
                     (below (* ky (float (+ (engine-foreign-inset-bottom engine)
                                            (surface-entry-extra-bottom-inset entry))
                                         1f0))))
                (frame-buffer-emit-textured-quad sap off frame x y w h)
                (frame-buffer-emit-foreign-surface sap off (surface-entry-id entry)
                                                   (+ x side) (+ y above)
                                                   (max 1f0 (- w (* 2f0 side)))
                                                   (max 1f0 (- h above below))))
              (let* ((ky (/ h (float (max 1 (wc-oh card)) 1f0)))
                     (extra (* ky (float (surface-entry-extra-bottom-inset entry) 1f0))))
                (frame-buffer-emit-foreign-surface sap off (surface-entry-id entry)
                                                   x y w (max 1f0 (- h extra))))))
        (frame-buffer-emit-textured-quad sap off (surface-entry-texture-id entry) x y w h))))

(defun overview-emit-live-thumbnails (ov engine fbuf-sap off-ops)
  "Write one live quad per window card into the frame packet at FBUF-SAP, whose
draw operations start OFF-OPS bytes in, and return the number of cards drawn.
Allocates nothing.

Each quad lies on the straight line from the window's desktop rectangle to its
miniature, at the present zoom and on whole pixels: a foreign-surface operation
for a client window, a textured quad for a native one. Cards whose window has
closed, and native windows without a texture, are skipped. A card being dragged
is drawn last, smaller and under the pointer.

Call it after the quad that shows the chrome. On a closed overview it writes
nothing."
  (declare (type overview-state ov) (type tier1-engine engine)
           (type sb-sys:system-area-pointer fbuf-sap) (type (unsigned-byte 32) off-ops))
  (let ((emitted 0))
    (declare (type fixnum emitted))
    (when (ov-active-p ov)
      (let ((zoom (overview-zoom))
            (cards (ov-window-cards ov))
            (drag-id (if (ov-drag-moved-p ov) (ov-dragging-window-id ov) 0))
            (dragged nil))
        (declare (type single-float zoom) (type (unsigned-byte 64) drag-id))
        (dotimes (i (ov-window-count ov))
          (let ((card (svref cards i)))
            (declare (type overview-window-card card))
            (when (card-emittable-p card)
              (if (and (/= drag-id 0) (= drag-id (wc-id card)))
                  (setf dragged card)
                  (multiple-value-bind (x y w h) (card-rect-at card zoom)
                    (emit-card engine card fbuf-sap off-ops x y w h)
                    (incf emitted))))))
        (when dragged
          (let ((card dragged))
            (declare (type overview-window-card card))
            (multiple-value-bind (x y w h) (drag-rect ov card)
              (emit-card engine card fbuf-sap off-ops
                         (float x 1f0) (float y 1f0) (float w 1f0) (float h 1f0))
              (incf emitted))))))
    emitted))

;;; ---------------------------------------------------------------------------
;;; 8. Chrome
;;; ---------------------------------------------------------------------------

(defun dragged-card (ov)
  "The card being dragged, once the drag has really begun, or NIL."
  (declare (type overview-state ov))
  (when (and (ov-drag-moved-p ov) (/= 0 (ov-dragging-window-id ov)))
    (let ((index (window-index-of ov (ov-dragging-window-id ov))))
      (unless (minusp index) (svref (ov-window-cards ov) index)))))

(defun drop-target (ov)
  "Where a release would put the dragged window: the keyword of an Activity
other than the one on the stage, the symbol NEW-CARD for the New card, or NIL."
  (declare (type overview-state ov))
  (cond ((ov-hovered-new-p ov) 'new-card)
        ((and (ov-hovered-activity ov)
              (not (eq (ov-hovered-activity ov) (ov-selected-activity ov))))
         (ov-hovered-activity ov))))

(declaim (inline overview-tray-muted-fg overview-reticle-warn-fg))

(defun overview-tray-muted-fg (theme)
  "Contrast-safe muted label color for text drawn over Overview's dark +TRAY-BASE+ pill across all themes."
  (if (theme-well-light-p theme)
      #xC6CFDFFF
      (theme-semantic-fg theme :muted :surface :well)))

(defun overview-reticle-warn-fg (theme)
  "Contrast-safe highlight reticle color over Overview's dark scrim across all themes."
  (if (theme-well-light-p theme)
      #xF2BE74FF
      (theme-semantic-fg theme :warn :surface :well)))

(defun render-close-button (canvas x y w h ramp hot-p theme)
  (let* ((base (if hot-p (theme-semantic-fg theme :err :surface :well) (bevel-ramp-base ramp)))
         (ink (if hot-p (auto-contrast-fg base) (bevel-ramp-fg ramp))))
    (theme-paint-bevel canvas x y w h base (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                       :bevel 1 :sheen-p (not hot-p))
    ;; A cross of two diagonals, two pixels thick.
    (let ((span (- (min w h) 8)))
      (dotimes (k (max 0 span))
        (canvas-fill-rect canvas (+ x 4 k) (+ y 4 k) 2 1 ink)
        (canvas-fill-rect canvas (+ x 4 (- span 1 k)) (+ y 4 k) 2 1 ink)))))

(defun render-empty-hint (ov canvas theme dx dy)
  (let* ((text *empty-hint*)
         (text-w (measure-text text :font :ui))
         (w (+ text-w 36)) (h 34)
         (x (+ dx (ov-stage-x ov) (floor (- (ov-stage-w ov) w) 2)))
         (y (+ dy (ov-stage-y ov) (floor (- (ov-stage-h ov) h) 2))))
    (theme-paint-bevel canvas x y w h +tray-base+ +tray-hi+ +tray-lo+
                       :bevel 1 :sunken-p t)
    (canvas-draw-text canvas text (+ x 18) (+ y 10) (overview-tray-muted-fg theme) :font :ui)))

(declaim (inline card-padded-bounds rects-intersect-p compute-emittable-masks record-render-state))

(defun card-padded-bounds (card zoom off-x off-y)
  "Padded canvas bounding box of CARD at ZOOM including frame, reticle (-4..+4)
and full drop shadow (+7 right, +8 bottom), as (VALUES X0 Y0 X1 Y1)."
  (declare (type overview-window-card card) (type single-float zoom)
           (type fixnum off-x off-y))
  (multiple-value-bind (x y w h) (card-pixels-at card zoom)
    (multiple-value-bind (fx fy fw fh) (frame-of (+ x off-x) (+ y off-y) w h)
      (values (- fx 4) (- fy 4) (+ fx fw 7) (+ fy fh 8)))))

(defun rects-intersect-p (ax0 ay0 ax1 ay1 bx0 by0 bx1 by1)
  "True when two half-open rectangles [AX0,AX1)x[AY0,AY1) and [BX0,BX1)x[BY0,BY1) overlap."
  (declare (type fixnum ax0 ay0 ax1 ay1 bx0 by0 bx1 by1))
  (and (< ax0 bx1) (< bx0 ax1) (< ay0 by1) (< by0 ay1)))

(defun render-card-motion-shadow (canvas fx fy fw fh shown)
  "Fast two-strip L-shaped drop shadow used while cards are actively zooming (< 0.99)."
  (declare (type rgba-canvas canvas) (type fixnum fx fy fw fh)
           (type single-float shown))
  (when (and (plusp fw) (plusp fh) (> shown 0f0))
    (let* ((alpha (min #xE8 (+ (px (* +scrim-alpha+ shown)) (px (* 48f0 shown)))))
           (rgba (logior #x02040800 (logand alpha #xFF)))
           (right-h (- fh 4)))
      (declare (type fixnum alpha right-h) (type (unsigned-byte 32) rgba))
      (when (plusp right-h)
        (canvas-fill-rect canvas (+ fx fw) (+ fy 4) 4 right-h rgba))
      (canvas-fill-rect canvas (+ fx 4) (+ fy fh) fw 4 rgba))))

(defun render-stage (ov engine canvas theme chrome active zoom off-x off-y
                     &optional clip-x0 clip-y0 clip-x1 clip-y1)
  "The frames of the window cards, each with a hole where its miniature goes.
When CLIP-X0..CLIP-Y1 are supplied, cards whose padded bounds do not intersect
that half-open rectangle are skipped."
  (declare (type overview-state ov) (type single-float zoom) (type fixnum off-x off-y))
  (let ((cards (ov-window-cards ov))
        (furnished (> zoom +furnish-zoom+))
        (motion-shadow-p (< zoom 0.99f0))
        (shown (max 0f0 (min 1f0 zoom)))
        (jewel (theme-jewel-color (ov-selected-activity ov) theme))
        (dragged (dragged-card ov))
        (focused-id (if engine (engine-focused-surface-id engine) 0))
        (hovered-id (ov-hovered-window-id ov)))
    (declare (type single-float shown)
             (type (unsigned-byte 64) focused-id hovered-id))
    (when (and furnished (zerop (ov-window-count ov)))
      (when (or (null clip-x0)
                (rects-intersect-p (+ off-x (ov-stage-x ov)) (+ off-y (ov-stage-y ov))
                                   (+ off-x (ov-stage-x ov) (ov-stage-w ov))
                                   (+ off-y (ov-stage-y ov) (ov-stage-h ov))
                                   clip-x0 clip-y0 clip-x1 clip-y1))
        (render-empty-hint ov canvas theme off-x off-y)))
    (dotimes (i (ov-window-count ov))
      (let* ((card (the overview-window-card (svref cards i)))
             (cid (wc-id card)))
        (declare (type (unsigned-byte 64) cid))
        (multiple-value-bind (x y w h) (card-pixels-at card zoom)
          (let ((x (+ x off-x)) (y (+ y off-y)))
            (declare (type fixnum x y w h))
            (multiple-value-bind (fx fy fw fh) (frame-of x y w h)
              (declare (type fixnum fx fy fw fh))
              (when (or (null clip-x0)
                        (rects-intersect-p (- fx 4) (- fy 4) (+ fx fw 7) (+ fy fh 8)
                                           clip-x0 clip-y0 clip-x1 clip-y1))
                (let* ((hovered (and (/= 0 cid) (= cid hovered-id)))
                       (focused (and engine (= cid focused-id)))
                       (ramp (if hovered active chrome)))
                  (if motion-shadow-p
                      (render-card-motion-shadow canvas fx fy fw fh shown)
                      (canvas-fill-drop-shadow canvas fx fy fw fh))
                  (theme-paint-bevel canvas fx fy fw fh (bevel-ramp-base ramp)
                                     (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                                     :bevel 2 :accent-top-rgba (and focused jewel))
                  ;; The miniature shows through a hole. A card with nothing to show,
                  ;; or one whose miniature is travelling with the pointer, keeps a
                  ;; dark well instead.
                  (canvas-fill-rect canvas x y w h
                                    (if (and (card-emittable-p card) (not (eq card dragged)))
                                        0
                                        +well-rgba+))
                  (when furnished
                    (let ((close (wc-cw card)))
                      (when (>= w (+ (wc-label-w card) close 12))
                        (canvas-draw-text canvas (wc-label card) (+ x 4) (+ fy 6)
                                          (bevel-ramp-fg ramp) :font :ui-small))
                      (when (>= close 12)
                        (render-close-button canvas (- (+ x w) close) (+ fy 3) close (wc-ch card)
                                             chrome (and hovered (ov-hovered-close-p ov)) theme))))
                  (when hovered
                    (canvas-draw-corner-reticle canvas (- fx 4) (- fy 4) (+ fw 8) (+ fh 8)
                                                (overview-reticle-warn-fg theme) :arm 10 :thickness 2)))))))))))

(defun render-strip (ov canvas theme chrome active dx dy)
  "The tray along the top with a card per Activity and the New card."
  (declare (type overview-state ov) (type fixnum dx dy))
  (let* ((cards (ov-activity-cards ov))
         (n (ov-activity-count ov))
         (first (svref cards 0))
         (new (svref cards n))
         (target (and (dragged-card ov) (drop-target ov)))
         (warn (overview-reticle-warn-fg theme)))
    (declare (type overview-activity-card first new))
    (theme-paint-bevel canvas (+ dx (ac-x first) -10) (+ dy (ac-y first) -7)
                       (+ (- (+ (ac-x new) (ac-w new)) (ac-x first)) 20)
                       (+ (ac-h first) 14)
                       +tray-base+ +tray-hi+ +tray-lo+ :bevel 1 :sunken-p t)
    (dotimes (i n)
      (let* ((card (svref cards i))
             (activity (ac-activity card))
             (x (+ dx (ac-x card))) (y (+ dy (ac-y card))) (w (ac-w card)) (h (ac-h card))
             (selected (eq activity (ov-selected-activity ov)))
             (ramp (if selected active chrome))
             (jewel (theme-jewel-color activity theme)))
        (declare (type overview-activity-card card))
        (theme-paint-bevel canvas x y w h (bevel-ramp-base ramp)
                           (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :bevel 2)
        (canvas-fill-rect canvas (+ x 1) (+ y 1) (- w 2) (min 3 (max 0 (- h 2))) jewel)
        (multiple-value-bind (wx wy ww wh) (activity-well x y w h)
          (when (and (> ww 6) (> wh 6))
            (theme-paint-bevel canvas wx wy ww wh +well-rgba+
                               (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                               :bevel 1 :sunken-p t :hairline-p nil :sheen-p nil)))
        (dotimes (k (ac-preview-count card))
          (multiple-value-bind (bx by bw bh) (overview-activity-card-preview card k)
            (canvas-fill-rect canvas (+ dx bx) (+ dy by) bw bh jewel)
            (when (and (> bw 2) (> bh 2))
              (canvas-fill-rect canvas (+ dx bx 1) (+ dy by 1) (- bw 2) (- bh 2) +preview-rgba+))))
        (when (plusp (length (ac-label card)))
          (canvas-draw-text canvas (ac-label card)
                            (+ x (max 4 (floor (- w (ac-label-w card)) 2))) (+ y h -18)
                            (bevel-ramp-fg ramp) :font :ui-small))
        (cond ((eq activity target)
               (canvas-draw-corner-reticle canvas (- x 4) (- y 4) (+ w 8) (+ h 8) jewel
                                           :arm 12 :thickness 3))
              (selected
               (canvas-draw-corner-reticle canvas (- x 3) (- y 3) (+ w 6) (+ h 6) warn
                                           :arm 8 :thickness 2))
              ((eq activity (ov-hovered-activity ov))
               (canvas-draw-corner-reticle canvas (- x 3) (- y 3) (+ w 6) (+ h 6) warn
                                           :arm 5 :thickness 1)))))
    (let* ((x (+ dx (ac-x new))) (y (+ dy (ac-y new))) (w (ac-w new)) (h (ac-h new))
           (hot (ov-hovered-new-p ov))
           (ramp (if hot active chrome))
           (ink (bevel-ramp-fg ramp))
           (cx (+ x (floor w 2)))
           (cy (+ y (floor (max 0 (- h 20)) 2)))
           (arm (max 3 (min 12 (floor (min w h) 5)))))
      (theme-paint-bevel canvas x y w h (bevel-ramp-base ramp)
                         (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :bevel 2)
      (canvas-fill-rect canvas (- cx arm) (- cy 1) (* 2 arm) 3 ink)
      (canvas-fill-rect canvas (- cx 1) (- cy arm) 3 (* 2 arm) ink)
      (when (plusp (length (ac-label new)))
        (canvas-draw-text canvas (ac-label new)
                          (+ x (max 4 (floor (- w (ac-label-w new)) 2))) (+ y h -18)
                          ink :font :ui-small))
      (when hot
        (canvas-draw-corner-reticle canvas (- x 4) (- y 4) (+ w 8) (+ h 8) warn
                                    :arm (if (eq target 'new-card) 12 5)
                                    :thickness (if (eq target 'new-card) 3 1))))))

(defun strip-tray-rect (ov off-x off-y)
  "Bounding box of the opaque strip tray in canvas coordinates as (VALUES X Y W H)."
  (declare (type overview-state ov) (type fixnum off-x off-y))
  (let* ((cards (ov-activity-cards ov))
         (n (ov-activity-count ov))
         (first (the overview-activity-card (svref cards 0)))
         (new (the overview-activity-card (svref cards n))))
    (values (+ off-x (ac-x first) -10)
            (+ off-y (ac-y first) -7)
            (+ (- (+ (ac-x new) (ac-w new)) (ac-x first)) 20)
            (+ (ac-h first) 14))))

(defun strip-signature (ov strip-w strip-h theme-gen target)
  "Lightweight 0-B cache signature of everything the Activity strip renders."
  (declare (type overview-state ov) (type fixnum strip-w strip-h theme-gen)
           (type symbol target))
  (let ((sig (logand #xFFFF (sxhash (ov-selected-activity ov))))
        (cards (ov-activity-cards ov))
        (n (ov-activity-count ov))
        (ox (ov-output-x ov))
        (oy (ov-output-y ov)))
    (declare (type (unsigned-byte 48) sig)
             (type simple-vector cards)
             (type fixnum n ox oy))
    (macrolet ((mix (term)
                 `(setf sig (logand #xFFFFFFFFFFFF
                                    (+ (* (logand sig #xFFFFFFFFFF) 33)
                                       (logand (the fixnum ,term) #xFFFFFFFF))))))
      (mix strip-w)
      (mix strip-h)
      (mix theme-gen)
      (mix (sxhash (ov-hovered-activity ov)))
      (mix (if (ov-hovered-new-p ov) 1 0))
      (mix (sxhash target))
      (mix n)
      (dotimes (i (1+ n))
        (let* ((card (the overview-activity-card (svref cards i)))
               (pcount (ac-preview-count card))
               (previews (ac-previews card)))
          (declare (type fixnum pcount) (type (simple-array fixnum (*)) previews))
          (mix (sxhash (ac-activity card)))
          (mix (if (ac-new-p card) 1 0))
          (mix (ac-window-count card))
          (mix (- (ac-x card) ox))
          (mix (- (ac-y card) oy))
          (mix (ac-w card))
          (mix (ac-h card))
          (mix (ac-label-w card))
          (mix pcount)
          (dotimes (k pcount)
            (let ((at (* 4 k)))
              (declare (type fixnum at))
              (mix (- (aref previews at) ox))
              (mix (- (aref previews (+ at 1)) oy))
              (mix (aref previews (+ at 2)))
              (mix (aref previews (+ at 3))))))))
    sig))

(defun ensure-strip-cache (ov canvas theme chrome active theme-gen)
  "Ensure OV's offscreen strip canvas is up to date.
Returns (VALUES STRIP-CANVAS SIGNATURE REBUILT-P)."
  (declare (type overview-state ov) (type rgba-canvas canvas) (type fixnum theme-gen))
  (let* ((sw (the fixnum (canvas-width canvas)))
         (sh +strip-h+)
         (scale-fp (canvas-scale-fp canvas))
         (ox (ov-output-x ov))
         (oy (ov-output-y ov))
         (target (and (dragged-card ov) (drop-target ov)))
         (sig (strip-signature ov sw sh theme-gen target))
         (cached (ov-strip-canvas ov))
         (hit (and (ov-strip-cache-valid-p ov)
                   cached
                   (= scale-fp (canvas-scale-fp cached))
                   (= sw (ov-strip-cache-w ov))
                   (= sh (ov-strip-cache-h ov))
                   (= ox (ov-strip-cache-ox ov))
                   (= oy (ov-strip-cache-oy ov))
                   (eq theme (ov-strip-cache-theme ov))
                   (= theme-gen (ov-strip-cache-theme-gen ov))
                   (eq (ov-selected-activity ov) (ov-strip-cache-selected ov))
                   (eq (ov-hovered-activity ov) (ov-strip-cache-hovered-activity ov))
                   (eq (ov-hovered-new-p ov) (ov-strip-cache-hovered-new-p ov))
                   (eq target (ov-strip-cache-drop-target ov))
                   (= (ov-activity-count ov) (ov-strip-cache-activity-count ov))
                   (= sig (ov-strip-cache-sig ov)))))
    (when hit
      (return-from ensure-strip-cache (values cached sig nil)))
    (unless (and cached
                 (= (canvas-width cached) sw)
                 (= (canvas-height cached) sh)
                 (= (canvas-scale-fp cached) scale-fp))
      (when cached (destroy-rgba-canvas cached))
      (setf cached (make-rgba-canvas sw sh :scale-fp scale-fp)
            (ov-strip-canvas ov) cached))
    (canvas-clear cached 0)
    (let ((off-x (- ox))
          (off-y (- oy)))
      (declare (type fixnum off-x off-y))
      (render-strip ov cached theme chrome active off-x off-y)
      (multiple-value-bind (tx ty tw th) (strip-tray-rect ov off-x off-y)
        (setf (ov-strip-tray-x ov) tx
              (ov-strip-tray-y ov) ty
              (ov-strip-tray-w ov) tw
              (ov-strip-tray-h ov) th)))
    (setf (ov-strip-cache-valid-p ov) t
          (ov-strip-cache-theme ov) theme
          (ov-strip-cache-theme-gen ov) theme-gen
          (ov-strip-cache-w ov) sw
          (ov-strip-cache-h ov) sh
          (ov-strip-cache-ox ov) ox
          (ov-strip-cache-oy ov) oy
          (ov-strip-cache-selected ov) (ov-selected-activity ov)
          (ov-strip-cache-hovered-activity ov) (ov-hovered-activity ov)
          (ov-strip-cache-hovered-new-p ov) (ov-hovered-new-p ov)
          (ov-strip-cache-drop-target ov) target
          (ov-strip-cache-activity-count ov) (ov-activity-count ov)
          (ov-strip-cache-sig ov) sig)
    (incf (ov-strip-render-count ov))
    (values cached sig t)))

(defun blit-strip-canvas (ov strip-canvas dst-canvas strip-y)
  "Blit the opaque cached Activity strip tray from STRIP-CANVAS onto DST-CANVAS
at vertical offset STRIP-Y using fast physical-pixel row copies, honoring DST-CANVAS's
active clip and HiDPI scale, and clipping cleanly when STRIP-Y < 0."
  (declare (type overview-state ov)
           (type rgba-canvas strip-canvas dst-canvas)
           (type fixnum strip-y)
           (optimize (speed 3) (safety 0)))
  (multiple-value-bind (clip-l clip-t clip-r clip-b)
      (generix.canvas::%physical-clip-bounds dst-canvas)
    (declare (type fixnum clip-l clip-t clip-r clip-b))
    (let* ((scale-fp (canvas-scale-fp dst-canvas))
           (sw (the fixnum (canvas-pixel-width strip-canvas)))
           (sh (the fixnum (canvas-pixel-height strip-canvas)))
           (dw (the fixnum (canvas-pixel-width dst-canvas)))
           (dh (the fixnum (canvas-pixel-height dst-canvas)))
           (p-strip-y (canvas-scale-px strip-y scale-fp))
           (cl (max 0 clip-l))
           (ct (max 0 clip-t))
           (cr (min dw clip-r))
           (cb (min dh clip-b))
           (sx0 (max 0 (canvas-scale-px (ov-strip-tray-x ov) scale-fp)))
           (sy0 (max 0 (canvas-scale-px (ov-strip-tray-y ov) scale-fp)))
           (sx1 (min sw (canvas-scale-px (the fixnum (+ (ov-strip-tray-x ov) (ov-strip-tray-w ov))) scale-fp)))
           (sy1 (min sh (canvas-scale-px (the fixnum (+ (ov-strip-tray-y ov) (ov-strip-tray-h ov))) scale-fp)))
           (x0 (max sx0 cl))
           (x1 (min sx1 cr))
           (y0 (max sy0 (the fixnum (- ct p-strip-y))))
           (y1 (min sy1 (the fixnum (- cb p-strip-y)))))
      (declare (type (unsigned-byte 32) scale-fp)
               (type fixnum sw sh dw dh p-strip-y cl ct cr cb sx0 sy0 sx1 sy1 x0 x1 y0 y1))
      (when (and (< x0 x1) (< y0 y1))
        (let* ((src-sap (canvas-sap strip-canvas))
               (dst-sap (canvas-sap dst-canvas))
               (row-bytes (the fixnum (ash (the fixnum (- x1 x0)) 2)))
               (src-stride (the fixnum (canvas-stride strip-canvas)))
               (dst-stride (the fixnum (canvas-stride dst-canvas)))
               (src-off (the fixnum (+ (the fixnum (* y0 src-stride)) (the fixnum (ash x0 2)))))
               (dst-off (the fixnum (+ (the fixnum (* (the fixnum (+ y0 p-strip-y)) dst-stride)) (the fixnum (ash x0 2)))))
               (rows (the fixnum (- y1 y0))))
          (declare (type sb-sys:system-area-pointer src-sap dst-sap)
                   (type fixnum row-bytes src-stride dst-stride src-off dst-off rows))
          (dotimes (r rows)
            (declare (ignorable r))
            (sb-kernel:system-area-ub8-copy src-sap src-off dst-sap dst-off row-bytes)
            (incf src-off src-stride)
            (incf dst-off dst-stride)))))))

(defun drag-badge-text (ov card)
  "The text shown in the badge under the dragged CARD."
  (declare (type overview-state ov) (type overview-window-card card))
  (let ((target (drop-target ov)))
    (cond ((eq target 'new-card) "Move to a new Activity")
          (target (format nil "Move to ~:(~A~)" target))
          (t (wc-label card)))))

(defun drag-overlay-bounds (ov card off-x off-y)
  "Padded canvas bounding box of the drag outline, drop shadow and badge for CARD
as (VALUES X Y W H)."
  (declare (type overview-state ov) (type overview-window-card card)
           (type fixnum off-x off-y))
  (multiple-value-bind (x y w h) (drag-rect ov card)
    (let* ((x (+ x off-x))
           (y (+ y off-y))
           (text (drag-badge-text ov card))
           (has-text (plusp (length text)))
           (text-w (if has-text (measure-text text :font :ui-small) 0))
           (x0 (- x 4))
           (y0 (- y 3))
           (x1 (max (+ x w 10) (if has-text (+ x text-w 14) (+ x w 10))))
           (y1 (if has-text (+ y h 28) (+ y h 11))))
      (declare (type fixnum x y w h text-w x0 y0 x1 y1))
      (values x0 y0 (- x1 x0) (- y1 y0)))))

(defun render-drag (ov canvas theme dx dy)
  "The outline that travels with a dragged miniature, and the badge below it
that says where a release would put the window."
  (declare (type overview-state ov) (type fixnum dx dy))
  (let ((card (dragged-card ov)))
    (when card
      (multiple-value-bind (x y w h) (drag-rect ov card)
        (let* ((x (+ x dx)) (y (+ y dy))
               (target (drop-target ov))
               (jewel (theme-jewel-color (if (keywordp target) target (ov-selected-activity ov))
                                         theme))
               (text (drag-badge-text ov card))
               (text-w (measure-text text :font :ui-small)))
          (canvas-fill-drop-shadow canvas (- x 3) (- y 3) (+ w 6) (+ h 6))
          (canvas-stroke-rect canvas (- x 3) (- y 3) (+ w 6) (+ h 6) 1 (theme-hairline theme))
          (canvas-stroke-rect canvas (- x 2) (- y 2) (+ w 4) (+ h 4) 2 jewel)
          (canvas-fill-rect canvas x y w h (if (card-emittable-p card) 0 +well-rgba+))
          (when (plusp (length text))
            ;; Below the miniature, where it never hides the card it would drop on.
            (theme-paint-bevel canvas (- x 3) (+ y h 6) (+ text-w 14) 19 jewel
                               (adjust-rgba-luma jewel 0.3) (adjust-rgba-luma jewel -0.4)
                               :bevel 1)
            (canvas-draw-text canvas text (+ x 4) (+ y h 9) (auto-contrast-fg jewel)
                              :font :ui-small)))))))

(defun compute-emittable-masks (ov)
  "Bitmasks (VALUES LO HI) of CARD-EMITTABLE-P for window cards 0..31 and 32..63 (0 B GC)."
  (declare (type overview-state ov))
  (let ((cards (ov-window-cards ov))
        (n (ov-window-count ov))
        (lo 0)
        (hi 0))
    (declare (type simple-vector cards) (type fixnum n lo hi))
    (dotimes (i n)
      (when (card-emittable-p (the overview-window-card (svref cards i)))
        (if (< i 32)
            (setf lo (logior lo (the fixnum (ash 1 i))))
            (setf hi (logior hi (the fixnum (ash 1 (- i 32))))))))
    (values lo hi)))

(defun record-render-state (ov canvas zoom motion-shadow-p theme tgen ow oh
                            strip-sig hovered-id hovered-close-p focused-id
                            dragged-id emit-lo emit-hi
                            drag-has-p drag-target drag-x drag-y drag-w drag-h)
  (declare (type overview-state ov) (type single-float zoom)
           (type fixnum tgen ow oh emit-lo emit-hi drag-x drag-y drag-w drag-h)
           (type (unsigned-byte 48) strip-sig)
           (type (unsigned-byte 64) hovered-id focused-id dragged-id))
  (setf (ov-last-render-valid-p ov) t
        (ov-last-render-canvas ov) canvas
        (ov-last-render-zoom ov) zoom
        (ov-last-render-motion-shadow-p ov) motion-shadow-p
        (ov-last-render-theme ov) theme
        (ov-last-render-theme-gen ov) tgen
        (ov-last-render-w ov) ow
        (ov-last-render-h ov) oh
        (ov-last-render-ox ov) (ov-output-x ov)
        (ov-last-render-oy ov) (ov-output-y ov)
        (ov-last-render-activity ov) (ov-selected-activity ov)
        (ov-last-render-layout-gen ov) (ov-layout-gen ov)
        (ov-last-render-strip-sig ov) strip-sig
        (ov-last-render-hovered-id ov) hovered-id
        (ov-last-render-hovered-close-p ov) hovered-close-p
        (ov-last-render-focused-id ov) focused-id
        (ov-last-render-dragged-id ov) dragged-id
        (ov-last-render-emittable-lo ov) emit-lo
        (ov-last-render-emittable-hi ov) emit-hi
        (ov-last-drag-has-p ov) drag-has-p
        (ov-last-drag-target ov) drag-target
        (ov-last-drag-x ov) drag-x
        (ov-last-drag-y ov) drag-y
        (ov-last-drag-w ov) drag-w
        (ov-last-drag-h ov) drag-h)
  nil)

(defun overview-render-chrome (ov engine canvas &optional theme)
  "Paint everything of the overview that is not a live window into CANVAS and
clear OVERVIEW-DIRTY-P. Returns (VALUES CANVAS DX DY DW DH):

  - Full-canvas repaint (open/close, zoom/size/theme/activity/layout change, or
    dirty region >= 60% of canvas area): (VALUES CANVAS NIL NIL NIL NIL).
  - Settled partial repaint (hover, focus, strip hover or drag update covering
    < 60% of canvas area): (VALUES CANVAS DX DY DW DH) with the exact clamped
    dirty rectangle in canvas coordinates.
  - Settled frame with no visual changes: (VALUES CANVAS 0 0 0 0).

CANVAS covers the output the overview was laid out on, pixel for pixel. THEME
defaults to the active theme. The picture, back to front:

  a dark translucent scrim over the whole output, fading in with the zoom;
  a frame for every window card at its present place between desktop and
  stage, with a lightweight motion shadow while zooming (< 0.99) and a full
  drop shadow once settled, a transparent hole for the miniature and, once the
  card has shrunk, its title and a close button in the header;
  a corner reticle on the highlighted card, and an accent on the card of the
  window that holds the focus;
  the strip (cached in an offscreen canvas and blitted at the spring offset):
  a machined tray, a card per Activity with its jewel colour along the top,
  small boxes for its windows, its name and window count, a reticle on the
  selected card, and the New card;
  during a drag, an outline around the travelling miniature, a badge naming the
  Activity a release would move it to, and a reticle on that Activity;
  a quiet hint in the middle of the stage when the Activity has no windows.

On a closed overview cached offscreen canvases are released and CANVAS is
cleared to transparent."
  (declare (type overview-state ov) (type rgba-canvas canvas))
  (unless (ov-active-p ov)
    (overview-release-caches ov)
    (canvas-clear canvas 0)
    (setf (ov-dirty-p ov) nil)
    (return-from overview-render-chrome (values canvas nil nil nil nil)))
  (let* ((theme (or theme (active-theme)))
         (tgen (the fixnum (theme-generation)))
         (chrome (theme-chrome-ramp theme))
         (active (theme-active-ramp theme))
         (zoom (overview-zoom))
         (shown (max 0f0 (min 1f0 zoom)))
         (motion-shadow-p (< zoom 0.99f0))
         (ow (the fixnum (canvas-width canvas)))
         (oh (the fixnum (canvas-height canvas)))
         (off-x (- (ov-output-x ov)))
         (off-y (- (ov-output-y ov)))
         (strip-y (px (snap (* (- zoom 1f0) +strip-h+))))
         (scrim-rgba (logior +scrim-rgb+ (px (* +scrim-alpha+ shown))))
         (hovered-id (ov-hovered-window-id ov))
         (hovered-close-p (ov-hovered-close-p ov))
         (focused-id (if engine (engine-focused-surface-id engine) 0))
         (dragged (dragged-card ov))
         (dragged-id (if dragged (wc-id dragged) 0))
         (drag-target (and dragged (drop-target ov))))
    (declare (type fixnum tgen ow oh off-x off-y strip-y)
             (type single-float zoom shown)
             (type (unsigned-byte 32) scrim-rgba)
             (type (unsigned-byte 64) hovered-id focused-id dragged-id))
    (multiple-value-bind (emit-lo emit-hi) (compute-emittable-masks ov)
      (declare (type fixnum emit-lo emit-hi))
      (multiple-value-bind (strip-canvas strip-sig strip-rebuilt-p)
          (ensure-strip-cache ov canvas theme chrome active tgen)
        (declare (type (unsigned-byte 48) strip-sig))
        (let ((drag-has-p (not (null dragged)))
              (cur-dx 0) (cur-dy 0) (cur-dw 0) (cur-dh 0))
          (declare (type fixnum cur-dx cur-dy cur-dw cur-dh))
          (when dragged
            (multiple-value-bind (bx by bw bh) (drag-overlay-bounds ov dragged off-x off-y)
              (setf cur-dx bx cur-dy by cur-dw bw cur-dh bh)))
          (let* ((settled-p (and (ov-last-render-valid-p ov)
                                 (eq canvas (ov-last-render-canvas ov))
                                 (not motion-shadow-p)
                                 (not (ov-last-render-motion-shadow-p ov))
                                 (= zoom (ov-last-render-zoom ov))
                                 (= ow (ov-last-render-w ov))
                                 (= oh (ov-last-render-h ov))
                                 (= (ov-output-x ov) (ov-last-render-ox ov))
                                 (= (ov-output-y ov) (ov-last-render-oy ov))
                                 (eq theme (ov-last-render-theme ov))
                                 (= tgen (ov-last-render-theme-gen ov))
                                 (eq (ov-selected-activity ov) (ov-last-render-activity ov))
                                 (= (ov-layout-gen ov) (ov-last-render-layout-gen ov))
                                 (= emit-lo (ov-last-render-emittable-lo ov))
                                 (= emit-hi (ov-last-render-emittable-hi ov))))
                 (strip-changed-p (or strip-rebuilt-p
                                      (/= strip-sig (ov-last-render-strip-sig ov)))))
            (when settled-p
              (let ((has-dirty nil)
                    (ux0 0) (uy0 0) (ux1 0) (uy1 0))
                (declare (type fixnum ux0 uy0 ux1 uy1))
                (flet ((add-rect (x0 y0 x1 y1)
                         (declare (type fixnum x0 y0 x1 y1))
                         (when (and (< x0 x1) (< y0 y1))
                           (if has-dirty
                               (setf ux0 (min ux0 x0) uy0 (min uy0 y0)
                                     ux1 (max ux1 x1) uy1 (max uy1 y1))
                               (setf ux0 x0 uy0 y0 ux1 x1 uy1 y1
                                     has-dirty t))))
                       (add-card-id (id)
                         (declare (type (unsigned-byte 64) id))
                         (when (/= id 0)
                           (let ((idx (window-index-of ov id)))
                             (unless (minusp idx)
                               (multiple-value-bind (cx0 cy0 cx1 cy1)
                                   (card-padded-bounds
                                    (the overview-window-card (svref (ov-window-cards ov) idx))
                                    zoom off-x off-y)
                                 (when (and (< cx0 cx1) (< cy0 cy1))
                                   (if has-dirty
                                       (setf ux0 (min ux0 cx0) uy0 (min uy0 cy0)
                                             ux1 (max ux1 cx1) uy1 (max uy1 cy1))
                                       (setf ux0 cx0 uy0 cy0 ux1 cx1 uy1 cy1
                                             has-dirty t)))))))))
                  (declare (inline add-rect add-card-id))
                  ;; 1. Hover or close-button highlight change.
                  (when (or (/= hovered-id (ov-last-render-hovered-id ov))
                            (not (eq hovered-close-p (ov-last-render-hovered-close-p ov))))
                    (add-card-id (ov-last-render-hovered-id ov))
                    (add-card-id hovered-id))
                  ;; 2. Focused window accent change.
                  (when (/= focused-id (ov-last-render-focused-id ov))
                    (add-card-id (ov-last-render-focused-id ov))
                    (add-card-id focused-id))
                  ;; 3. Dragged card hole <-> dark-well transition on stage.
                  (when (/= dragged-id (ov-last-render-dragged-id ov))
                    (add-card-id (ov-last-render-dragged-id ov))
                    (add-card-id dragged-id))
                  ;; 4. Drag overlay + badge motion or start/stop.
                  (let ((prev-drag-has-p (ov-last-drag-has-p ov)))
                    (when (or (not (eq drag-has-p prev-drag-has-p))
                              (and drag-has-p
                                   (or (/= dragged-id (ov-last-render-dragged-id ov))
                                       (/= cur-dx (ov-last-drag-x ov))
                                       (/= cur-dy (ov-last-drag-y ov))
                                       (/= cur-dw (ov-last-drag-w ov))
                                       (/= cur-dh (ov-last-drag-h ov))
                                       (not (eq drag-target (ov-last-drag-target ov))))))
                      (when prev-drag-has-p
                        (add-rect (ov-last-drag-x ov) (ov-last-drag-y ov)
                                  (+ (ov-last-drag-x ov) (ov-last-drag-w ov))
                                  (+ (ov-last-drag-y ov) (ov-last-drag-h ov))))
                      (when drag-has-p
                        (add-rect cur-dx cur-dy (+ cur-dx cur-dw) (+ cur-dy cur-dh)))))
                  ;; 5. Strip cache change (hover / drop target).
                  (when strip-changed-p
                    (let ((tx (ov-strip-tray-x ov))
                          (ty (+ (ov-strip-tray-y ov) strip-y))
                          (tw (ov-strip-tray-w ov))
                          (th (ov-strip-tray-h ov)))
                      (declare (type fixnum tx ty tw th))
                      (if (and (plusp tw) (plusp th))
                          (add-rect tx ty (+ tx tw) (+ ty th))
                          (add-rect 0 0 ow (+ +strip-h+ (max 0 strip-y)))))))
                ;; Nothing visually changed on this settled frame -> 0-cost skip.
                (unless has-dirty
                  (setf (ov-dirty-p ov) nil)
                  (return-from overview-render-chrome (values canvas 0 0 0 0)))
                ;; Clamp dirty rect to [0..ow) x [0..oh).
                (let* ((dx (max 0 (min ow ux0)))
                       (dy (max 0 (min oh uy0)))
                       (dx1 (max 0 (min ow ux1)))
                       (dy1 (max 0 (min oh uy1)))
                       (dw (- dx1 dx))
                       (dh (- dy1 dy)))
                  (declare (type fixnum dx dy dx1 dy1 dw dh))
                  (when (or (<= dw 0) (<= dh 0))
                    (record-render-state ov canvas zoom motion-shadow-p theme tgen ow oh
                                         strip-sig hovered-id hovered-close-p focused-id
                                         dragged-id emit-lo emit-hi
                                         drag-has-p drag-target cur-dx cur-dy cur-dw cur-dh)
                    (setf (ov-dirty-p ov) nil)
                    (return-from overview-render-chrome (values canvas 0 0 0 0)))
                  ;; Partial clipped repaint when dirty area < 60% of canvas area.
                  (when (< (* dw dh 5) (* ow oh 3))
                    (with-canvas-clip (canvas dx dy dw dh)
                      (canvas-fill-rect canvas dx dy dw dh scrim-rgba)
                      (render-stage ov engine canvas theme chrome active zoom off-x off-y
                                    dx dy dx1 dy1)
                      (when (< dy (+ +strip-h+ (max 0 strip-y)))
                        (blit-strip-canvas ov strip-canvas canvas strip-y))
                      (when (and drag-has-p
                                 (rects-intersect-p cur-dx cur-dy (+ cur-dx cur-dw) (+ cur-dy cur-dh)
                                                    dx dy dx1 dy1))
                        (render-drag ov canvas theme off-x off-y)))
                    (record-render-state ov canvas zoom motion-shadow-p theme tgen ow oh
                                         strip-sig hovered-id hovered-close-p focused-id
                                         dragged-id emit-lo emit-hi
                                         drag-has-p drag-target cur-dx cur-dy cur-dw cur-dh)
                    (setf (ov-dirty-p ov) nil)
                    (return-from overview-render-chrome (values canvas dx dy dw dh))))))
            ;; Full-canvas repaint.
            (canvas-clear canvas scrim-rgba)
            (render-stage ov engine canvas theme chrome active zoom off-x off-y)
            (blit-strip-canvas ov strip-canvas canvas strip-y)
            (render-drag ov canvas theme off-x off-y)
            (record-render-state ov canvas zoom motion-shadow-p theme tgen ow oh
                                 strip-sig hovered-id hovered-close-p focused-id
                                 dragged-id emit-lo emit-hi
                                 drag-has-p drag-target cur-dx cur-dy cur-dw cur-dh)
            (setf (ov-dirty-p ov) nil)
            (values canvas nil nil nil nil)))))))

(defun overview-render-secondary-cover (ov canvas &optional theme label)
  "Paint a Mission Control dim scrim cover onto CANVAS for a secondary monitor so
non-primary outputs stay cleanly dimmed while Mission Control is visible.
On a closed overview CANVAS is cleared to transparent."
  (declare (type overview-state ov))
  (cond
    ((not (ov-active-p ov))
     (canvas-clear canvas 0))
    (t
     (let* ((theme (or theme (active-theme)))
            (zoom (overview-zoom))
            (shown (max 0f0 (min 1f0 zoom)))
            (w (canvas-width canvas))
            (h (canvas-height canvas)))
       (declare (type single-float zoom shown) (type fixnum w h))
       (canvas-clear canvas (logior +scrim-rgb+ (px (* +scrim-alpha+ shown))))
       (when (and (> shown +furnish-zoom+) (>= w 220) (>= h 96))
         (let* ((activity (ov-selected-activity ov))
                (jewel (theme-jewel-color (or activity :dev) theme))
                (text (or label (format nil "MISSION CONTROL · ~:(~A~)" (or activity :desktop))))
                (text-w (measure-text text :font :ui-bold))
                (bw (min (- w 32) (+ text-w 44)))
                (bh 38)
                (bx (floor (- w bw) 2))
                (by (floor (- h bh) 2)))
           (theme-paint-bevel canvas bx by bw bh +tray-base+ +tray-hi+ +tray-lo+
                              :bevel 2 :accent-top-rgba jewel)
           (canvas-draw-text canvas text
                             (+ bx (max 12 (floor (- bw text-w) 2)))
                             (+ by 11)
                             (overview-tray-muted-fg theme)
                             :font :ui-bold))))))
  canvas)

;;; ---------------------------------------------------------------------------
;;; 9. Pointer
;;; ---------------------------------------------------------------------------

(defun strip-index-at (ov x y)
  "The index of the strip card under X Y, the Activity count for the New card,
or -1."
  (declare (type overview-state ov) (type fixnum x y))
  (let ((cards (ov-activity-cards ov)))
    (dotimes (i (1+ (ov-activity-count ov)) -1)
      (let ((card (svref cards i)))
        (declare (type overview-activity-card card))
        (when (inside-p x y (ac-x card) (ac-y card) (ac-w card) (ac-h card)) (return i))))))

(defun window-index-at (ov x y)
  "The index of the window card under X Y, header and border included, or -1."
  (declare (type overview-state ov) (type fixnum x y))
  (let ((cards (ov-window-cards ov)))
    (dotimes (i (ov-window-count ov) -1)
      (let ((card (svref cards i)))
        (declare (type overview-window-card card))
        (multiple-value-bind (fx fy fw fh)
            (frame-of (wc-tx card) (wc-ty card) (wc-tw card) (wc-th card))
          (when (inside-p x y fx fy fw fh) (return i)))))))

(defun update-hover (ov x y)
  "Point the hover at whatever lies under X Y. During a drag only strip cards
count, and the dragged window stays the highlighted one. The chrome is marked
dirty only when the hover really changed, and nothing is allocated either way."
  (declare (type overview-state ov) (type fixnum x y))
  (let* ((dragging (ov-drag-moved-p ov))
         (strip (strip-index-at ov x y))
         (window (if (or dragging (>= strip 0)) -1 (window-index-at ov x y)))
         (activity nil) (new-p nil) (close-p nil) (id 0))
    (declare (type fixnum strip window) (type (unsigned-byte 64) id))
    (cond ((minusp strip))
          ((= strip (ov-activity-count ov)) (setf new-p t))
          (t (setf activity (ac-activity (the overview-activity-card
                                              (svref (ov-activity-cards ov) strip))))))
    (cond (dragging (setf id (ov-dragging-window-id ov)))
          ((>= window 0)
           (let ((card (svref (ov-window-cards ov) window)))
             (declare (type overview-window-card card))
             (setf id (wc-id card)
                   close-p (inside-p x y (wc-cx card) (wc-cy card) (wc-cw card) (wc-ch card))))))
    (unless (and (eq activity (ov-hovered-activity ov))
                 (eq new-p (ov-hovered-new-p ov))
                 (eq close-p (ov-hovered-close-p ov))
                 (= id (ov-hovered-window-id ov)))
      (setf (ov-hovered-activity ov) activity
            (ov-hovered-new-p ov) new-p
            (ov-hovered-close-p ov) close-p
            (ov-hovered-window-id ov) id
            (ov-dirty-p ov) t))
    nil))

(defun overview-handle-pointer-motion (ov engine sx sy)
  "Tell the overview that the pointer is at SX SY, in desktop pixels. Returns
true when the overview is open and took the event, NIL when it is closed or
closing and the event belongs to the desktop.

Without a held button this moves the hover: OVERVIEW-HOVERED-WINDOW-ID and
OVERVIEW-HOVERED-ACTIVITY. With a window card held it follows the pointer, and
once the pointer is more than 8 pixels from the press the card becomes a drag.

The chrome is marked dirty only when the hover or a drag really changed. Moving
within the same target allocates nothing."
  (declare (type overview-state ov) (ignore engine))
  (when (and (ov-active-p ov) (not (ov-closing-p ov)))
    (let ((x (px sx)) (y (px sy)))
      (declare (type fixnum x y))
      (cond ((zerop (ov-dragging-window-id ov))
             (update-hover ov x y))
            (t
             (when (and (not (ov-drag-moved-p ov))
                        (or (> (abs (- x (ov-press-x ov))) +drag-threshold+)
                            (> (abs (- y (ov-press-y ov))) +drag-threshold+)))
               (setf (ov-drag-moved-p ov) t
                     (ov-dirty-p ov) t))
             (when (or (/= x (ov-drag-x ov)) (/= y (ov-drag-y ov)))
               (setf (ov-drag-x ov) x (ov-drag-y ov) y)
               (when (ov-drag-moved-p ov) (setf (ov-dirty-p ov) t)))
             (when (ov-drag-moved-p ov) (update-hover ov x y)))))
    t))

(defun focus-entry (engine entry)
  "Give ENTRY the focus the way the engine itself would."
  (let ((id (surface-entry-id entry)))
    (setf (engine-focused-surface-id engine) id)
    (when (surface-entry-floating-p entry) (engine-raise-window engine id))
    (when (eq (surface-entry-kind entry) :foreign)
      (backend-focus-surface (engine-backend engine) 0 id))
    (engine-mark-dirty engine)))

(defun select-window-card (ov engine card on-select-window)
  "Go to the window of CARD and close the overview."
  (let ((entry (wc-entry card))
        (activity (ov-selected-activity ov)))
    (unless (eq activity (engine-active-activity engine))
      (engine-set-activity engine activity))
    (when (current-window-card-p card)
      (if on-select-window
          (funcall on-select-window entry)
          (focus-entry engine entry)))
    (overview-close ov engine)
    (play-ui-sound :click)
    t))

(defun close-window-card (ov engine card on-close-window)
  "Ask the window of CARD to close and lay the stage out again."
  (let ((entry (wc-entry card)))
    (when (current-window-card-p card)
      (cond (on-close-window (funcall on-close-window entry))
            ((eq (surface-entry-kind entry) :foreign)
             (backend-close-surface (engine-backend engine) (surface-entry-id entry)))
            (t (engine-unregister-window engine (surface-entry-id entry)))))
    (play-ui-sound :click)
    (relayout ov engine)
    t))

(defun fresh-activity-name (engine)
  "A keyword no Activity of ENGINE has yet: :ACTIVITY-5 and so on."
  (let ((taken (engine-activities engine)))
    (loop for n from (1+ (length taken))
          for name = (intern (format nil "ACTIVITY-~D" n) :keyword)
          unless (member name taken) return name)))

(defun create-activity (engine on-create-activity)
  "Make a new Activity and return its keyword, or NIL when none was made."
  (when (< (length (engine-activities engine)) +max-activity-cards+)
    (let* ((before (copy-list (engine-activities engine)))
           (made (if on-create-activity
                     (funcall on-create-activity)
                     (engine-create-activity engine (fresh-activity-name engine))))
           (name (typecase made
                   (keyword made)
                   (activity-descriptor (activity-name made))
                   (t (find-if-not (lambda (activity) (member activity before))
                                   (engine-activities engine))))))
      (and name (member name (engine-activities engine)) name))))

(defun show-activity (ov engine activity)
  "Put ACTIVITY on the stage without leaving the overview."
  (unless (eq activity (ov-selected-activity ov))
    (setf (ov-selected-activity ov) activity)
    (play-ui-sound :rocker)
    (relayout ov engine))
  t)

(defun move-window-card (ov engine card activity on-move-window)
  "Move the window of CARD to ACTIVITY and lay the overview out again."
  (let ((entry (wc-entry card)))
    (when (current-window-card-p card)
      (if on-move-window
          (funcall on-move-window entry activity)
          (engine-move-surface-to-activity engine (surface-entry-id entry) activity))
      (play-ui-sound :swap))
    (relayout ov engine)
    t))

(defun handle-press (ov x y)
  (declare (type overview-state ov) (type fixnum x y))
  (let ((strip (strip-index-at ov x y)))
    (setf (ov-press-x ov) x (ov-press-y ov) y
          (ov-press-activity ov) nil (ov-press-window-id ov) 0
          (ov-dragging-window-id ov) 0 (ov-drag-moved-p ov) nil)
    (cond ((= strip (ov-activity-count ov))
           (setf (ov-press-kind ov) :new))
          ((>= strip 0)
           (setf (ov-press-kind ov) :activity
                 (ov-press-activity ov) (ac-activity (svref (ov-activity-cards ov) strip))))
          (t
           (let ((window (window-index-at ov x y)))
             (if (minusp window)
                 (setf (ov-press-kind ov) :backdrop)
                 (let* ((card (svref (ov-window-cards ov) window))
                        (close-p (inside-p x y (wc-cx card) (wc-cy card)
                                           (wc-cw card) (wc-ch card))))
                   (setf (ov-press-window-id ov) (wc-id card)
                         (ov-press-kind ov) (if close-p :close :window))
                   ;; Only the body of a card can be dragged, not its close button.
                   (unless close-p
                     (setf (ov-dragging-window-id ov) (wc-id card)
                           (ov-drag-x ov) x (ov-drag-y ov) y)))))))
    (update-hover ov x y)))

(defun handle-release (ov engine x y on-select-window on-close-window
                       on-create-activity on-move-window)
  (declare (type overview-state ov) (type fixnum x y))
  (let* ((kind (ov-press-kind ov))
         (moved (ov-drag-moved-p ov))
         (pressed-id (ov-press-window-id ov))
         (pressed-activity (ov-press-activity ov))
         (strip (strip-index-at ov x y))
         (window (if (minusp strip) (window-index-at ov x y) -1))
         (card (let ((index (window-index-of ov pressed-id)))
                 (unless (or (zerop pressed-id) (minusp index))
                   (svref (ov-window-cards ov) index)))))
    (setf (ov-press-kind ov) nil (ov-press-activity ov) nil (ov-press-window-id ov) 0
          (ov-dragging-window-id ov) 0 (ov-drag-moved-p ov) nil)
    (case kind
      (:window
       (cond ((null card))
             (moved
              ;; A drop. Anywhere but another Activity it just lets go.
              (setf (ov-dirty-p ov) t)
              (cond ((= strip (ov-activity-count ov))
                     (let ((made (create-activity engine on-create-activity)))
                       (if made
                           (move-window-card ov engine card made on-move-window)
                           (relayout ov engine))))
                    ((>= strip 0)
                     (let ((target (ac-activity (svref (ov-activity-cards ov) strip))))
                       (unless (eq target (ov-selected-activity ov))
                         (move-window-card ov engine card target on-move-window))))))
             ((and (>= window 0) (eq card (svref (ov-window-cards ov) window)))
              (select-window-card ov engine card on-select-window))))
      (:close
       (when (and card (>= window 0) (eq card (svref (ov-window-cards ov) window))
                  (inside-p x y (wc-cx card) (wc-cy card) (wc-cw card) (wc-ch card)))
         (close-window-card ov engine card on-close-window)))
      (:activity
       (when (and (>= strip 0) (< strip (ov-activity-count ov))
                  (eq pressed-activity (ac-activity (svref (ov-activity-cards ov) strip))))
         (cond ((eq pressed-activity (ov-selected-activity ov))
                ;; The second click on a card goes there.
                (unless (eq pressed-activity (engine-active-activity engine))
                  (engine-set-activity engine pressed-activity))
                (overview-close ov engine))
               (t (show-activity ov engine pressed-activity)))))
      (:new
       (when (= strip (ov-activity-count ov))
         (let ((made (create-activity engine on-create-activity)))
           (if made
               (show-activity ov engine made)
               (relayout ov engine)))))
      (:backdrop
       (when (and (minusp strip) (minusp window))
         (overview-close ov engine))))
    (when (and (ov-active-p ov) (not (ov-closing-p ov)))
      (update-hover ov x y))
    t))

(defun overview-handle-pointer-button (ov engine sx sy button state
                                       &key on-select-window on-close-window
                                            on-create-activity on-move-window)
  "Tell the overview that BUTTON went down (STATE 1) or up (STATE 0) at SX SY.
Returns true when the overview is open and took the event, NIL when it is closed
or closing. Only the left button, 272, does anything; a click is a press and a
release on the same thing.

  window card        go to that window: switch ENGINE to the Activity on the
                     stage, focus the window, close the overview.
  close button       close that window and lay the stage out again.
  drag of a card     drop it on another Activity card to move the window there,
                     or on the New card to move it to a new Activity.
  Activity card      show that Activity on the stage; a click on the card that
                     is already shown switches ENGINE to it and closes.
  New card           make an Activity and show it.
  anywhere else      close the overview.

The keyword arguments let a session do these things its own way. Each replaces
the engine-level default:

  ON-SELECT-WINDOW   (entry) focus the window of that SURFACE-ENTRY.
  ON-CLOSE-WINDOW    (entry) close it.
  ON-MOVE-WINDOW     (entry activity) move it to the Activity of that keyword.
  ON-CREATE-ACTIVITY () make an Activity; return its keyword or its descriptor."
  (declare (type overview-state ov) (type tier1-engine engine))
  (when (and (ov-active-p ov) (not (ov-closing-p ov)))
    (when (eql button +left-button+)
      (let ((x (px sx)) (y (px sy)))
        (if (eql state 0)
            (handle-release ov engine x y on-select-window on-close-window
                            on-create-activity on-move-window)
            (handle-press ov x y))))
    t))

;;; ---------------------------------------------------------------------------
;;; 10. Keyboard
;;; ---------------------------------------------------------------------------

(defun move-highlight (ov direction)
  "Move the keyboard highlight to the next card in DIRECTION, one of :NEXT,
:PREVIOUS, :UP and :DOWN. With no card highlighted, the first or the last one is."
  (declare (type overview-state ov))
  (let ((n (ov-window-count ov)) (columns (max 1 (ov-grid-columns ov))))
    (when (plusp n)
      (let* ((at (if (zerop (ov-hovered-window-id ov))
                     -1
                     (window-index-of ov (ov-hovered-window-id ov))))
             (to (cond ((minusp at) (if (eq direction :previous) (1- n) 0))
                       (t (ecase direction
                            (:next (mod (1+ at) n))
                            (:previous (mod (1- at) n))
                            (:down (cond ((< (+ at columns) n) (+ at columns))
                                         ;; From a full row into the short last one.
                                         ((< (floor at columns) (floor (1- n) columns)) (1- n))
                                         (t at)))
                            (:up (if (>= at columns) (- at columns) at)))))))
        (setf (ov-hovered-window-id ov) (wc-id (svref (ov-window-cards ov) to))
              (ov-hovered-close-p ov) nil
              (ov-hovered-activity ov) nil
              (ov-hovered-new-p ov) nil
              (ov-dirty-p ov) t)))
    t))

(defun highlighted-card (ov)
  (declare (type overview-state ov))
  (unless (zerop (ov-hovered-window-id ov))
    (let ((index (window-index-of ov (ov-hovered-window-id ov))))
      (unless (minusp index) (svref (ov-window-cards ov) index)))))

(defun overview-handle-key (ov engine keysym mods state &key on-select-window on-close-window)
  "Tell the overview that the key KEYSYM changed STATE (0 released, 1 pressed, 2
repeating) with the modifier mask MODS. Returns true when the overview is open
and took the key, which it does with every key, NIL when it is closed or closing.

  Esc, Super+w        close the overview.
  Left Right Up Down  move the highlight from card to card; Tab and Shift+Tab
                      step through them in order.
  1 to 9              show the Activity with that number on the stage.
  Return              go to the highlighted window, or with none highlighted
                      switch ENGINE to the Activity on the stage; then close.
  Delete              close the highlighted window.

ON-SELECT-WINDOW and ON-CLOSE-WINDOW are called with the SURFACE-ENTRY, as in
OVERVIEW-HANDLE-POINTER-BUTTON."
  (declare (type overview-state ov) (type tier1-engine engine))
  (when (and (ov-active-p ov) (not (ov-closing-p ov)))
    (unless (eql state +hal-key-released+)
      (let ((first-press (eql state +hal-key-pressed+)))
        (cond ((or (eql keysym +key-escape+)
                   (and (logtest mods +mod-super+) (member keysym '(#x77 #x57))))
               (when first-press (overview-close ov engine)))
              ((or (eql keysym +key-return+) (eql keysym +key-keypad-enter+))
               (when first-press
                 (let ((card (highlighted-card ov)))
                   (cond (card (select-window-card ov engine card on-select-window))
                         (t (unless (eq (ov-selected-activity ov) (engine-active-activity engine))
                              (engine-set-activity engine (ov-selected-activity ov)))
                            (overview-close ov engine))))))
              ((eql keysym +key-delete+)
               (when first-press
                 (let ((card (highlighted-card ov)))
                   (when card (close-window-card ov engine card on-close-window)))))
              ((and (integerp keysym) (<= #x31 keysym #x39))
               (when first-press
                 (let ((index (- keysym #x31)))
                   (when (< index (ov-activity-count ov))
                     (show-activity ov engine
                                    (ac-activity (svref (ov-activity-cards ov) index)))))))
              ((or (eql keysym +key-back-tab+)
                   (and (eql keysym +key-tab+) (logtest mods +mod-shift+))
                   (eql keysym +key-left+))
               (move-highlight ov :previous))
              ((or (eql keysym +key-tab+) (eql keysym +key-right+))
               (move-highlight ov :next))
              ((eql keysym +key-up+) (move-highlight ov :up))
              ((eql keysym +key-down+) (move-highlight ov :down)))))
    t))

;;; ---------------------------------------------------------------------------
;;; 11. The hot corner
;;; ---------------------------------------------------------------------------

(defun overview-clock-ms ()
  "The motion clock, so that one stand-in clock steps both."
  (funcall *motion-now-fn*))

(defvar *overview-now-fn* 'overview-clock-ms
  "A function of no arguments that returns the current time in whole
milliseconds, used to time the hot corner. It follows the motion clock unless
bound to something else.")

(defun overview-hot-corner-pending-p (ov sx sy)
  "Would dwelling at this pointer position still open Mission Control?"
  (declare (type overview-state ov))
  (and (<= 0 (px sx) +corner-size+) (<= 0 (px sy) +corner-size+)
       (ov-corner-armed-p ov) (not (overview-active-p ov))
       (setting-value :hot-corner-mission-control)))

(defun overview-check-hot-corner (ov sx sy &optional now-ms)
  "Feed the pointer position SX SY to the hot corner and return :TRIGGER at the
moment the overview should open, NIL otherwise. Call it on every pointer motion
or every frame; it allocates nothing.

The corner is the top-left 5 by 5 pixels of the desktop. It triggers once the
pointer has stayed there for the setting :HOT-CORNER-DWELL-MS, then stays quiet
until the pointer has left by more than 32 pixels in either direction. With the
setting :HOT-CORNER-MISSION-CONTROL off it never triggers. NOW-MS is the time in
milliseconds and defaults to *OVERVIEW-NOW-FN*.

It does not look at whether the overview is open: a host that wants the corner
to open only calls OVERVIEW-OPEN, which does nothing on an open overview."
  (declare (type overview-state ov))
  (let ((x (px sx)) (y (px sy)))
    (declare (type fixnum x y))
    (cond ((not (setting-value :hot-corner-mission-control))
           (setf (ov-corner-since ov) -1
                 (ov-corner-armed-p ov) t)
           nil)
          ((and (<= 0 x +corner-size+) (<= 0 y +corner-size+))
           (when (ov-corner-armed-p ov)
             (let* ((now (let ((now (or now-ms (funcall *overview-now-fn*))))
                           (if (typep now 'fixnum) now (values (floor now)))))
                    (since (ov-corner-since ov))
                    (dwell (setting-value :hot-corner-dwell-ms)))
               (declare (type fixnum now since))
               (when (minusp since)
                 (setf since now
                       (ov-corner-since ov) now))
               (when (>= (- now since) (if (typep dwell 'fixnum) dwell 0))
                 (setf (ov-corner-armed-p ov) nil
                       (ov-corner-since ov) -1)
                 :trigger))))
          (t
           (setf (ov-corner-since ov) -1)
           (when (or (> x +corner-rearm+) (> y +corner-rearm+))
             (setf (ov-corner-armed-p ov) t))
           nil))))
