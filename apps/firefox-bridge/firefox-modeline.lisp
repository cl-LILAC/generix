;;;; Minimal Vim-modeline-style compositor tab strip for Firefox windows.
;;;; Attaches a crisp 20px (:modeline) or 26px (:full) single-line tab view to
;;;; every Firefox Wayland window (both SSD and CSD), rendered with active
;;;; Generix theme tokens, HiDPI scaling, clickable/scroll tab switching,
;;;; audio/muted/loading/pinned cues, and 0 B steady-state idle allocation.
(in-package #:generix.firefox-bridge)

;;; ---------------------------------------------------------------------------
;;; 1. Live Setting & Commands
;;; ---------------------------------------------------------------------------

(defvar *modeline-config-generation* 0
  "Monotonic generation bumped when :FIREFOX-TAB-BAR-MODE changes.")
(declaim (type fixnum *modeline-config-generation*))

(define-setting :firefox-tab-bar-mode (member :modeline :full :hidden) :modeline
  "Tab strip attached to Firefox windows: :modeline (20px Vim modeline), :full (26px tab strip), or :hidden.")

(defun firefox-tab-bar-mode ()
  "Return the active Firefox window tab strip mode (:MODELINE, :FULL, or :HIDDEN)."
  (or (and (find-setting :firefox-tab-bar-mode)
           (setting-value :firefox-tab-bar-mode))
      :modeline))

(defun firefox-modeline-height (&optional (mode (firefox-tab-bar-mode)))
  "Return the logical height in pixels of the Firefox tab strip for MODE (0 when :HIDDEN)."
  (case mode
    (:modeline 20)
    (:full 26)
    (t 0)))

(defun %on-firefox-tab-bar-mode-changed (name value)
  (declare (ignore name value))
  (setf *modeline-config-generation* (logand #x3FFFFFFF (1+ *modeline-config-generation*)))
  (dolist (app *desks*)
    (update-desk app))
  (when session:*active-session*
    (let ((eng (session:session-engine session:*active-session*)))
      (when eng (wm:engine-mark-dirty eng)))))

(register-setting-observer :firefox-tab-bar-mode '%on-firefox-tab-bar-mode-changed)

(define-command firefox-cycle-tab-bar-mode ((ignored presentation-object)) ()
  "Cycle the Firefox window tab bar between :MODELINE, :FULL, and :HIDDEN."
  (declare (ignore ignored))
  (let* ((cur (firefox-tab-bar-mode))
         (next (ecase cur
                 (:modeline :full)
                 (:full :hidden)
                 (:hidden :modeline))))
    (setf (setting-value :firefox-tab-bar-mode :by :command) next)
    (notify-desktop "Firefox Tab Bar" (format nil "Mode: ~A" (string-downcase (symbol-name next))))
    next))

;;; ---------------------------------------------------------------------------
;;; 2. Per-Window Tab Resolution & Viewport Slicing
;;; ---------------------------------------------------------------------------

(defun %distinct-window-ids-p (tabs)
  (let ((first-wid nil))
    (dolist (tab tabs nil)
      (let ((wid (firefox-window-id tab)))
        (when (plusp (length wid))
          (cond
            ((null first-wid) (setf first-wid wid))
            ((not (string= first-wid wid)) (return t))))))))

(defun %tabs-for-surface (entry)
  "Return (VALUES TABS ACTIVE-TAB ACTIVE-INDEX) for Firefox surface ENTRY.
When multiple Firefox windows exist, matches ENTRY's Wayland title to the
corresponding Firefox windowId so each window displays only its own tabs."
  (let ((all *tabs*))
    (unless all
      (return-from %tabs-for-surface (values nil nil 0)))
    (let* ((subset
             (if (and entry (%distinct-window-ids-p all))
                 (let* ((stitle (wm:surface-entry-title entry))
                        (matched-wid
                          (and (plusp (length stitle))
                               (let ((best-wid nil) (best-score -1))
                                 (dolist (tab all best-wid)
                                   (let* ((tt (firefox-title tab))
                                          (tlen (length tt)))
                                     (when (plusp tlen)
                                       (let ((needle (subseq tt 0 (min 48 tlen))))
                                         (when (search needle stitle :test #'char-equal)
                                           (let ((score (+ (if (firefox-tab-active-p tab) 1000 0)
                                                           (length needle))))
                                             (when (> score best-score)
                                               (setf best-score score
                                                     best-wid (firefox-window-id tab)))))))))))))
                   (if matched-wid
                       (remove-if-not (lambda (tab) (string= matched-wid (firefox-window-id tab))) all)
                       (let ((active-wid (and *active* (firefox-window-id *active*))))
                         (if (and active-wid (plusp (length active-wid)))
                             (remove-if-not (lambda (tab) (string= active-wid (firefox-window-id tab))) all)
                             all))))
                 all))
           (active (or (find-if (lambda (tab) (eq tab *active*)) subset)
                       (find-if #'firefox-tab-active-p subset)
                       (first subset)))
           (idx (if active (or (position active subset :test #'eq) 0) 0)))
      (values subset active idx))))

(defun %tab-min-width (tab active-p full-p)
  (cond
    ((firefox-tab-pinned-p tab)
     (if active-p (if full-p 104 82) (if full-p 80 56)))
    (active-p (if full-p 168 128))
    (t (if full-p 104 78))))

(defun %tab-max-width (tab active-p full-p)
  (cond
    ((firefox-tab-pinned-p tab)
     (if active-p (if full-p 152 118) (if full-p 96 74)))
    (active-p (if full-p 320 248))
    (t (if full-p 204 164))))

(defun %compute-visible-slice (tabs active-idx avail-w full-p)
  "Select a contiguous slice [START..END) of TABS around ACTIVE-IDX that fits in AVAIL-W.
Returns (VALUES START END OVERFLOW-P WIDTHS-LIST)."
  (let* ((n (length tabs))
         (mins (loop for tab in tabs for i from 0
                     collect (%tab-min-width tab (= i active-idx) full-p)))
         (maxs (loop for tab in tabs for i from 0
                     collect (%tab-max-width tab (= i active-idx) full-p)))
         (total-min (reduce #'+ mins :initial-value 0))
         (overflow-p (> total-min avail-w))
         (budget (if overflow-p (max 40 (- avail-w 34)) avail-w))
         (start 0)
         (end n))
    (when overflow-p
      (let* ((a-idx (min (max 0 active-idx) (max 0 (1- n))))
             (used (nth a-idx mins)))
        (setf start a-idx end (1+ a-idx))
        (loop
          (let* ((can-left (> start 0))
                 (can-right (< end n))
                 (left-w (if can-left (nth (1- start) mins) most-positive-fixnum))
                 (right-w (if can-right (nth end mins) most-positive-fixnum))
                 (progressed nil))
            (cond
              ((and can-right (<= (+ used right-w) budget)
                    (or (not can-left) (<= (- end a-idx) (- a-idx start))))
               (incf used right-w)
               (incf end)
               (setf progressed t))
              ((and can-left (<= (+ used left-w) budget))
               (incf used left-w)
               (decf start)
               (setf progressed t))
              ((and can-right (<= (+ used right-w) budget))
               (incf used right-w)
               (incf end)
               (setf progressed t)))
            (unless progressed (return))))))
    ;; Distribute available width smoothly between min and max across the slice.
    (let* ((slice-count (max 1 (- end start)))
           (widths (make-array slice-count :element-type 'fixnum))
           (caps (make-array slice-count :element-type 'fixnum))
           (used 0))
      (loop for k below slice-count
            for idx = (+ start k)
            for mn = (nth idx mins)
            for mx = (nth idx maxs)
            do (setf (aref widths k) mn
                     (aref caps k) mx)
               (incf used mn))
      (when (> used budget)
        ;; Narrow window: clamp proportionally so the active tab still renders cleanly.
        (let ((per (max 28 (truncate budget slice-count))))
          (dotimes (k slice-count)
            (setf (aref widths k) per))
          (setf used (* per slice-count))))
      (let ((extra (- budget used)))
        ;; First give the active tab a modest readability boost if room exists.
        (let ((a-local (- active-idx start)))
          (when (and (> extra 0) (<= 0 a-local (1- slice-count)))
            (let* ((headroom (max 0 (- (aref caps a-local) (aref widths a-local))))
                   (grant (min extra headroom (if full-p 80 56))))
              (incf (aref widths a-local) grant)
              (decf extra grant))))
        ;; Then spread remaining slack evenly across all visible tabs up to their caps.
        (loop while (> extra 0) do
          (let ((eligible 0))
            (dotimes (k slice-count)
              (when (< (aref widths k) (aref caps k)) (incf eligible)))
            (when (zerop eligible) (return))
            (let ((share (max 1 (truncate extra eligible))))
              (dotimes (k slice-count)
                (when (and (> extra 0) (< (aref widths k) (aref caps k)))
                  (let ((grant (min share extra (- (aref caps k) (aref widths k)))))
                    (incf (aref widths k) grant)
                    (decf extra grant))))))))
      (values start end overflow-p widths))))

;;; ---------------------------------------------------------------------------
;;; 3. Pure-Token Vector Glyphs & Modeline Canvas Renderer
;;; ---------------------------------------------------------------------------

(defun %draw-audio-glyph (canvas x cy color)
  "Draw a crisp 3-bar 8x8 vector audio equalizer glyph at (X, CY)."
  (canvas-fill-rect canvas x (- cy 1) 2 5 color)
  (canvas-fill-rect canvas (+ x 3) (- cy 4) 2 8 color)
  (canvas-fill-rect canvas (+ x 6) (- cy 2) 2 6 color))

(defun %draw-muted-glyph (canvas x cy color slash-color)
  "Draw a crisp muted mini-bar glyph with diagonal slash at (X, CY)."
  (canvas-fill-rect canvas (+ x 1) (- cy 2) 2 5 color)
  (canvas-fill-rect canvas (+ x 4) (- cy 3) 2 6 color)
  (canvas-draw-line canvas x (- cy 4) (+ x 7) (+ cy 3) slash-color))

(defun %draw-loading-glyph (canvas x cy color)
  "Draw a crisp 3-dot loading cue at (X, CY)."
  (canvas-fill-rect canvas x (- cy 1) 2 2 color)
  (canvas-fill-rect canvas (+ x 3) (- cy 1) 2 2 color)
  (canvas-fill-rect canvas (+ x 6) (- cy 1) 2 2 color))

(defun %draw-pin-glyph (canvas x cy color)
  "Draw a compact 5x7 pin reticle glyph at (X, CY)."
  (canvas-fill-rect canvas x (- cy 3) 5 2 color)
  (canvas-fill-rect canvas (+ x 1) (- cy 1) 3 2 color)
  (canvas-fill-rect canvas (+ x 2) (+ cy 1) 1 3 color))

(defun %draw-close-x (canvas cx cy color)
  "Draw a crisp 6x6 vector close cross centered at (CX, CY)."
  (canvas-draw-line canvas (- cx 3) (- cy 3) (+ cx 3) (+ cy 3) color)
  (canvas-draw-line canvas (- cx 3) (+ cy 3) (+ cx 3) (- cy 3) color))

(defun %draw-plus-glyph (canvas cx cy color)
  "Draw a crisp 7x7 vector plus glyph centered at (CX, CY)."
  (canvas-fill-rect canvas (- cx 3) cy 7 1 color)
  (canvas-fill-rect canvas cx (- cy 3) 1 7 color))

(defun %draw-detach-glyph (canvas cx cy color)
  "Draw a crisp 9x9 pop-out window glyph centered at (CX, CY)."
  ;; Partial outer window frame (left, bottom, top-left stub, right-bottom stub)
  (canvas-fill-rect canvas (- cx 4) (- cy 2) 1 7 color)
  (canvas-fill-rect canvas (- cx 4) (+ cy 4) 7 1 color)
  (canvas-fill-rect canvas (- cx 4) (- cy 2) 3 1 color)
  (canvas-fill-rect canvas (+ cx 2) (+ cy 2) 1 3 color)
  ;; Up-right pop-out arrow
  (canvas-draw-line canvas (- cx 1) (+ cy 1) (+ cx 4) (- cy 4) color)
  (canvas-fill-rect canvas (+ cx 1) (- cy 4) 4 1 color)
  (canvas-fill-rect canvas (+ cx 4) (- cy 4) 1 4 color))

(defun %draw-chevron (canvas cx cy dir color)
  "Draw a crisp 4x7 left/right chevron glyph centered at (CX, CY)."
  (if (eq dir :left)
      (progn
        (canvas-draw-line canvas (+ cx 2) (- cy 3) (- cx 2) cy color)
        (canvas-draw-line canvas (- cx 2) cy (+ cx 2) (+ cy 3) color))
      (progn
        (canvas-draw-line canvas (- cx 2) (- cy 3) (+ cx 2) cy color)
        (canvas-draw-line canvas (+ cx 2) cy (- cx 2) (+ cy 3) color))))

(defun %fit-text-px (text max-px font)
  "Return TEXT truncated with ellipsis to fit within MAX-PX logical pixels in FONT."
  (let ((s (or text "")))
    (cond
      ((<= max-px 8) "")
      ((<= (measure-text s :font font) max-px) s)
      (t
       (let* ((char-w (max 5 (measure-text "M" :font font)))
              (est (max 1 (min (length s) (truncate max-px char-w))))
              (cand (truncate-text s est)))
         (loop while (and (> est 1) (> (measure-text cand :font font) max-px))
               do (decf est)
                  (setf cand (truncate-text s est)))
         cand)))))

(defun firefox-modeline-render (canvas w h theme
                                &key tabs active-tab (active-idx 0)
                                     (mode (firefox-tab-bar-mode))
                                     (focused-p t) (connected-p (firefox-connected-p))
                                     hover-object)
  "Render the Firefox Vim-modeline tab bar into CANVAS (W x H logical px) using THEME tokens.
Returns a list of strip-local PRESENTATION-BOX hit targets (close buttons precede parent tabs)."
  (let* ((full-p (eq mode :full))
         (litho-p (litho-theme-p theme))
         (cr (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (font (if full-p :mono :mono-small))
         (bar-bg (if litho-p (theme-surface-0 theme) (theme-chrome-base theme)))
         (rule-col (if focused-p
                       (theme-hairline theme)
                       (if litho-p (theme-rule-muted theme) (bevel-ramp-lo cr))))
         (div-col (if litho-p (theme-rule-muted theme) (bevel-ramp-lo cr)))
         (y0 1)
         (inner-h (max 1 (- h 1)))
         (cy (+ y0 (truncate inner-h 2)))
         (text-y (+ y0 (max 1 (truncate (- inner-h (if full-p 15 13)) 2))))
         (boxes nil)
         (n (length tabs)))
    ;; 1) Bar background + crisp 1px top ink hairline separating web content from modeline.
    (if litho-p
        (canvas-fill-rect canvas 0 0 w h bar-bg)
        (theme-paint-bevel canvas 0 0 w h bar-bg (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                           :bevel 1 :hairline-p nil :sheen-p nil))
    (canvas-fill-rect canvas 0 0 w 1 rule-col)

    ;; 2) Left Vim mode/count block: "FF 3/7" (or "FF --" when offline).
    (let* ((badge-text (cond
                         ((plusp n) (format nil "FF ~D/~D" (1+ (min active-idx (1- n))) n))
                         (connected-p "FF 0")
                         (t "FF --")))
           (badge-w (min (max 44 (+ (measure-text badge-text :font font) (if full-p 16 12)))
                         (max 44 (truncate w 3))))
           (badge-hov (eq hover-object :meta-run-tabs))
           (badge-bg (cond
                       ((and focused-p (or connected-p (plusp n)))
                        (let ((base (if litho-p (theme-signal-accent theme) (theme-active-base theme))))
                          (if badge-hov (mix-rgba base (theme-well-base theme) 0.16f0) base)))
                       (focused-p (theme-well-dim-bg theme))
                       (t (if litho-p (theme-inactive-flag-bg theme) (bevel-ramp-lo cr)))))
           (badge-fg (if (and focused-p (not (or connected-p (plusp n))))
                         (theme-semantic-fg theme :muted :surface :well)
                         (auto-contrast-fg badge-bg))))
      (if (and (not litho-p) focused-p (or connected-p (plusp n)))
          (theme-paint-bevel canvas 0 y0 badge-w inner-h badge-bg
                             (bevel-ramp-hi ar) (bevel-ramp-lo ar) :bevel 1 :hairline-p nil)
          (canvas-fill-rect canvas 0 y0 badge-w inner-h badge-bg))
      (let* ((tw (measure-text badge-text :font font))
             (tx (max 3 (truncate (- badge-w tw) 2))))
        (with-canvas-clip (canvas 1 y0 (max 1 (- badge-w 2)) inner-h)
          (canvas-draw-text canvas badge-text tx text-y badge-fg :font font)))
      (canvas-fill-rect canvas badge-w y0 1 inner-h rule-col)
      (push (make-presentation-box :x 0 :y y0 :w badge-w :h inner-h
                                   :object :meta-run-tabs :ptype 'presentation-object
                                   :label (format nil "Firefox Tabs (~A)" badge-text))
            boxes)

      ;; 3) Far-right compact controls: [+] new tab, [pop-out] split tab to new window, and mode pill in :full.
      (let* ((plus-w (if full-p 24 20))
             (plus-x (- w plus-w))
             (plus-hov (eq hover-object :new-tab))
             (detach-w (if full-p 24 20))
             (detach-x (- plus-x detach-w))
             (detach-target (or active-tab (first tabs)))
             (can-detach-p (and detach-target (> n 1)))
             (detach-hov (and can-detach-p
                              (consp hover-object)
                              (eq (car hover-object) :detach-tab)))
             (mode-w (if (and full-p (> w 360)) 36 0))
             (mode-x (- detach-x mode-w))
             (strip-x (1+ badge-w))
             (strip-right (max strip-x (- mode-x 1)))
             (avail-w (max 0 (- strip-right strip-x))))
        ;; Right [+] button
        (when (> plus-x strip-x)
          (when plus-hov
            (canvas-fill-rect canvas plus-x y0 plus-w inner-h
                              (mix-rgba bar-bg (theme-active-base theme) 0.22f0)))
          (canvas-fill-rect canvas (1- plus-x) y0 1 inner-h div-col)
          (%draw-plus-glyph canvas (+ plus-x (truncate plus-w 2)) cy
                            (theme-semantic-fg theme (if plus-hov :accent :fg) :surface :chrome))
          (push (make-presentation-box :x plus-x :y y0 :w plus-w :h inner-h
                                       :object :new-tab :ptype 'presentation-object
                                       :label "New Firefox Tab (Meta-Run %)")
                boxes))
        ;; Split active tab out into a new Firefox window button
        (when (> detach-x strip-x)
          (when detach-hov
            (canvas-fill-rect canvas detach-x y0 detach-w inner-h
                              (mix-rgba bar-bg (theme-active-base theme) 0.22f0)))
          (canvas-fill-rect canvas (1- detach-x) y0 1 inner-h div-col)
          (%draw-detach-glyph canvas (+ detach-x (truncate detach-w 2)) cy
                              (theme-semantic-fg theme
                                                 (cond (detach-hov :accent)
                                                       (can-detach-p :fg)
                                                       (t :muted))
                                                 :surface :chrome))
          (when can-detach-p
            (push (make-presentation-box :x detach-x :y y0 :w detach-w :h inner-h
                                         :object (cons :detach-tab detach-target)
                                         :ptype 'firefox-tab
                                         :label "Split Active Tab to New Window")
                  boxes)))
        ;; Optional compact mode-cycle toggle in :full mode
        (when (and (plusp mode-w) (> mode-x strip-x))
          (let* ((mhov (eq hover-object :cycle-mode))
                 (mbg (if mhov (mix-rgba bar-bg (theme-active-base theme) 0.22f0) bar-bg))
                 (mfg (theme-semantic-fg theme (if mhov :accent :muted) :surface :chrome)))
            (when mhov (canvas-fill-rect canvas mode-x y0 mode-w inner-h mbg))
            (canvas-fill-rect canvas (1- mode-x) y0 1 inner-h div-col)
            (let* ((lbl "MOD")
                   (lw (measure-text lbl :font :mono-small)))
              (canvas-draw-text canvas lbl (+ mode-x (max 2 (truncate (- mode-w lw) 2)))
                                (+ y0 (max 1 (truncate (- inner-h 13) 2))) mfg :font :mono-small))
            (push (make-presentation-box :x mode-x :y y0 :w mode-w :h inner-h
                                         :object :cycle-mode :ptype 'presentation-object
                                         :label "Cycle Firefox Tab Bar Mode")
                  boxes)))

        ;; 4) Middle compact numbered tabs (or calm offline readout).
        (cond
          ((zerop n)
           (when (> avail-w 24)
             (let* ((hint (if connected-p
                              "No open tabs"
                              "Bridge offline  ·  Super+Space % or apps/firefox-bridge/install.sh"))
                    (fit (%fit-text-px hint (- avail-w 12) font)))
               (with-canvas-clip (canvas strip-x y0 avail-w inner-h)
                 (canvas-draw-text canvas fit (+ strip-x 8) text-y
                                   (theme-semantic-fg theme :muted :surface :chrome)
                                   :font font)))))
          ((> avail-w 20)
           (multiple-value-bind (start end overflow-p widths)
               (%compute-visible-slice tabs active-idx avail-w full-p)
             (let ((cur-x strip-x))
               ;; Left overflow chevron (<)
               (when overflow-p
                 (let ((lhov (eq hover-object :prev-tab)))
                   (when lhov
                     (canvas-fill-rect canvas cur-x y0 16 inner-h
                                       (mix-rgba bar-bg (theme-active-base theme) 0.22f0)))
                   (%draw-chevron canvas (+ cur-x 8) cy :left
                                  (theme-semantic-fg theme (if (or lhov (> start 0)) :fg :muted)
                                                     :surface :chrome))
                   (canvas-fill-rect canvas (+ cur-x 16) y0 1 inner-h div-col)
                   (push (make-presentation-box :x cur-x :y y0 :w 16 :h inner-h
                                                :object :prev-tab :ptype 'presentation-object
                                                :label "Previous Firefox Tab")
                         boxes)
                   (incf cur-x 17)))
               ;; Tab cells
               (loop for k from 0 below (- end start)
                     for idx = (+ start k)
                     for tab = (nth idx tabs)
                     for cell-w = (aref widths k)
                     for act-p = (or (eq tab active-tab) (= idx active-idx))
                     for hov-p = (eq hover-object tab)
                     for close-hov-p = (and (consp hover-object)
                                            (eq (car hover-object) :close-tab)
                                            (eq (cdr hover-object) tab))
                     for pin-p = (firefox-tab-pinned-p tab)
                     for aud-p = (firefox-tab-audible-p tab)
                     for mut-p = (firefox-tab-muted-p tab)
                     for load-p = (firefox-tab-loading-p tab)
                     do
                       (let* ((cell-bg
                                (cond
                                  ((and act-p focused-p) (theme-active-base theme))
                                  (act-p (if litho-p (theme-well-base theme) (bevel-ramp-hi cr)))
                                  ((or hov-p close-hov-p)
                                   (mix-rgba bar-bg (theme-active-base theme) 0.22f0))
                                  (t bar-bg)))
                              (cell-fg
                                (cond
                                  ((and act-p focused-p) (bevel-ramp-fg ar))
                                  (act-p (auto-contrast-fg cell-bg))
                                  ((or hov-p close-hov-p) (auto-contrast-fg cell-bg))
                                  (t (theme-semantic-fg theme :fg :surface :chrome))))
                              (num-fg
                                (cond
                                  (act-p (mix-rgba cell-fg cell-bg 0.22f0))
                                  (t (theme-semantic-fg theme :muted :surface :chrome))))
                              (cue-fg
                                (cond
                                  (act-p cell-fg)
                                  (t (theme-semantic-fg theme :accent :surface :chrome))))
                              (ok-cue-fg
                                (cond
                                  (act-p cell-fg)
                                  (t (theme-semantic-fg theme :ok :surface :chrome))))
                              (accent-bar
                                (cond
                                  ((and act-p focused-p litho-p)
                                   (if (/= (theme-signal-accent theme) cell-bg)
                                       (theme-signal-accent theme)
                                       (theme-well-base theme)))
                                  ((and act-p focused-p)
                                   (theme-jewel-color :web theme))
                                  (act-p (theme-hairline theme))
                                  (t 0)))
                              (show-close-p (and (not pin-p)
                                                 (or (and act-p (>= cell-w 88))
                                                     (and full-p (or hov-p close-hov-p) (>= cell-w 72)))))
                              (right-x (+ cur-x cell-w -3))
                              (cx (+ cur-x (if full-p 7 5))))
                         ;; Cell fill
                         (cond
                           ((and act-p (not litho-p))
                            (theme-paint-bevel canvas cur-x y0 cell-w inner-h cell-bg
                                               (if focused-p (bevel-ramp-hi ar) (bevel-ramp-hi cr))
                                               (if focused-p (bevel-ramp-lo ar) (bevel-ramp-lo cr))
                                               :bevel 1 :hairline-p nil :accent-top-rgba accent-bar))
                           (t
                            (canvas-fill-rect canvas cur-x y0 cell-w inner-h cell-bg)
                            (when (and act-p (/= accent-bar 0))
                              (canvas-fill-rect canvas cur-x y0 cell-w 2 accent-bar))))
                         ;; Right-edge close button [x]
                         (when show-close-p
                           (let* ((bx (- (+ cur-x cell-w) 15))
                                  (bw 13)
                                  (xcol (if close-hov-p
                                            (if act-p cell-fg (theme-semantic-fg theme :err :surface :chrome))
                                            (mix-rgba cell-fg cell-bg 0.25f0))))
                             (when close-hov-p
                               (canvas-fill-rect canvas bx (+ y0 2) bw (max 1 (- inner-h 4))
                                                 (if act-p (mix-rgba cell-bg cell-fg 0.18f0)
                                                     (theme-err-bg theme))))
                             (%draw-close-x canvas (+ bx (truncate bw 2)) cy xcol)
                             (push (make-presentation-box :x bx :y y0 :w bw :h inner-h
                                                          :object (cons :close-tab tab)
                                                          :ptype 'firefox-tab
                                                          :label (format nil "Close ~A" (display-title tab)))
                                   boxes)
                             (setf right-x (- bx 3))))
                         ;; Right-side audio / muted / loading cues
                         (cond
                           (aud-p
                            (decf right-x 10)
                            (when (> right-x (+ cx 8))
                              (%draw-audio-glyph canvas right-x cy ok-cue-fg))
                            (decf right-x 3))
                           (mut-p
                            (decf right-x 10)
                            (when (> right-x (+ cx 8))
                              (%draw-muted-glyph canvas right-x cy
                                                 (mix-rgba cell-fg cell-bg 0.35f0) cue-fg))
                            (decf right-x 3)))
                         (when load-p
                           (decf right-x 10)
                           (when (> right-x (+ cx 8))
                             (%draw-loading-glyph canvas right-x cy cue-fg))
                           (decf right-x 3))
                         ;; Left-side pin glyph + 1-based ordinal + truncated title
                         (with-canvas-clip (canvas cur-x y0 (max 1 (- cell-w 1)) inner-h)
                           (when pin-p
                             (%draw-pin-glyph canvas cx cy cue-fg)
                             (incf cx 8))
                           (let* ((num-str (format nil "~D:" (1+ idx)))
                                  (num-w (measure-text num-str :font font)))
                             (canvas-draw-text canvas num-str cx text-y num-fg :font font)
                             (incf cx (+ num-w 2)))
                           (let ((title-room (- right-x cx)))
                             (when (> title-room 10)
                               (let ((fit (%fit-text-px (display-title tab) title-room font)))
                                 (canvas-draw-text canvas fit cx text-y cell-fg :font font)))))
                         ;; Crisp 1px vertical divider between tabs
                         (canvas-fill-rect canvas (+ cur-x cell-w -1) (+ y0 2) 1 (max 1 (- inner-h 4)) div-col)
                         ;; Parent tab hit-box (pushed AFTER close box; we preserve close-first on hit-test)
                         (push (make-presentation-box :x cur-x :y y0 :w cell-w :h inner-h
                                                      :object tab :ptype 'firefox-tab
                                                      :label (display-title tab))
                               boxes)
                         (incf cur-x cell-w)))
               ;; Right overflow chevron (>)
               (when overflow-p
                 (let ((rx (- strip-right 16))
                       (rhov (eq hover-object :next-tab)))
                   (when (> rx cur-x)
                     (canvas-fill-rect canvas (1- rx) y0 1 inner-h div-col))
                   (when rhov
                     (canvas-fill-rect canvas rx y0 16 inner-h
                                       (mix-rgba bar-bg (theme-active-base theme) 0.22f0)))
                   (%draw-chevron canvas (+ rx 8) cy :right
                                  (theme-semantic-fg theme (if (or rhov (< end n)) :fg :muted)
                                                     :surface :chrome))
                   (push (make-presentation-box :x rx :y y0 :w 16 :h inner-h
                                                :object :next-tab :ptype 'presentation-object
                                                :label "Next Firefox Tab")
                         boxes)))))))))
    ;; Reverse so close-button boxes pushed before their parent tab come BEFORE the parent tab,
    ;; wait: close-box was pushed BEFORE tab-box, so in the reversed list close-box comes first!
    (nreverse boxes)))

;;; ---------------------------------------------------------------------------
;;; 4. Zero-Alloc Steady-State Compositor Strip Cache & Input Handlers
;;; ---------------------------------------------------------------------------

(defstruct (modeline-strip (:conc-name strip-))
  (surface-id 0 :type (unsigned-byte 64))
  (canvas nil)
  (texture generix.hal:+hal-handle-null+ :type (unsigned-byte 64))
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (sfp wm:+output-scale-fp-one+ :type (unsigned-byte 32))
  (snap-gen -1 :type fixnum)
  (config-gen -1 :type fixnum)
  (theme-gen -1 :type fixnum)
  (focused-p nil :type boolean)
  (dirty-p t :type boolean)
  (hover-box nil)
  (boxes nil :type list))

(defvar *modeline-strips* nil
  "Cached per-surface MODELINE-STRIP entries for live Firefox windows.")
(defvar *modeline-last-backend* nil
  "HAL backend owning currently allocated modeline textures.")

(defun %find-strip (sid)
  (declare (type (unsigned-byte 64) sid))
  (dolist (s *modeline-strips* nil)
    (when (= (strip-surface-id s) sid)
      (return s))))

(defun %free-strip (backend strip)
  (when (strip-canvas strip)
    (ignore-errors (destroy-rgba-canvas (strip-canvas strip)))
    (setf (strip-canvas strip) nil))
  (when (and backend (/= (strip-texture strip) generix.hal:+hal-handle-null+))
    (ignore-errors (generix.hal:backend-destroy-texture backend (strip-texture strip)))
    (setf (strip-texture strip) generix.hal:+hal-handle-null+)))

(defun firefox-modeline-cleanup (&optional backend)
  "Destroy all cached Firefox modeline canvases and textures and clear compositor quads."
  (let ((be (or backend *modeline-last-backend*
                (and session:*active-session* (session:session-backend session:*active-session*)))))
    (when session:*active-session*
      (let ((eng (session:session-engine session:*active-session*)))
        (when eng
          (dotimes (i (wm:engine-surface-count eng))
            (let ((entry (wm:engine-surface-at eng i)))
              (when (and (wm:surface-entry-active-p entry)
                         (plusp (wm:surface-entry-extra-bottom-inset entry)))
                (wm:surface-entry-remove-gpu-quad entry :firefox-modeline)
                (setf (wm:surface-entry-extra-bottom-inset entry) 0)))))))
    (dolist (s *modeline-strips*)
      (%free-strip be s))
    (setf *modeline-strips* nil
          *modeline-last-backend* nil)
    t))

(defun %surface-scale-fp (eng entry)
  (let ((out (wm:engine-find-output eng (wm:surface-entry-output-id entry))))
    (if out (wm:output-entry-scale-fp out) wm:+output-scale-fp-one+)))

(defun %strip-geometry-for-surface (eng entry strip-h)
  "Return (VALUES QUAD-X QUAD-Y QUAD-W QUAD-H EXTRA-BOTTOM-INSET) in window-local logical pixels.
Places the modeline strip flush inside the active theme's outer frame border on SSD windows
and edge-to-edge at the bottom of CSD windows, with zero gap above or below."
  (let* ((w (max 64 (wm:surface-entry-width entry)))
         (h (max 48 (wm:surface-entry-height entry)))
         (csd-p (wm:surface-client-decorated-p entry))
         (motif-p (and (not csd-p) (> (wm:engine-foreign-inset-top eng) 0)))
         (fw (if motif-p (theme-frame-border-w (active-theme)) 0))
         (ibot (if motif-p (wm:engine-foreign-inset-bottom eng) 0))
         (extra-bot (if motif-p (max 0 (- strip-h (max 0 (- ibot fw)))) strip-h))
         (qw (max 32 (- w (* 2 fw))))
         (qy (max 0 (- h fw strip-h))))
    (values fw qy qw strip-h extra-bot)))

(defun %firefox-surface-eligible-p (eng entry)
  (and (wm:surface-entry-active-p entry)
       (eq (wm:surface-entry-kind entry) :foreign)
       (eq (wm:engine-active-activity eng) (wm:surface-entry-activity entry))
       (not (wm:surface-shaded-p entry))
       (/= (wm:engine-fullscreen-surface-id eng) (wm:surface-entry-id entry))
       (firefox-surface-p entry)))

(defun firefox-modeline-sync (session &optional force)
  "Synchronize per-window Firefox modeline tab strips with compositor surfaces.
Allocates 0 bytes in steady state when no tabs, focus, geometry, or theme changed."
  (let* ((eng (session:session-engine session))
         (backend (session:session-backend session))
         (mode (firefox-tab-bar-mode))
         (strip-h (firefox-modeline-height mode))
         (tgen (theme-generation))
         (foc-id (wm:engine-focused-surface-id eng))
         (count (wm:engine-surface-count eng))
         (changed nil)
         (need-reconfigure nil))
    ;; Fast 0-B steady-state path when :HIDDEN and no cached strips exist.
    (when (and (zerop strip-h) (null *modeline-strips*))
      (return-from firefox-modeline-sync nil))
    ;; If backend changed (e.g. fresh test session), flush stale cached textures first.
    (when (and *modeline-last-backend* (not (eq *modeline-last-backend* backend)))
      (dolist (s *modeline-strips*) (%free-strip *modeline-last-backend* s))
      (setf *modeline-strips* nil))
    (setf *modeline-last-backend* backend)

    ;; 1) Sync every eligible Firefox window on the active Activity.
    (dotimes (i count)
      (let ((entry (wm:engine-surface-at eng i)))
        (when (and (wm:surface-entry-active-p entry)
                   (eq (wm:surface-entry-kind entry) :foreign)
                   (firefox-surface-p entry))
          (let* ((sid (wm:surface-entry-id entry))
                 (eligible-p (and (plusp strip-h) (%firefox-surface-eligible-p eng entry))))
            (if eligible-p
                (multiple-value-bind (qx qy qw qh extra-bot) (%strip-geometry-for-surface eng entry strip-h)
                  (unless (= (wm:surface-entry-extra-bottom-inset entry) extra-bot)
                    (setf (wm:surface-entry-extra-bottom-inset entry) extra-bot
                          need-reconfigure t
                          changed t))
                  (let* ((sfp (%surface-scale-fp eng entry))
                         (focused-p (= sid foc-id))
                         (strip (%find-strip sid)))
                    (unless strip
                      (setf strip (make-modeline-strip :surface-id sid))
                      (push strip *modeline-strips*))
                    (when (or force
                              (strip-dirty-p strip)
                              (= (strip-texture strip) generix.hal:+hal-handle-null+)
                              (/= (strip-w strip) qw)
                              (/= (strip-h strip) qh)
                              (/= (strip-x strip) qx)
                              (/= (strip-y strip) qy)
                              (/= (strip-sfp strip) sfp)
                              (/= (strip-snap-gen strip) *snapshot-generation*)
                              (/= (strip-config-gen strip) *modeline-config-generation*)
                              (/= (strip-theme-gen strip) tgen)
                              (not (eq (strip-focused-p strip) focused-p)))
                      (multiple-value-bind (c tex recreated-p)
                          (session:ensure-overlay-surface backend (strip-canvas strip)
                                                          (strip-texture strip) qw qh sfp)
                        (when recreated-p
                          (setf (strip-canvas strip) c
                                (strip-texture strip) tex)))
                      (multiple-value-bind (tabs active-tab active-idx) (%tabs-for-surface entry)
                        (let ((hov-obj (and (strip-hover-box strip)
                                            (presentation-box-object (strip-hover-box strip)))))
                          (setf (strip-boxes strip)
                                (firefox-modeline-render (strip-canvas strip) qw qh (active-theme)
                                                         :tabs tabs
                                                         :active-tab active-tab
                                                         :active-idx active-idx
                                                         :mode mode
                                                         :focused-p focused-p
                                                         :connected-p (firefox-connected-p)
                                                         :hover-object hov-obj))))
                      (session:upload-overlay-surface backend (strip-texture strip) (strip-canvas strip))
                      (wm:surface-entry-upsert-gpu-quad entry :firefox-modeline
                                                        (strip-texture strip) qx qy qw qh :visible-p t)
                      (setf (strip-x strip) qx
                            (strip-y strip) qy
                            (strip-w strip) qw
                            (strip-h strip) qh
                            (strip-sfp strip) sfp
                            (strip-snap-gen strip) *snapshot-generation*
                            (strip-config-gen strip) *modeline-config-generation*
                            (strip-theme-gen strip) tgen
                            (strip-focused-p strip) focused-p
                            (strip-dirty-p strip) nil
                            changed t))))
                ;; Not eligible (hidden, shaded, fullscreen, or inactive Activity): clear quad/inset.
                (when (plusp (wm:surface-entry-extra-bottom-inset entry))
                  (wm:surface-entry-remove-gpu-quad entry :firefox-modeline)
                  (setf (wm:surface-entry-extra-bottom-inset entry) 0
                        need-reconfigure t
                        changed t)))))))

    ;; 2) Prune cached strips for surfaces that are no longer active/eligible (0 B when all live).
    (when (and *modeline-strips*
               (or (zerop strip-h)
                   (dolist (s *modeline-strips* nil)
                     (let ((found nil))
                       (dotimes (i count)
                         (let ((e (wm:engine-surface-at eng i)))
                           (when (and (wm:surface-entry-active-p e)
                                      (= (wm:surface-entry-id e) (strip-surface-id s))
                                      (%firefox-surface-eligible-p eng e))
                             (setf found t)
                             (return))))
                       (unless found (return t))))))
      (let ((kept nil))
        (dolist (s *modeline-strips*)
          (let ((live nil))
            (when (plusp strip-h)
              (dotimes (i count)
                (let ((e (wm:engine-surface-at eng i)))
                  (when (and (wm:surface-entry-active-p e)
                             (= (wm:surface-entry-id e) (strip-surface-id s))
                             (%firefox-surface-eligible-p eng e))
                    (setf live t)
                    (return)))))
            (if live
                (push s kept)
                (progn
                  (%free-strip backend s)
                  (setf changed t)))))
        (setf *modeline-strips* kept)))

    (when need-reconfigure
      (wm:engine-reconfigure-surfaces eng))
    (when changed
      (wm:engine-mark-dirty eng))
    changed))

(defun %strip-box-at (strip lx ly)
  "Return the strip-local PRESENTATION-BOX at window-local (LX, LY), or NIL (0 B)."
  (let ((sx (- lx (strip-x strip)))
        (sy (- ly (strip-y strip))))
    (when (and (<= 0 sx) (< sx (strip-w strip))
               (<= 0 sy) (< sy (strip-h strip)))
      (dolist (box (strip-boxes strip) nil)
        (let ((bx (presentation-box-x box))
              (by (presentation-box-y box)))
          (when (and (<= bx sx) (< sx (+ bx (presentation-box-w box)))
                     (<= by sy) (< sy (+ by (presentation-box-h box))))
            (return box)))))))

(defun %modeline-hit-test (session surf lx ly)
  (declare (ignore session))
  (let ((strip (%find-strip (wm:surface-entry-id surf))))
    (when strip
      (%strip-box-at strip lx ly))))

(defun %modeline-hover (session surf lx ly)
  (declare (ignore session))
  (let ((changed nil)
        (target-sid (if (and surf (eq (wm:surface-entry-kind surf) :foreign))
                        (wm:surface-entry-id surf)
                        0)))
    (dolist (s *modeline-strips*)
      (let ((new-box (when (and (/= target-sid 0) (= (strip-surface-id s) target-sid))
                       (%strip-box-at s lx ly))))
        (unless (eq new-box (strip-hover-box s))
          (setf (strip-hover-box s) new-box
                (strip-dirty-p s) t
                changed t))))
    changed))

(defun %modeline-click (session surf lx ly button mods)
  (declare (ignore session))
  (let ((strip (%find-strip (wm:surface-entry-id surf))))
    (unless strip (return-from %modeline-click nil))
    (let ((sx (- lx (strip-x strip)))
          (sy (- ly (strip-y strip))))
      (unless (and (<= 0 sx) (< sx (strip-w strip))
                   (<= 0 sy) (< sy (strip-h strip)))
        (return-from %modeline-click nil))
      (let* ((box (%strip-box-at strip lx ly))
             (obj (and box (presentation-box-object box)))
             (shift-p (logbitp 0 (or mods 0))))
        (cond
          ((null obj) t)
          ((eq obj :meta-run-tabs)
           (if (= button 272)
               (firefox-open-meta-run "tabs" "")
               (invoke-command 'open-firefox-bridge nil))
           t)
          ((eq obj :new-tab)
           (when (= button 272) (firefox-open-meta-run "open-new" ""))
           t)
          ((and (consp obj) (eq (car obj) :detach-tab))
           (when (= button 272)
             (firefox-detach-tab (cdr obj)))
           t)
          ((eq obj :cycle-mode)
           (when (= button 272) (firefox-cycle-tab-bar-mode nil))
           t)
          ((eq obj :prev-tab)
           (when (= button 272) (firefox-tab-prev nil))
           t)
          ((eq obj :next-tab)
           (when (= button 272) (firefox-tab-next nil))
           t)
          ((and (consp obj) (eq (car obj) :close-tab))
           (when (member button '(272 274))
             (firefox-close-tab (cdr obj)))
           t)
          ((typep obj 'firefox-tab)
           (case button
             (272 (if shift-p
                      (firefox-detach-tab obj)
                      (firefox-focus-tab obj)))
             (274 (firefox-close-tab obj))
             (273 (firefox-toggle-pin obj)))
           t)
          (t t))))))

(defun %modeline-scroll (session surf lx ly delta)
  (declare (ignore session))
  (let ((strip (%find-strip (wm:surface-entry-id surf))))
    (when strip
      (let ((sx (- lx (strip-x strip)))
            (sy (- ly (strip-y strip))))
        (when (and (<= 0 sx) (< sx (strip-w strip))
                   (<= 0 sy) (< sy (strip-h strip))
                   (not (zerop delta)))
          (if (minusp delta)
              (firefox-tab-prev nil)
              (firefox-tab-next nil))
          t)))))

(session:register-foreign-strip-provider
 :firefox-modeline
 :sync-fn 'firefox-modeline-sync
 :hit-test-fn '%modeline-hit-test
 :hover-fn '%modeline-hover
 :click-fn '%modeline-click
 :scroll-fn '%modeline-scroll)
