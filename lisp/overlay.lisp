(in-package #:generix.overlay)

;;; ---------------------------------------------------------------------------
;;; Interactive Bottom-HUD State (Legacy M1 HUD — Canvas primitives in generix.canvas)
;;; ---------------------------------------------------------------------------

(defclass hud-state ()
  ((hit-boxes          :initarg :hit-boxes          :initform nil :accessor hud-hit-boxes)
   (hovered-box        :initarg :hovered-box        :initform nil :accessor hud-hovered-box)
   (inspected-object   :initarg :inspected-object   :initform nil :accessor hud-inspected-object)
   (inspected-type     :initarg :inspected-type     :initform nil :accessor hud-inspected-type)
   (right-tab          :initarg :right-tab          :initform :inspector :accessor hud-right-tab)
   (probe-mode-p       :initarg :probe-mode-p       :initform nil :accessor hud-probe-mode-p)
   (listener-focused-p :initarg :listener-focused-p :initform nil :accessor hud-listener-focused-p)
   (input-buffer       :initarg :input-buffer       :initform ""  :accessor hud-input-buffer)
   (splice-table       :initarg :splice-table       :initform (make-hash-table :test #'eql) :accessor hud-splice-table)
   (next-splice-id     :initarg :next-splice-id     :initform 0   :accessor hud-next-splice-id)
   (history            :initarg :history            :initform nil :accessor hud-history)
   (last-action        :initarg :last-action
                       :initform "Ready. Click CL-USER> prompt to type, or click any presentation pill."
                       :accessor hud-last-action)
   (dirty-p            :initarg :dirty-p            :initform t   :accessor hud-dirty-p)
   (draw-cursor-p      :initarg :draw-cursor-p      :initform nil :accessor hud-draw-cursor-p))
  (:documentation "CLOS HUD state (live-migratable across hot reloads)."))

(defun make-hud-state (&rest initargs)
  (apply #'make-instance 'hud-state initargs))

(defun hud-push-history (hud input output-label &key objects error-p)
  (push (make-listener-entry :input input
                             :output-label output-label
                             :objects objects
                             :error-p error-p)
        (hud-history hud))
  (when (> (length (hud-history hud)) 12)
    (setf (hud-history hud) (subseq (hud-history hud) 0 12)))
  (setf (hud-dirty-p hud) t))

(defparameter *hud-splice-table-limit* 128
  "Maximum number of spliced objects retained in HUD-SPLICE-TABLE.")

(defun %trim-hud-splice-table (table latest-id &optional (limit *hud-splice-table-limit*))
  (when (and (integerp limit) (> limit 0) (> (hash-table-count table) limit))
    (let ((oldest (- latest-id limit)))
      (when (plusp oldest)
        (remhash oldest table)))
    (when (> (hash-table-count table) limit)
      (let ((keys nil))
        (maphash (lambda (k v)
                   (declare (ignore v))
                   (when (integerp k) (push k keys)))
                 table)
        (setf keys (sort keys #'<))
        (loop for k in keys
              repeat (- (hash-table-count table) limit)
              do (remhash k table))))))

(defun hud-splice-presentation (hud obj label)
  "Splice live Lisp object OBJ into the active Listener input buffer via (%OBJ N)."
  (let ((sid (incf (hud-next-splice-id hud)))
        (table (hud-splice-table hud)))
    (setf (gethash sid table) obj)
    (%trim-hud-splice-table table sid)
    (setf (hud-input-buffer hud)
          (concatenate 'string (hud-input-buffer hud)
                       (format nil "(%obj ~D)" sid))
          (hud-last-action hud) (format nil "Spliced ~A as (%obj ~D)" label sid)
          (hud-dirty-p hud) t)
    sid))

(defun hud-hit-test (hud sx sy)
  "Return the PRESENTATION-BOX under screen coordinates (SX, SY), or NIL."
  (let ((ix (truncate sx))
        (iy (truncate sy)))
    (dolist (b (hud-hit-boxes hud))
      (when (and (>= ix (presentation-box-x b))
                 (< ix (+ (presentation-box-x b) (presentation-box-w b)))
                 (>= iy (presentation-box-y b))
                 (< iy (+ (presentation-box-y b) (presentation-box-h b))))
        (return-from hud-hit-test b)))
    nil))

(defun hud-find-box-for-object (hud obj)
  (find obj (hud-hit-boxes hud) :key #'presentation-box-object :test #'eq))

(defun hud-find-box-by-label (hud label)
  (find label (hud-hit-boxes hud) :key #'presentation-box-label :test #'string=))

(defun hud-handle-pointer-motion (hud engine sx sy)
  "Update hovered presentation and highlight its live Wayland surface if applicable."
  (let* ((box (hud-hit-test hud sx sy))
         (prev (hud-hovered-box hud))
         (changed (not (eq box prev))))
    (setf (hud-hovered-box hud) box)
    (let ((new-hl
            (cond
              ((and box (eq (presentation-box-ptype box) 'desktop-window)
                    (typep (presentation-box-object box) 'surface-entry))
               (surface-entry-id (presentation-box-object box)))
              ((hud-probe-mode-p hud)
               (let ((surf (engine-surface-at-point engine sx sy)))
                 (if surf (surface-entry-id surf) +hal-handle-null+)))
              (t +hal-handle-null+))))
      (when (/= new-hl (engine-highlighted-surface-id engine))
        (setf (engine-highlighted-surface-id engine) new-hl
              changed t)
        (engine-mark-dirty engine)))
    (when (or changed (hud-draw-cursor-p hud))
      (setf (hud-dirty-p hud) t))
    box))

(defun hud-handle-click (hud engine sx sy)
  "Handle left-click at screen coordinates (SX, SY) on HUD pills or live windows."
  (let ((box (hud-hit-test hud sx sy)))
    (cond
      (box
       (cond
         ;; Actionable UI pill (tabs, buttons, prompt box, context commands)
         ((functionp (presentation-box-action-fn box))
          (funcall (presentation-box-action-fn box) hud engine))
         ;; Splicing mode: Listener focused with partial expression -> splice live object!
         ((and (hud-listener-focused-p hud)
               (> (length (hud-input-buffer hud)) 0)
               (presentation-box-object box))
          (hud-splice-presentation hud
                                   (presentation-box-object box)
                                   (presentation-box-label box)))
         ;; Inspect / focus DESKTOP-WINDOW
         ((and (eq (presentation-box-ptype box) 'desktop-window)
               (typep (presentation-box-object box) 'surface-entry))
          (let ((entry (presentation-box-object box)))
            (setf (hud-inspected-object hud) entry
                  (hud-inspected-type hud) 'desktop-window
                  (hud-right-tab hud) :inspector
                  (engine-focused-surface-id engine) (surface-entry-id entry)
                  (hud-last-action hud)
                  (format nil "> (INSPECT-WINDOW #<DESKTOP-WINDOW ~X ~S>)"
                          (surface-entry-id entry) (surface-entry-title entry)))
            (backend-focus-surface (engine-backend engine) 0 (surface-entry-id entry))))
         ;; Inspect any other presentation object (setting, protocol, worker, result)
         ((presentation-box-object box)
          (setf (hud-inspected-object hud) (presentation-box-object box)
                (hud-inspected-type hud) (presentation-box-ptype box)
                (hud-right-tab hud) :inspector
                (hud-last-action hud)
                (format nil "> (INSPECT ~A)" (presentation-box-label box)))))
       (setf (hud-dirty-p hud) t)
       box)
      ;; Click outside HUD: Visual Probe OR Click-to-Focus on real Wayland window!
      (t
       (let ((surf (engine-surface-at-point engine sx sy)))
         (when surf
           (cond
             ((hud-probe-mode-p hud)
              (setf (hud-probe-mode-p hud) nil
                    (hud-listener-focused-p hud) nil
                    (hud-inspected-object hud) surf
                    (hud-inspected-type hud) 'desktop-window
                    (hud-right-tab hud) :inspector
                    (engine-highlighted-surface-id engine) (surface-entry-id surf)
                    (hud-last-action hud)
                    (format nil "PROBED #<DESKTOP-WINDOW ~X ~S at (~D,~D) ~Dx~D>"
                            (surface-entry-id surf) (surface-entry-title surf)
                            (surface-entry-x surf) (surface-entry-y surf)
                            (surface-entry-width surf) (surface-entry-height surf))
                    (hud-dirty-p hud) t)
              (backend-set-input-grab (engine-backend engine) +hal-grab-none+))
             (t
              (setf (hud-listener-focused-p hud) nil
                    (engine-focused-surface-id engine) (surface-entry-id surf)
                    (hud-dirty-p hud) t)
              (backend-set-input-grab (engine-backend engine) +hal-grab-none+)
              (backend-focus-surface (engine-backend engine) 0 (surface-entry-id surf))))))
       nil))))

;;; ---------------------------------------------------------------------------
;;; Symbolics-Inspired Genera HUD: Listener + Inspector + Doc Examiner + Workers
;;; ---------------------------------------------------------------------------

(defun render-genera-hud (canvas engine &key (display-name "") hud)
  "Render the interactive Presentation Listener (left), tabbed Object Inspector /
Document Examiner / Worker Monitor (right), and Context Discovery bar (bottom)
using the active Motif/CDE theme tokens."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (chrome-base (bevel-ramp-base cr))
         (chrome-hi (bevel-ramp-hi cr))
         (chrome-lo (bevel-ramp-lo cr))
         (chrome-fg (bevel-ramp-fg cr))
         (active-base (bevel-ramp-base ar))
         (well-bg (theme-well-base th))
         (well-dim (theme-well-dim-bg th))
         (well-fg (theme-well-fg th))
         (gutter-bg (theme-gutter-bg th))
         (cur-bg (theme-cur-line-bg th))
         (muted-fg (theme-muted-fg th))
         (ok-fg (theme-ok-fg th))
         (warn-fg (theme-warn-fg th))
         (err-fg (theme-err-fg th))
         (kw-fg (theme-syn-kw th))
         (def-fg (theme-syn-def th))
         (warn-bg (theme-warn-bg th))
         (err-bg (theme-err-bg th))
         (warn-ink (auto-contrast-fg warn-bg))
         (err-ink (auto-contrast-fg err-bg))
         (hairline (theme-hairline th))
         (ov-rect (engine-overlay-rect engine))
         (ox (truncate (aref ov-rect 0)))
         (oy (truncate (aref ov-rect 1)))
         (hook (engine-layout-hook engine))
         (tripped (guarded-hook-tripped-p hook))
         (probe-p (and hud (hud-probe-mode-p hud)))
         (active (engine-list-active-surfaces engine))
         (split-x (truncate (* w 56) 100))
         (right-tab (if tripped :inspector (if hud (hud-right-tab hud) :inspector)))
         (hovered-obj (and hud (hud-hovered-box hud)
                           (presentation-box-object (hud-hovered-box hud))))
         (hovered-label (and hud (hud-hovered-box hud)
                             (presentation-box-label (hud-hovered-box hud))))
         (ctx-type (cond
                     ((and hud (hud-hovered-box hud)
                           (presentation-box-ptype (hud-hovered-box hud)))
                      (presentation-box-ptype (hud-hovered-box hud)))
                     ((and hud (hud-inspected-type hud))
                      (hud-inspected-type hud))
                     (t 'desktop-window)))
         (cmds (find-commands-for-type ctx-type))
         (boxes '()))
    (flet ((record-box (lx ly bw bh obj ptype label &optional action-fn)
             (when hud
               (push (make-presentation-box :x (+ ox lx) :y (+ oy ly) :w bw :h bh
                                            :object obj :ptype ptype
                                            :label label :action-fn action-fn)
                     boxes))))
      ;; Outer frame (error if hook tripped, warning if Visual Probe active, active accent normal)
      (canvas-clear canvas well-bg)
      (canvas-stroke-rect canvas 0 0 w h 2
                          (cond (tripped err-fg)
                                (probe-p warn-fg)
                                (t active-base)))

      ;; ---------------- HEADER BAR ----------------
      (theme-paint-bevel canvas 2 2 (- w 4) 30 chrome-base chrome-hi chrome-lo
                         :bevel 1 :hairline-p nil
                         :accent-top-rgba (cond (tripped err-fg)
                                                (probe-p warn-fg)
                                                (t active-base)))
      (canvas-fill-rect canvas 2 32 (- w 4) 2 hairline)
      (canvas-draw-text canvas
                        (format nil "GENERIX // SBCL ~A // ~A // ~A~A"
                                (lisp-implementation-version)
                                display-name
                                (engine-focused-layout-mode engine)
                                (if probe-p " [PROBE MODE]" ""))
                        12 8 (if probe-p (theme-chrome-warn-fg th) chrome-fg) :scale 2)

      ;; Right-aligned recessed telemetry pill
      (let* ((status-str (format nil "GC:~DB  ARENA:~DB  HOOK:~A"
                                 (engine-last-gc-bytes engine)
                                 (engine-last-arena-bytes engine)
                                 (if tripped "FALLBACK" "OK")))
             (pill-w (+ (measure-text status-str :scale 1) 18))
             (pill-x (max 12 (- w pill-w 10)))
             (pill-col (if tripped err-fg ok-fg)))
        (theme-paint-bevel canvas pill-x 6 pill-w 20 well-bg chrome-hi chrome-lo
                           :bevel 1 :sunken-p t :hairline-p nil :sheen-p nil)
        (canvas-stroke-rect canvas pill-x 6 pill-w 20 1 pill-col)
        (canvas-draw-text canvas status-str (+ pill-x 9) 9 pill-col :scale 1))

      ;; Vertical Motif groove divider
      (canvas-draw-groove canvas split-x 34 (- h 66) :orientation :vertical
                          :hi-rgba chrome-hi :lo-rgba chrome-lo)

      ;; ---------------- LEFT PANE: Interactive Presentation Listener ----------------
      (let* ((lw (- split-x 24))
             (prompt-focused (and hud (hud-listener-focused-p hud)))
             (prompt-text (format nil "CL-USER> ~A~A"
                                  (if hud (hud-input-buffer hud) "(list-windows)")
                                  (if prompt-focused "_" ""))))
        ;; Clickable prompt box
        (canvas-fill-rect canvas 10 38 (+ lw 4) 24 (if prompt-focused cur-bg gutter-bg))
        (canvas-stroke-rect canvas 10 38 (+ lw 4) 24 1 (if prompt-focused kw-fg hairline))
        (canvas-draw-text canvas (truncate-text prompt-text (max 20 (truncate lw 8)))
                          16 42 kw-fg :scale 2)
        (record-box 10 38 (+ lw 4) 24 :listener-prompt 'presentation-object "[PROMPT]"
                    (lambda (h-st eng)
                      (setf (hud-listener-focused-p h-st) t
                            (hud-last-action h-st) "Listener focused. Type expression & press Enter (click pills to splice).")
                      (backend-set-input-grab (engine-backend eng) +hal-grab-keyboard+)))

        ;; Scrollback / Live Presentations
        (let ((py 68)
              (max-y (- h 54)))
          ;; If Listener has evaluated history entries, show recent history first
          (when (and hud (hud-history hud))
            (dolist (entry (subseq (hud-history hud) 0 (min 2 (length (hud-history hud)))))
              (when (< py (- max-y 26))
                (canvas-draw-text canvas
                                  (truncate-text (format nil "> ~A" (listener-entry-input entry))
                                                 (max 20 (truncate lw 8)))
                                  14 py muted-fg :scale 1)
                (incf py 16)
                (if (listener-entry-objects entry)
                    (let ((px 18))
                      (dolist (obj-spec (listener-entry-objects entry))
                        (destructuring-bind (obj ptype lbl) obj-spec
                          (let* ((hl-p (eq obj hovered-obj))
                                 (tlbl (truncate-text lbl 38))
                                 (bw (min (- lw 12) (+ (measure-text tlbl :scale 1) 14))))
                            (when (< (+ px bw) (- split-x 8))
                              (canvas-fill-rect canvas px py bw 20 (if hl-p warn-bg well-dim))
                              (canvas-stroke-rect canvas px py bw 20 1
                                                  (cond (hl-p warn-fg)
                                                        ((eq ptype 'worker-result) ok-fg)
                                                        ((eq ptype 'desktop-setting) kw-fg)
                                                        (t def-fg)))
                              (canvas-draw-text canvas tlbl (+ px 7) (+ py 3)
                                                (if hl-p warn-ink well-fg) :scale 1)
                              (record-box px py bw 20 obj ptype tlbl)
                              (incf px (+ bw 6))))))
                      (incf py 24))
                    (progn
                      (canvas-draw-text canvas
                                        (truncate-text (listener-entry-output-label entry)
                                                       (max 20 (truncate lw 8)))
                                        18 py (if (listener-entry-error-p entry) err-fg ok-fg) :scale 1)
                      (incf py 18))))))

          ;; Always render live DESKTOP-WINDOW presentations for instant hover/click access
          (if (null active)
              (when (< py max-y)
                (canvas-draw-text canvas "  NIL ; no Wayland surfaces mapped" 14 py muted-fg :scale 1))
              (dolist (entry active)
                (when (< py (- max-y 18))
                  (let* ((hl-p (or (eq entry hovered-obj)
                                   (= (surface-entry-id entry)
                                      (engine-highlighted-surface-id engine))))
                         (foc-p (= (surface-entry-id entry) (engine-focused-surface-id engine)))
                         (raw-lbl (format nil "#<DESKTOP-WINDOW ~X ~S ~Dx~D>"
                                          (surface-entry-id entry)
                                          (surface-entry-title entry)
                                          (surface-entry-width entry)
                                          (surface-entry-height entry)))
                         (label (truncate-text raw-lbl (max 20 (truncate (- lw 18) 8))))
                         (box-w (min lw (+ (measure-text label :scale 1) 18)))
                         (bg-col (cond (hl-p warn-bg)
                                       (foc-p cur-bg)
                                       (t well-dim)))
                         (bd-col (cond (hl-p warn-fg)
                                       (foc-p kw-fg)
                                       (t def-fg)))
                         (fg-col (if hl-p warn-ink well-fg)))
                    (canvas-fill-rect canvas 14 py box-w 22 bg-col)
                    (canvas-stroke-rect canvas 14 py box-w 22 (if hl-p 2 1) bd-col)
                    (canvas-draw-text canvas label 22 (+ py 4) fg-col :scale 1)
                    (record-box 14 py box-w 22 entry 'desktop-window label)
                    (incf py 26))))))

        ;; Action echo line at bottom of Listener pane
        (when hud
          (let ((echo (truncate-text (hud-last-action hud) (max 20 (truncate lw 8)))))
            (canvas-draw-text canvas echo 12 (- h 49) ok-fg :scale 1))))

      ;; ---------------- RIGHT PANE: Tabs + Inspector / Docs / Workers ----------------
      (let ((ix (+ split-x 10))
            (iw (- w split-x 20)))
        ;; Tab header row: [INSPECTOR] [DOCS] [WORKERS]
        (let ((tx ix))
          (dolist (tab-spec '((:inspector "[INSPECTOR]")
                              (:docs      "[DOCS]")
                              (:workers   "[WORKERS]")))
            (destructuring-bind (tkey tlbl) tab-spec
              (let* ((active-tab (eq right-tab tkey))
                     (hl (equal hovered-label tlbl))
                     (tw (+ (measure-text tlbl :scale 1) 14))
                     (tab-ramp (if (or active-tab hl) ar cr)))
                (theme-paint-bevel canvas tx 38 tw 20
                                   (bevel-ramp-base tab-ramp) (bevel-ramp-hi tab-ramp) (bevel-ramp-lo tab-ramp)
                                   :bevel 1 :sunken-p active-tab :hairline-p nil)
                (canvas-draw-text canvas tlbl (+ tx 7) 41
                                  (bevel-ramp-fg tab-ramp) :scale 1)
                (record-box tx 38 tw 20 tkey 'presentation-object tlbl
                            (lambda (h-st eng)
                              (declare (ignore eng))
                              (setf (hud-right-tab h-st) tkey
                                    (hud-last-action h-st) (format nil "Switched right pane -> ~A" tkey))))
                (incf tx (+ tw 6))))))

        ;; Right pane body
        (let ((by 64))
          (cond
            ;; 1) FAULT RECOVERY INSPECTOR (overrides when circuit breaker tripped)
            (tripped
             (canvas-fill-rect canvas (- ix 2) by (+ iw 2) (- h by 36) err-bg)
             (canvas-stroke-rect canvas (- ix 2) by (+ iw 2) (- h by 36) 1 err-fg)
             (canvas-draw-text canvas "FAULT RECOVERY INSPECTOR" (+ ix 4) (+ by 6) err-fg :scale 1)
             (canvas-draw-text canvas (format nil "HOOK: ~S (FAULTS: ~D)  ROLLBACK: LAST-GOOD"
                                              (guarded-hook-name hook)
                                              (guarded-hook-fault-count hook))
                               (+ ix 4) (+ by 24) err-ink :scale 1)
             (canvas-draw-text canvas
                               (truncate-text (format nil "ERR: ~A"
                                                      (guarded-hook-last-condition-message hook))
                                              (max 20 (truncate iw 8)))
                               (+ ix 4) (+ by 42) err-ink :scale 1)
             (let* ((btn-lbl "[RESET-HOOK]")
                    (bw (+ (measure-text btn-lbl :scale 1) 16))
                    (hl (equal hovered-label btn-lbl))
                    (br (if hl ar cr)))
               (theme-paint-bevel canvas (+ ix 4) (+ by 66) bw 22
                                  (bevel-ramp-base br) (bevel-ramp-hi br) (bevel-ramp-lo br)
                                  :bevel 1 :sunken-p hl :hairline-p nil)
               (canvas-draw-text canvas btn-lbl (+ ix 12) (+ by 70) (bevel-ramp-fg br) :scale 1)
               (record-box (+ ix 4) (+ by 66) bw 22 hook 'presentation-object btn-lbl
                           (lambda (h-st eng)
                             (reset-guarded-hook (engine-layout-hook eng))
                             (setf (hud-last-action h-st) "> (RESET-GUARDED-HOOK :LAYOUT-FRAME)")))))

            ;; 2) DOCUMENT EXAMINER TAB (Option B)
            ((eq right-tab :docs)
             (let ((dy by))
               (canvas-draw-text canvas "LIVE DOCUMENT EXAMINER" ix dy warn-fg :scale 1)
               (incf dy 18)
               ;; Protocols
               (dolist (p (list-protocols))
                 (multiple-value-bind (ok missing)
                     (protocol-compliance-report (protocol-name p) 'c-hal-backend)
                   (let* ((lbl (format nil "PROTOCOL ~A (~D ops, ~A)"
                                       (protocol-name p) (length (protocol-operations p))
                                       (if (and ok (null missing)) "100% OK" "PARTIAL")))
                          (bw (min iw (+ (measure-text lbl :scale 1) 12))))
                     (canvas-fill-rect canvas ix dy bw 18 well-dim)
                     (canvas-stroke-rect canvas ix dy bw 18 1 kw-fg)
                     (canvas-draw-text canvas (truncate-text lbl (truncate iw 8)) (+ ix 6) (+ dy 2) well-fg :scale 1)
                     (record-box ix dy bw 18 p 'desktop-protocol lbl)
                     (incf dy 22))))
               ;; Live Settings (clickable to inspect/tweak!)
               (dolist (s (list-settings))
                 (when (< dy (- h 46))
                   (let* ((lbl (format nil "SETTING ~S = ~S (by ~S)"
                                       (setting-name s) (setting-display-value s)
                                       (setting-modified-by s)))
                          (bw (min iw (+ (measure-text lbl :scale 1) 12))))
                     (canvas-fill-rect canvas ix dy bw 18 gutter-bg)
                     (canvas-stroke-rect canvas ix dy bw 18 1 ok-fg)
                     (canvas-draw-text canvas (truncate-text lbl (truncate iw 8)) (+ ix 6) (+ dy 2) well-fg :scale 1)
                     (record-box ix dy bw 18 s 'desktop-setting lbl)
                     (incf dy 22))))
               ;; Summary footer
               (when (< dy (- h 38))
                 (canvas-draw-text canvas
                                   (format nil "COMMANDS: ~D  PTYPES: ~D  (click any item to inspect)"
                                           (length (list-commands))
                                           (length (list-presentation-types)))
                                   ix dy muted-fg :scale 1))))

            ;; 3) WORKERS TAB (Option C: Layer 2 Out-of-Core SBCL Images)
            ((eq right-tab :workers)
             (let ((wy by)
                   (ws (list-workers)))
               (canvas-draw-text canvas "LAYER 2 ISOLATED SBCL WORKERS" ix wy ok-fg :scale 1)
               (incf wy 18)
               (if (null ws)
                   (canvas-draw-text canvas "No active worker images. Run (spawn-worker \"bg\") in Listener."
                                     ix wy muted-fg :scale 1)
                   (dolist (wk ws)
                     (when (< wy (- h 52))
                       (let* ((st (worker-status wk))
                              (col (case st
                                     (:ready ok-fg)
                                     (:busy warn-fg)
                                     (t err-fg)))
                              (lbl (format nil "WORKER ~S pid=~D ~DMB ~A jobs=~D"
                                           (worker-name wk) (worker-pid wk)
                                           (worker-memory-mb wk) st (worker-job-count wk)))
                              (kw 54)
                              (bw (max 80 (- iw kw 6))))
                         (canvas-fill-rect canvas ix wy bw 20 well-dim)
                         (canvas-stroke-rect canvas ix wy bw 20 1 col)
                         (canvas-draw-text canvas (truncate-text lbl (max 12 (truncate (- bw 10) 8)))
                                           (+ ix 6) (+ wy 3) col :scale 1)
                         (record-box ix wy bw 20 wk 'worker-handle lbl)
                         ;; Clickable [KILL] button when worker is alive
                         (when (member st '(:ready :busy))
                           (let ((kx (+ ix bw 6)))
                             (canvas-fill-rect canvas kx wy kw 20 err-bg)
                             (canvas-stroke-rect canvas kx wy kw 20 1 err-fg)
                             (canvas-draw-text canvas "[KILL]" (+ kx 4) (+ wy 3) err-fg :scale 1)
                             (record-box kx wy kw 20 wk 'presentation-object
                                         (format nil "[KILL:~A]" (worker-name wk))
                                         (lambda (h-st eng)
                                           (declare (ignore eng))
                                           (kill-worker wk)
                                           (setf (hud-last-action h-st)
                                                 (format nil "> (KILL-WORKER ~S) -> SIGKILL sent; core untouched"
                                                         (worker-name wk)))))))
                         (incf wy 24)))))))

            ;; 4) OBJECT INSPECTOR TAB
            ((and hud (typep (hud-inspected-object hud) 'surface-entry))
             (let ((obj (hud-inspected-object hud)))
               (canvas-draw-text canvas "OBJECT INSPECTOR [DESKTOP-WINDOW]" ix by def-fg :scale 1)
               (canvas-draw-text canvas (format nil "HANDLE: 0x~X   POS: (~D,~D) ~Dx~D"
                                                (surface-entry-id obj)
                                                (surface-entry-x obj) (surface-entry-y obj)
                                                (surface-entry-width obj) (surface-entry-height obj))
                                 ix (+ by 18) well-fg :scale 1)
               (canvas-draw-text canvas (truncate-text (format nil "APP-ID: ~S   TITLE: ~S"
                                                               (surface-entry-app-id obj)
                                                               (surface-entry-title obj))
                                                       (max 16 (truncate iw 8)))
                                 ix (+ by 34) well-fg :scale 1)
               (canvas-draw-text canvas (format nil "FOCUSED: ~A   GAP: ~Dpx"
                                                (if (= (surface-entry-id obj)
                                                       (engine-focused-surface-id engine))
                                                    "T" "NIL")
                                                (truncate (engine-window-gap engine)))
                                 ix (+ by 50) kw-fg :scale 1)
               (let* ((next-mode (if (eq (engine-focused-layout-mode engine) :bsp) :tabbed :bsp))
                      (btn-lbl (format nil "[LAYOUT -> ~A]" next-mode))
                      (bw (+ (measure-text btn-lbl :scale 1) 16))
                      (hl (equal hovered-label btn-lbl))
                      (br (if hl ar cr)))
                 (theme-paint-bevel canvas ix (+ by 72) bw 22
                                    (bevel-ramp-base br) (bevel-ramp-hi br) (bevel-ramp-lo br)
                                    :bevel 1 :sunken-p hl :hairline-p nil)
                 (canvas-draw-text canvas btn-lbl (+ ix 8) (+ by 76) (bevel-ramp-fg br) :scale 1)
                 (record-box ix (+ by 72) bw 22 next-mode 'presentation-object btn-lbl
                             (lambda (h-st eng)
                               (let ((id (generix.tier1::new-window-output-id eng)))
                                 (if (engine-output-layout-override eng id)
                                     (engine-set-output-layout-mode eng id next-mode)
                                     (engine-set-layout-mode eng next-mode)))
                               (setf (hud-last-action h-st)
                                     (format nil "> (ENGINE-SET-LAYOUT-MODE ~S)" next-mode)))))))

            ((and hud (typep (hud-inspected-object hud) 'setting-descriptor))
             (let* ((s (hud-inspected-object hud))
                    (sname (setting-name s))
                    (val (setting-display-value s)))
               (canvas-draw-text canvas (format nil "SETTING INSPECTOR [~S]" sname) ix by kw-fg :scale 1)
               (canvas-draw-text canvas (format nil "VALUE: ~S  (DEFAULT: ~S, BY: ~S)"
                                                val (setting-display-value s :default-p t) (setting-modified-by s))
                                 ix (+ by 18) well-fg :scale 1)
               (canvas-draw-text canvas (truncate-text (setting-documentation s) (max 16 (truncate iw 8)))
                                 ix (+ by 36) muted-fg :scale 1)
               (when (and (integerp val) (eq sname :window-gap))
                 (let ((b1 "[GAP +8]") (b2 "[GAP -8]"))
                   (theme-paint-bevel canvas ix (+ by 60) 80 22
                                      chrome-base chrome-hi chrome-lo :bevel 1 :hairline-p nil)
                   (canvas-draw-text canvas b1 (+ ix 8) (+ by 64) chrome-fg :scale 1)
                   (record-box ix (+ by 60) 80 22 :gap-inc 'presentation-object b1
                               (lambda (h-st eng)
                                 (declare (ignore eng))
                                 (let ((nv (min 64 (+ (setting-value :window-gap) 8))))
                                   (setf (setting-value :window-gap :by :inspector) nv
                                         (hud-last-action h-st) (format nil "> (SETF (SETTING-VALUE :WINDOW-GAP) ~D)" nv)))))
                   (theme-paint-bevel canvas (+ ix 88) (+ by 60) 80 22
                                      chrome-base chrome-hi chrome-lo :bevel 1 :hairline-p nil)
                   (canvas-draw-text canvas b2 (+ ix 96) (+ by 64) chrome-fg :scale 1)
                   (record-box (+ ix 88) (+ by 60) 80 22 :gap-dec 'presentation-object b2
                               (lambda (h-st eng)
                                 (declare (ignore eng))
                                 (let ((nv (max 0 (- (setting-value :window-gap) 8))))
                                   (setf (setting-value :window-gap :by :inspector) nv
                                         (hud-last-action h-st) (format nil "> (SETF (SETTING-VALUE :WINDOW-GAP) ~D)" nv)))))))))

            ((and hud (typep (hud-inspected-object hud) 'protocol-descriptor))
             (let ((p (hud-inspected-object hud)))
               (canvas-draw-text canvas (format nil "PROTOCOL [~A]" (protocol-name p)) ix by kw-fg :scale 1)
               (canvas-draw-text canvas (truncate-text (format nil "SRC: ~A" (protocol-source-location p))
                                                       (max 16 (truncate iw 8)))
                                 ix (+ by 18) ok-fg :scale 1)
               (canvas-draw-text canvas (format nil "OPERATIONS: ~D generics" (length (protocol-operations p)))
                                 ix (+ by 36) well-fg :scale 1)))

            ((and hud (typep (hud-inspected-object hud) 'worker-eval-result))
             (let ((r (hud-inspected-object hud)))
               (canvas-draw-text canvas (format nil "WORKER RESULT [~A] (~Dms)"
                                                (worker-eval-result-worker-name r)
                                                (worker-eval-result-elapsed-ms r))
                                 ix by ok-fg :scale 1)
               (canvas-draw-text canvas (truncate-text (format nil "EXPR: ~A" (worker-eval-result-expr r))
                                                       (max 16 (truncate iw 8)))
                                 ix (+ by 18) muted-fg :scale 1)
               (canvas-draw-text canvas (truncate-text (format nil "VAL:  ~A" (worker-eval-result-value-str r))
                                                       (max 16 (truncate iw 8)))
                                 ix (+ by 36) well-fg :scale 1)))

            (t
             (canvas-draw-text canvas "OBJECT INSPECTOR" ix by muted-fg :scale 1)
             (canvas-draw-text canvas "Click any pill, or press Super+? to probe any window."
                               ix (+ by 20) well-fg :scale 1)
             (canvas-draw-text canvas (format nil "PROTOCOLS: ~D  COMMANDS: ~D  SETTINGS: ~D  WORKERS: ~D"
                                              (length (list-protocols))
                                              (length (list-commands))
                                              (length (list-settings))
                                              (length (list-workers)))
                               ix (+ by 40) kw-fg :scale 1)))))

      ;; ---------------- BOTTOM BAR: Dynamic Context Discovery ----------------
      (let ((bar-y (- h 32))
            (cx 12))
        (theme-paint-bevel canvas 2 bar-y (- w 4) 30 chrome-base chrome-hi chrome-lo
                           :bevel 1 :hairline-p nil)
        (canvas-fill-rect canvas 2 (- bar-y 1) (- w 4) 1 hairline)
        (let ((prefix (format nil "COMMANDS [~A]: " ctx-type)))
          (canvas-draw-text canvas prefix cx (+ bar-y 8) (theme-chrome-warn-fg th) :scale 1)
          (incf cx (+ (measure-text prefix :scale 1) 4)))
        (dolist (c cmds)
          (let* ((lbl (format nil "[~A (~A)]"
                              (command-name c)
                              (or (command-keybinding-hint c) "-")))
                 (cw (+ (measure-text lbl :scale 1) 12)))
            (when (< (+ cx cw) (- w 8))
              (let* ((hl (equal hovered-label lbl))
                     (br (if hl ar cr)))
                (theme-paint-bevel canvas cx (+ bar-y 5) cw 20
                                   (bevel-ramp-base br) (bevel-ramp-hi br) (bevel-ramp-lo br)
                                   :bevel 1 :sunken-p hl :hairline-p nil)
                (canvas-draw-text canvas lbl (+ cx 6) (+ bar-y 8) (bevel-ramp-fg br) :scale 1)
                (record-box cx (+ bar-y 5) cw 20 c 'desktop-command lbl
                            (lambda (h-st eng)
                              (let ((target (or (hud-inspected-object h-st)
                                                (first (engine-list-active-surfaces eng)))))
                                (when target
                                  (ignore-errors (invoke-command (command-name c) target))
                                  (setf (hud-last-action h-st)
                                        (format nil "> (~A ~S)" (command-name c)
                                                (if (typep target 'surface-entry)
                                                    (surface-entry-title target)
                                                    target))))))))
              (incf cx (+ cw 6))))))

      ;; Optional crisp pointer crosshair indicator inside HUD
      (when (and hud (hud-draw-cursor-p hud))
        (let ((lx (- (truncate (engine-pointer-x engine)) ox))
              (ly (- (truncate (engine-pointer-y engine)) oy)))
          (when (and (>= lx 0) (< lx w) (>= ly 0) (< ly h))
            (canvas-fill-rect canvas (- lx 6) ly 13 2 well-fg)
            (canvas-fill-rect canvas lx (- ly 6) 2 13 well-fg)
            (canvas-fill-rect canvas (- lx 2) (- ly 2) 5 5 warn-fg))))

      (when hud
        (setf (hud-hit-boxes hud) (nreverse boxes)
              (hud-dirty-p hud) nil)))))
