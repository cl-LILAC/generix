;;;; Voyager native generix.ui + :gpu-ui browser window, collapsible vertical tab
;;;; rail with persistent tab groups, slim omnibox, viewport surface host,
;;;; modeless chords + Spacemacs leader, and REPL/desktop command API.

(in-package #:generix.voyager)

;;; ---------------------------------------------------------------------------
;;; Custom Zero-Alloc Vertical Tab Rail Widget (Groups + Tabs)
;;; ---------------------------------------------------------------------------

(defclass voyager-tab-rail (ui-node)
  ((app        :initarg :app :accessor rail-app)
   (scroll-y   :initform 0   :accessor rail-scroll-y)
   (hit-rows   :initform nil :accessor rail-hit-rows))
  (:documentation "Collapsible vertical tab rail rendering persistent tab groups and tab rows."))

(defmethod ui-measure ((node voyager-tab-rail) avail-w avail-h)
  (let ((app (rail-app node)))
    (cond
      ((or (slot-value app 'zen-p) (not (slot-value app 'rail-visible-p)))
       (values 0 avail-h))
      (t (values (min avail-w (slot-value app 'rail-width)) avail-h)))))

(defun %truncate-label (s max-chars)
  (if (and (stringp s) (> (length s) max-chars) (> max-chars 3))
      (concatenate 'string (subseq s 0 (- max-chars 1)) "…")
      (or s "")))

(defmethod ui-render ((node voyager-tab-rail) canvas theme root)
  (let* ((app (rail-app node))
         (x (ui-draw-x node root)) (y (ui-draw-y node root))
         (ox (- x (ui-x node))) (oy (- y (ui-y node)))
         (w (ui-w node)) (h (ui-h node)))
    (when (<= w 4) (return-from ui-render nil))
    (setf (rail-hit-rows node) nil)
    (let* ((ramp (theme-chrome-ramp theme))
           (bg (bevel-ramp-base ramp))
           (hi (bevel-ramp-hi ramp))
           (lo (bevel-ramp-lo ramp))
           (well (theme-well-base theme))
           (fg (theme-semantic-fg theme :fg :surface :chrome))
           (muted (theme-chrome-muted-fg theme))
           (accent (theme-chrome-accent-fg theme))
           (ok-fg (theme-chrome-ok-fg theme))
           (warn-fg (theme-chrome-warn-fg theme))
           (err-fg (theme-chrome-err-fg theme))
           (hair (theme-hairline theme))
           (active-tab (slot-value app 'active-tab))
           (cy (+ y 6 (- (rail-scroll-y node))))
           (max-chars (max 8 (truncate (- w 52) 7))))
      (canvas-fill-rect canvas x y w h bg)
      (canvas-fill-rect canvas (+ x w -1) y 1 h hair)
      ;; Header row: VOYAGER + quick buttons (+Tab, +Grp)
      (canvas-draw-text canvas
                        (if (voyager-reform-profile-p) "VOYAGER [REFORM]" "VOYAGER")
                        (+ x 8) (+ y 8) muted :font :mono-small)
      (let ((bt-x (+ x w -52)))
        (paint-bevel canvas bt-x (+ y 5) 22 18 bg hi lo :bevel 1)
        (canvas-draw-text canvas "+" (+ bt-x 7) (+ y 7) fg :font :mono-small)
        (push (list :new-tab nil (- bt-x ox) (- (+ y 5) oy) 22 18) (rail-hit-rows node))
        (paint-bevel canvas (+ bt-x 26) (+ y 5) 22 18 bg hi lo :bevel 1)
        (canvas-draw-text canvas "G" (+ bt-x 31) (+ y 7) accent :font :mono-small)
        (push (list :new-group nil (- (+ bt-x 26) ox) (- (+ y 5) oy) 22 18) (rail-hit-rows node)))
      (canvas-fill-rect canvas (+ x 6) (+ y 27) (- w 12) 1 hair)
      (setf cy (+ y 33 (- (rail-scroll-y node))))
      (with-widget-clip (canvas x (+ y 28) w (max 0 (- h 28)))
        (dolist (grp (voyager-open-groups))
          (let ((gh 24)
                (collapsed (web-tab-group-collapsed-p grp))
                (gcount (length (web-tab-group-tabs grp))))
            (when (and (> (+ cy gh) (+ y 28)) (< cy (+ y h)))
              (canvas-fill-rect canvas (+ x 4) cy (- w 8) gh well)
              (canvas-draw-text canvas (if collapsed ">" "v") (+ x 9) (+ cy 5) accent :font :mono-small)
              (canvas-draw-text canvas
                                (%truncate-label (web-tab-group-name grp) (max 5 (- max-chars 6)))
                                (+ x 22) (+ cy 5) fg :font :mono-small)
              (canvas-draw-text canvas (format nil "~D" gcount)
                                (+ x w -58) (+ cy 5) muted :font :mono-small)
              ;; Group Close (_) = hide & unload tabs while keeping URLs; Delete (x) = purge records
              (canvas-draw-text canvas "_" (+ x w -38) (+ cy 5) muted :font :mono-small)
              (canvas-draw-text canvas "x" (+ x w -20) (+ cy 5) err-fg :font :mono-small)
              (push (list :group-delete grp (- (+ x w -24) ox) (- cy oy) 18 gh) (rail-hit-rows node))
              (push (list :group-close grp (- (+ x w -42) ox) (- cy oy) 18 gh) (rail-hit-rows node))
              (push (list :group grp (- (+ x 4) ox) (- cy oy) (- w 48) gh) (rail-hit-rows node)))
            (incf cy (+ gh 3))
            (unless collapsed
              (dolist (tab (web-tab-group-tabs grp))
                (let* ((th 28)
                       (act-p (eq tab active-tab))
                       (life (web-tab-lifecycle tab)))
                  (when (and (> (+ cy th) (+ y 28)) (< cy (+ y h)))
                    (if act-p
                        (progn
                          (paint-bevel canvas (+ x 6) cy (- w 12) th bg hi lo :bevel 1)
                          (canvas-fill-rect canvas (+ x 6) cy 3 th accent))
                        (canvas-fill-rect canvas (+ x 6) cy (- w 12) th bg))
                    ;; Lifecycle dot
                    (let ((dot-c (case life
                                   (:live (if (web-tab-loading-p tab) warn-fg ok-fg))
                                   (:crashed err-fg)
                                   (otherwise muted))))
                      (canvas-fill-rect canvas (+ x 13) (+ cy 10) 6 6 dot-c))
                    (canvas-draw-text canvas
                                      (%truncate-label (web-tab-title tab) max-chars)
                                      (+ x 24) (+ cy 7)
                                      (if (eq life :hibernated) muted fg) :font :mono-small)
                    ;; Tiny JS badge / Close x
                    (unless (web-tab-js-enabled-p tab)
                      (canvas-draw-text canvas "nJS" (+ x w -40) (+ cy 7) warn-fg :font :mono-small))
                    (canvas-draw-text canvas "x" (+ x w -20) (+ cy 7) muted :font :mono-small)
                    (push (list :tab-close tab (- (+ x w -24) ox) (- cy oy) 18 th) (rail-hit-rows node))
                    (push (list :tab tab (- (+ x 6) ox) (- cy oy) (- w 30) th) (rail-hit-rows node)))
                  (incf cy (+ th 2))))
              (incf cy 4))))
        ;; Closed (archived/unloaded) groups section — click to reopen, x to delete permanently
        (let ((closed (voyager-closed-groups)))
          (when closed
            (incf cy 6)
            (when (and (> (+ cy 20) (+ y 28)) (< cy (+ y h)))
              (canvas-fill-rect canvas (+ x 6) cy (- w 12) 1 hair)
              (canvas-draw-text canvas (format nil "CLOSED (~D)" (length closed))
                                (+ x 8) (+ cy 5) muted :font :mono-small))
            (incf cy 22)
            (dolist (cg closed)
              (let ((gh 22)
                    (gcount (length (web-tab-group-tabs cg))))
                (when (and (> (+ cy gh) (+ y 28)) (< cy (+ y h)))
                  (canvas-fill-rect canvas (+ x 6) cy (- w 12) gh bg)
                  (canvas-draw-text canvas "+" (+ x 10) (+ cy 4) accent :font :mono-small)
                  (canvas-draw-text canvas
                                    (%truncate-label (web-tab-group-name cg) (max 5 (- max-chars 6)))
                                    (+ x 22) (+ cy 4) muted :font :mono-small)
                  (canvas-draw-text canvas (format nil "(~D)" gcount)
                                    (+ x w -46) (+ cy 4) muted :font :mono-small)
                  (canvas-draw-text canvas "x" (+ x w -20) (+ cy 4) err-fg :font :mono-small)
                  (push (list :group-delete cg (- (+ x w -24) ox) (- cy oy) 18 gh) (rail-hit-rows node))
                  (push (list :group-reopen cg (- (+ x 6) ox) (- cy oy) (- w 32) gh) (rail-hit-rows node)))
                (incf cy (+ gh 2)))))))))
  t)

(defmethod ui-handle-pointer ((node voyager-tab-rail) kind x y button mods)
  (declare (ignore mods))
  (when (eq kind :press)
    (let ((app (rail-app node)))
      (dolist (hit (rail-hit-rows node))
        (destructuring-bind (hkind obj hx hy hw hh) hit
          (when (and (>= x hx) (< x (+ hx hw)) (>= y hy) (< y (+ hy hh)))
            (case hkind
              (:new-tab (web-open "about:blank" :window app))
              (:new-group
               (voyager-create-group (format nil "Group ~D" (1+ (length *voyager-groups*))))
               (voyager-save-session :active-tab-id (and (slot-value app 'active-tab)
                                                         (web-tab-id (slot-value app 'active-tab))))
               (%voyager-mark-dirty app))
              (:group
               (voyager-toggle-group-collapsed obj)
               (voyager-save-session :active-tab-id (and (slot-value app 'active-tab)
                                                         (web-tab-id (slot-value app 'active-tab))))
               (%voyager-mark-dirty app))
              (:group-close
               (%voyager-close-group-ui app obj))
              (:group-reopen
               (voyager-reopen-group obj)
               (voyager-save-session :active-tab-id (and (slot-value app 'active-tab)
                                                         (web-tab-id (slot-value app 'active-tab))))
               (%voyager-mark-dirty app))
              (:group-delete
               (%voyager-delete-group-ui app obj))
              (:tab-close
               (web-close-tab obj))
              (:tab
               (if (= button 274)
                   (web-close-tab obj)
                   (web-select-tab obj :window app))))
            (return-from ui-handle-pointer t))))))
  nil)

(defmethod ui-handle-scroll ((node voyager-tab-rail) dx dy discrete)
  (declare (ignore dx))
  (let ((step (if (zerop discrete) (truncate (* dy 24)) (* discrete 32))))
    (setf (rail-scroll-y node) (max 0 (+ (rail-scroll-y node) step)))
    (ui-invalidate node)
    t))

;;; ---------------------------------------------------------------------------
;;; Embedded Web Viewport Host Widget
;;; ---------------------------------------------------------------------------

(defclass voyager-viewport-node (ui-node)
  ((app          :initarg :app :accessor vp-app)
   (tls-btn-rect :initform nil :accessor vp-tls-btn-rect))
  (:documentation "Native viewport well that attaches the active tab's HAL_OP_FOREIGN_SURFACE."))

(defmethod ui-measure ((node voyager-viewport-node) avail-w avail-h)
  (values (max 64 avail-w) (max 64 avail-h)))

(defmethod ui-render ((node voyager-viewport-node) canvas theme root)
  (let* ((app (vp-app node))
         (x (ui-draw-x node root)) (y (ui-draw-y node root))
         (lx (ui-x node)) (ly (ui-y node))
         (w (ui-w node)) (h (ui-h node))
         (tab (slot-value app 'active-tab))
         (ramp (theme-chrome-ramp theme))
         (well (theme-well-base theme))
         (fg (theme-semantic-fg theme :fg :surface :well))
         (muted (theme-semantic-fg theme :muted :surface :well))
         (accent (theme-semantic-fg theme :accent :surface :well))
         (err-fg (theme-semantic-fg theme :err :surface :well)))
    (canvas-fill-rect canvas x y w h well)
    ;; Record content-local viewport coordinates and notify WPE daemon if resized or switched tab.
    (let ((resized-p (or (/= (slot-value app 'vp-x) lx)
                         (/= (slot-value app 'vp-y) ly)
                         (/= (slot-value app 'vp-w) w)
                         (/= (slot-value app 'vp-h) h)))
          (need-send-p (and tab (eq (web-tab-lifecycle tab) :live)
                            (or (not (eql (slot-value app 'vp-sent-tab-id) (web-tab-id tab)))
                                (/= (slot-value app 'vp-sent-w) w)
                                (/= (slot-value app 'vp-sent-h) h)))))
      (setf (slot-value app 'vp-x) lx (slot-value app 'vp-y) ly
            (slot-value app 'vp-w) w (slot-value app 'vp-h) h)
      (when (and need-send-p *voyager-engine* (web-engine-connected-p *voyager-engine*))
        (setf (slot-value app 'vp-sent-tab-id) (web-tab-id tab)
              (slot-value app 'vp-sent-w) w
              (slot-value app 'vp-sent-h) h)
        (voyager-send-command *voyager-engine* :tab-resize
                              :tab (web-tab-id tab) :width w :height h :scale 1.0))
      (when resized-p
        (setf (slot-value app 'overlay-dirty-p) t)))
    ;; Sync Tier 1 embedded foreign surface slot on the host native window!
    (%voyager-sync-embedded-surface app)
    (setf (vp-tls-btn-rect node) nil)
    ;; Paint informative native state card when no live foreign surface covers the well.
    (cond
      ((null tab)
       (canvas-draw-text canvas "Voyager - Press Ctrl+T to open a tab | Super+/: keys" (+ x 24) (+ y 28) fg :font :mono))
      ((web-tab-tls-error tab)
       (let* ((te (web-tab-tls-error tab))
              (host (or (getf te :host) ""))
              (url  (or (getf te :url) (web-tab-url tab)))
              (errs (or (getf te :errors) "untrusted-certificate"))
              (ox (- x lx)) (oy (- y ly))
              (bx (+ x 24)) (by (+ y 112)) (bw 250) (bh 28))
         (canvas-draw-text canvas "TLS Certificate Warning" (+ x 24) (+ y 28) err-fg :font :mono)
         (canvas-draw-text canvas
                           (%truncate-label (format nil "Host: ~A (~A)" host errs)
                                            (max 24 (truncate (- w 48) 7)))
                           (+ x 24) (+ y 54) fg :font :mono-small)
         (canvas-draw-text canvas
                           (%truncate-label url (max 24 (truncate (- w 48) 7)))
                           (+ x 24) (+ y 78) muted :font :mono-small)
         (paint-bevel canvas bx by bw bh (bevel-ramp-base ramp)
                      (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :bevel 1)
         (canvas-fill-rect canvas bx by 3 bh accent)
         (canvas-draw-text canvas "Trust Certificate & Continue" (+ bx 14) (+ by 7) accent :font :mono-small)
         (setf (vp-tls-btn-rect node) (list (- bx ox) (- by oy) bw bh))
         (canvas-draw-text canvas "Or press Ctrl+Space t c (scoped to this host & certificate)."
                           (+ x 24) (+ y 154) muted :font :mono-small)))
      ((eq (web-tab-lifecycle tab) :hibernated)
       (canvas-draw-text canvas
                         (format nil "Tab Hibernated (0 MB WebKit RAM): ~A" (web-tab-title tab))
                         (+ x 24) (+ y 28) accent :font :mono)
       (canvas-draw-text canvas (web-tab-url tab) (+ x 24) (+ y 52) muted :font :mono-small)
       (canvas-draw-text canvas "Click viewport, press Ctrl+R to wake, or Ctrl+L for URL." (+ x 24) (+ y 78) fg :font :mono-small)
       (when *voyager-last-engine-error*
         (canvas-draw-text canvas
                           (%truncate-label (format nil "Last error: ~A" *voyager-last-engine-error*)
                                            (max 24 (truncate (- w 48) 7)))
                           (+ x 24) (+ y 104) err-fg :font :mono-small)))
      ((eq (web-tab-lifecycle tab) :crashed)
       (canvas-draw-text canvas
                         (format nil "Web Process Terminated (~A)" (or (web-tab-crash-reason tab) :crash))
                         (+ x 24) (+ y 28) err-fg :font :mono)
       (canvas-draw-text canvas (web-tab-url tab) (+ x 24) (+ y 52) muted :font :mono-small)
       (canvas-draw-text canvas "Click viewport or press Ctrl+R to reload." (+ x 24) (+ y 78) fg :font :mono-small))
      ((zerop (web-tab-surface-id tab))
       (canvas-draw-text canvas (format nil "Loading ~A..." (web-tab-url tab)) (+ x 24) (+ y 28) accent :font :mono)
       (canvas-draw-text canvas
                         (format nil "Engine: ~A (~A)"
                                 (if (and *voyager-engine* (web-engine-connected-p *voyager-engine*))
                                     (web-engine-version *voyager-engine*) "offline")
                                 (if *voyager-engine* (web-engine-mode *voyager-engine*) :none))
                         (+ x 24) (+ y 52) muted :font :mono-small)
       (when *voyager-last-engine-error*
         (canvas-draw-text canvas
                           (%truncate-label (format nil "Error: ~A" *voyager-last-engine-error*)
                                            (max 24 (truncate (- w 48) 7)))
                           (+ x 24) (+ y 78) err-fg :font :mono-small))
       (canvas-draw-text canvas "Click or press Ctrl+R to retry | Ctrl+Space: leader | Super+/: keys"
                         (+ x 24) (+ y 104) muted :font :mono-small)))
    ;; Bottom hover-URL status pill (when hovering a link)
    (when (and tab (plusp (length (web-tab-hover-url tab))))
      (let* ((hu (%truncate-label (web-tab-hover-url tab) (max 16 (truncate (- w 24) 7))))
             (pw (min (- w 16) (+ 16 (* 7 (length hu))))))
        (paint-bevel canvas (+ x 6) (+ y h -24) pw 20 (bevel-ramp-base ramp)
                     (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :bevel 1)
        (canvas-draw-text canvas hu (+ x 12) (+ y h -20) muted :font :mono-small))))
  t)

(defmethod ui-handle-pointer ((node voyager-viewport-node) kind x y button mods)
  (declare (ignore button mods))
  (when (eq kind :press)
    (let* ((app (vp-app node))
           (tab (slot-value app 'active-tab))
           (trect (vp-tls-btn-rect node)))
      (when (and tab (web-tab-tls-error tab) trect)
        (destructuring-bind (bx by bw bh) trect
          (when (and (>= x bx) (< x (+ bx bw)) (>= y by) (< y (+ by bh)))
            (web-allow-tls tab)
            (return-from ui-handle-pointer t))))
      ;; Release chrome focus so keyboard goes to the webpage (or wake/reload if needed).
      (setf (slot-value app 'chrome-focus-p) nil
            (slot-value app 'leader-active-p) nil
            (slot-value app 'hints-active-p) nil)
      (ui-focus (ui-app-root app) nil)
      (when tab
        (cond
          ((or (eq (web-tab-lifecycle tab) :hibernated)
               (not (and *voyager-engine* (web-engine-connected-p *voyager-engine*))))
           (web-wake-tab tab :window app))
          ((eq (web-tab-lifecycle tab) :crashed)
           (web-reload tab))))
      (%voyager-sync-focus app)
      t)))

;;; ---------------------------------------------------------------------------
;;; Main Voyager Native Application Class
;;; ---------------------------------------------------------------------------

(defclass voyager-app (ui-window-app)
  ((active-tab       :initform nil :accessor voyager-app-active-tab)
   (rail-visible-p   :initform t   :accessor voyager-app-rail-visible-p)
   (rail-width       :initform 224 :accessor voyager-app-rail-width)
   (zen-p            :initform nil :accessor voyager-app-zen-p)
   (chrome-focus-p   :initform t   :accessor voyager-app-chrome-focus-p)
   (find-open-p      :initform nil :accessor voyager-app-find-open-p)
   (leader-active-p  :initform nil :accessor voyager-app-leader-active-p)
   (leader-prefix    :initform nil :accessor voyager-app-leader-prefix)
   (hints-active-p   :initform nil :accessor voyager-app-hints-active-p)
   (hints-prefix     :initform ""  :accessor voyager-app-hints-prefix)
   (hint-targets     :initform nil :accessor voyager-app-hint-targets)
   (vp-x             :initform 0)
   (vp-y             :initform 0)
   (vp-w             :initform 0)
   (vp-h             :initform 0)
   (vp-sent-tab-id   :initform 0)
   (vp-sent-w        :initform 0)
   (vp-sent-h        :initform 0)
   (overlay-canvas   :initform nil)
   (overlay-tex      :initform 0)
   (overlay-w        :initform 0)
   (overlay-h        :initform 0)
   (overlay-dirty-p  :initform nil)
   ;; Retained UI widget refs
   (url-input        :initform nil :accessor voyager-url-input)
   (find-input       :initform nil :accessor voyager-find-input)
   (top-bar          :initform nil :accessor voyager-top-bar)
   (find-bar         :initform nil :accessor voyager-find-bar)
   (rail-node        :initform nil :accessor voyager-rail-node)
   (vp-node          :initform nil :accessor voyager-vp-node)
   (js-btn           :initform nil :accessor voyager-js-btn)
   (status-lbl       :initform nil :accessor voyager-status-lbl))
  (:default-initargs :title "Voyager")
  (:documentation "Native Generix Lisp-driven WPE WebKit browser window with vertical tab groups."))

(defun voyager-active-window ()
  "Return the currently active VOYAGER-APP window, or NIL."
  (first *voyager-windows*))

(defun voyager-active-tab (&optional (window (voyager-active-window)))
  "Return the active WEB-TAB of WINDOW (or the primary Voyager window)."
  (and window (slot-value window 'active-tab)))

(defun %voyager-find-native-window (app)
  (let ((s session:*active-session*))
    (when s
      (find app (session:session-native-windows s) :key #'win:native-window-app :test #'eq))))

(defun %voyager-sync-embedded-surface (app)
  (let* ((nw (%voyager-find-native-window app))
         (entry (and nw (win:window-entry nw)))
         (tab (slot-value app 'active-tab)))
    (when entry
      (multiple-value-bind (cx cy cw ch)
          (frame-content-geometry *active-theme*
                                  (wm:surface-entry-width entry)
                                  (wm:surface-entry-height entry))
        (declare (ignore cw ch))
        (if (and tab (eq (web-tab-lifecycle tab) :live)
                 (null (web-tab-tls-error tab))
                 *voyager-engine* (web-engine-connected-p *voyager-engine*)
                 (/= (web-tab-surface-id tab) hal:+hal-handle-null+))
            (wm:surface-entry-attach-foreign-surface
             entry (web-tab-surface-id tab)
             (+ cx (slot-value app 'vp-x)) (+ cy (slot-value app 'vp-y))
             (slot-value app 'vp-w) (slot-value app 'vp-h))
            (wm:surface-entry-detach-foreign-surface entry)))
      (%voyager-sync-gpu-overlay app entry))))

(defun %voyager-sync-focus (app)
  (let ((nw (%voyager-find-native-window app)))
    (when (and nw session:*active-session*)
      (ignore-errors (invoke-command 'focus-window (win:window-entry nw)))))
  (%voyager-mark-dirty app))

(defun %voyager-mark-dirty (app)
  (let ((root (ui-app-root app)))
    (when root (ui-invalidate root)))
  (let ((nw (%voyager-find-native-window app)))
    (when nw (setf (win:native-window-dirty-p nw) t))))

(defun %voyager-sync-chrome (app)
  (let ((tab (slot-value app 'active-tab))
        (uinput (voyager-url-input app))
        (jsb (voyager-js-btn app))
        (st (voyager-status-lbl app)))
    (when (and uinput tab)
      (let ((display-url (if (and (>= (length (web-tab-url tab)) 5)
                                  (string-equal (subseq (web-tab-url tab) 0 5) "data:"))
                             (format nil "data: (~A)" (web-tab-title tab))
                             (web-tab-url tab))))
        (unless (and (slot-value app 'chrome-focus-p) (plusp (length (ui-value uinput))))
          (setf (ui-value uinput) display-url))))
    (when (and jsb tab)
      (setf (ui-button-latched-p jsb) (web-tab-js-enabled-p tab)))
    (when st
      (setf (ui-label-text st)
            (if tab
                (format nil "~A | ~A | JS:~A | ~D tabs (~D live)"
                        (if (voyager-reform-profile-p) "REFORM" "DESKTOP")
                        (web-tab-lifecycle tab)
                        (if (web-tab-js-enabled-p tab) "ON" "OFF")
                        (length (voyager-all-tabs))
                        (count :live (voyager-all-tabs) :key #'web-tab-lifecycle))
                "Voyager ready")))
    (let ((nw (%voyager-find-native-window app)))
      (when (and nw tab)
        (setf (wm:surface-entry-title (win:window-entry nw))
              (format nil "Voyager — ~A" (web-tab-title tab)))))
    (%voyager-sync-embedded-surface app)
    (%voyager-mark-dirty app)))

;;; ---------------------------------------------------------------------------
;;; Engine Event Dispatch (VYGR v1 Daemon -> CLOS Tabs & Windows)
;;; ---------------------------------------------------------------------------

(defun %voyager-on-engine-event (engine ev)
  (declare (ignore engine))
  (let ((op (first ev))
        (args (rest ev)))
    (case op
      (:tab-surface-ready
       (let ((tab (voyager-find-tab (getf args :tab))))
         (when tab
           (setf (web-tab-surface-tag tab) (getf args :surface-tag)))))
      (:tab-state
       (let ((tab (voyager-find-tab (getf args :tab))))
         (when tab
           (let ((u (getf args :url))
                 (ti (getf args :title)))
             (when (and (stringp u) (plusp (length u))) (setf (web-tab-url tab) u))
             (when (and (stringp ti) (plusp (length ti))) (setf (web-tab-title tab) ti))
             (setf (web-tab-loading-p tab) (not (null (getf args :loading)))
                   (web-tab-progress tab) (float (or (getf args :progress) 0.0) 1.0f0)
                   (web-tab-can-back-p tab) (not (null (getf args :can-back)))
                   (web-tab-can-fwd-p tab) (not (null (getf args :can-fwd)))
                   (web-tab-audible-p tab) (not (null (getf args :audible)))))
           (dolist (w *voyager-windows*) (%voyager-sync-chrome w)))))
      (:tab-loaded
       (let ((tab (voyager-find-tab (getf args :tab)))
             (u (getf args :url))
             (ti (getf args :title)))
         (when (and tab (stringp u) (plusp (length u)))
           (setf (web-tab-tls-error tab) nil)
           (voyager-record-history u ti)
           (dolist (fn *after-load-hooks*) (ignore-errors (funcall fn tab u ti)))
           (%emit-conductor-event :voyager-page-loaded u ti)
           (voyager-save-session :active-tab-id (web-tab-id tab))
           (dolist (w *voyager-windows*) (%voyager-sync-embedded-surface w) (%voyager-sync-chrome w)))))
      (:tab-tls-error
       (let ((tab (voyager-find-tab (getf args :tab))))
         (when tab
           (setf (web-tab-loading-p tab) nil
                 (web-tab-tls-error tab) (list :host (or (getf args :host) "")
                                               :url (or (getf args :url) (web-tab-url tab))
                                               :errors (or (getf args :errors) "untrusted-certificate")))
           (dolist (w *voyager-windows*)
             (%voyager-sync-embedded-surface w)
             (%voyager-sync-chrome w)))))
      (:tab-hover
       (let ((tab (voyager-find-tab (getf args :tab))))
         (when tab
           (setf (web-tab-hover-url tab) (or (getf args :url) ""))
           (dolist (w *voyager-windows*) (%voyager-mark-dirty w)))))
      (:tab-popup-created
       (let* ((parent (voyager-find-tab (getf args :parent)))
              (child-id (getf args :tab))
              (url (or (getf args :url) "about:blank"))
              (gesture (not (null (getf args :user-gesture))))
              (decision (if (functionp *popup-policy-fn*)
                            (funcall *popup-policy-fn* parent url gesture)
                            :tab)))
         (if (eq decision :block)
             (voyager-send-command *voyager-engine* :tab-destroy :tab child-id)
             (let ((child (%allocate-tab-record
                           :explicit-id child-id
                           :group (and parent (web-tab-group-ref parent))
                           :url url
                           :title "Popup"
                           :lifecycle :live)))
               (setf (web-tab-surface-tag child) (getf args :surface-tag))
               (let ((w (voyager-active-window)))
                 (when w (web-select-tab child :window w)))))))
      (:tab-scheme-request
       (%route-external-scheme (getf args :scheme) (getf args :url)))
      (:tab-download-start
       (let* ((dl-id (getf args :dl))
              (name (or (getf args :suggested-name) "download"))
              (dl (make-instance 'web-download
                                 :id dl-id
                                 :url (or (getf args :url) "")
                                 :filename name
                                 :state :running))
              (default-dest (namestring (merge-pathnames (format nil "Downloads/~A" name)
                                                         (user-homedir-pathname)))))
         (push dl *voyager-downloads*)
         (multiple-value-bind (accept dest)
             (if (functionp *download-policy-fn*)
                 (funcall *download-policy-fn* dl)
                 (values t default-dest))
           (ensure-directories-exist dest)
           (setf (web-download-dest dl) dest)
           (voyager-send-command *voyager-engine* :tab-download-reply
                                 :dl dl-id :accept accept :dest dest))))
      (:tab-download-progress
       (let ((dl (find (getf args :dl) *voyager-downloads* :key #'web-download-id)))
         (when dl
           (setf (web-download-progress dl) (float (or (getf args :progress) 0.0) 1.0f0)
                 (web-download-state dl) (or (getf args :state) :running))
           (when (eq (web-download-state dl) :done)
             (%emit-conductor-event :voyager-download-finished (web-download-dest dl))
             (when session:*active-session*
               (ignore-errors
                 (notify:push-notification
                  :app-name "Voyager"
                  :summary (format nil "Downloaded: ~A" (web-download-filename dl)))))))))
      (:tab-crashed
       (let ((tab (voyager-find-tab (getf args :tab))))
         (when tab
           (setf (web-tab-lifecycle tab) :crashed
                 (web-tab-crash-reason tab) (or (getf args :reason) :crash)
                 (web-tab-surface-id tab) 0
                 (web-tab-loading-p tab) nil)
           (%emit-conductor-event :voyager-tab-crashed (web-tab-url tab))
           (dolist (w *voyager-windows*) (%voyager-sync-chrome w))))))))

;;; ---------------------------------------------------------------------------
;;; Core Browser Actions & REPL API
;;; ---------------------------------------------------------------------------

(defun %ensure-engine ()
  (or (and *voyager-engine* (web-engine-connected-p *voyager-engine*) *voyager-engine*)
      (voyager-start-engine :event-handler #'%voyager-on-engine-event)))

(defun web-wake-tab (tab &key (window (voyager-active-window)))
  "Wake a :HIBERNATED or :CRASHED WEB-TAB by creating its remote WPEWebView and navigating."
  (when (null tab) (return-from web-wake-tab nil))
  (setf (web-tab-last-active-ms tab) (%monotonic-ms))
  (let ((engine-up-p (and *voyager-engine* (web-engine-connected-p *voyager-engine*))))
    (unless (and (eq (web-tab-lifecycle tab) :live) engine-up-p)
      (let ((eng (%ensure-engine)))
        (if eng
            (let ((vw (if (and window (> (slot-value window 'vp-w) 32)) (slot-value window 'vp-w) 1280))
                  (vh (if (and window (> (slot-value window 'vp-h) 32)) (slot-value window 'vp-h) 720)))
              (setf (web-tab-lifecycle tab) :live
                    (web-tab-crash-reason tab) nil)
              (multiple-value-bind (pol rewritten) (resolve-site-policy (web-tab-url tab))
                (voyager-send-command eng :tab-create
                                      :tab (web-tab-id tab)
                                      :profile (web-tab-profile tab)
                                      :width vw :height vh :scale 1.0
                                      :js (web-tab-js-enabled-p tab)
                                      :images (web-policy-images-p pol)
                                      :autoplay (web-policy-autoplay-p pol)
                                      :ua (web-policy-user-agent pol))
                (unless (string= rewritten "about:blank")
                  (voyager-send-command eng :tab-navigate :tab (web-tab-id tab) :url rewritten)))
              ;; Enforce Reform/Desktop LRU live-tab budget!
              (voyager-enforce-live-tab-budget
               :protect-tab tab
               :hibernate-fn #'web-hibernate-tab))
            ;; Engine unavailable: stay :hibernated so retry/reload can start it later.
            (setf (web-tab-lifecycle tab) :hibernated
                  (web-tab-surface-id tab) 0)))))
  (when window (%voyager-sync-chrome window))
  tab)

(defun web-hibernate-tab (&optional (tab (voyager-active-tab)))
  "Hibernate WEB-TAB, destroying its remote WPEWebProcess (0 MB WebKit RAM) while
preserving URL, title, group membership, scroll position, and JS policy."
  (when (null tab) (return-from web-hibernate-tab nil))
  (when (and *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (voyager-send-command *voyager-engine* :tab-destroy :tab (web-tab-id tab)))
  (setf (web-tab-lifecycle tab) :hibernated
        (web-tab-surface-id tab) 0
        (web-tab-surface-tag tab) nil
        (web-tab-loading-p tab) nil)
  (dolist (w *voyager-windows*) (%voyager-sync-chrome w))
  tab)

(defun web-select-tab (tab &key (window (voyager-active-window)) focus-window-p)
  "Select WEB-TAB as the active tab of WINDOW, waking it if hibernated and pausing
rendering on the previous background live tab."
  (when (null tab) (return-from web-select-tab nil))
  (let* ((w (or window (voyager-active-window) (voyager-open-window)))
         (prev (and w (slot-value w 'active-tab))))
    (when (and prev (not (eq prev tab)) (eq (web-tab-lifecycle prev) :live)
               *voyager-engine* (web-engine-connected-p *voyager-engine*))
      (voyager-send-command *voyager-engine* :tab-set-visible :tab (web-tab-id prev) :visible nil))
    (when w
      (setf (slot-value w 'active-tab) tab
            (slot-value w 'hints-active-p) nil
            (slot-value w 'leader-active-p) nil))
    (web-wake-tab tab :window w)
    (when (and *voyager-engine* (web-engine-connected-p *voyager-engine*))
      (voyager-send-command *voyager-engine* :tab-set-visible :tab (web-tab-id tab) :visible t))
    (voyager-save-session :active-tab-id (web-tab-id tab))
    (when (and focus-window-p w)
      (let ((nw (%voyager-find-native-window w)))
        (when nw (ignore-errors (invoke-command 'focus-window (win:window-entry nw))))))
    (when w (%voyager-sync-chrome w))
    tab))

(defun web-open (url &key (window (voyager-active-window)) group (profile "default") background-p)
  "Open URL in a new Voyager WEB-TAB (creating a window if none is open)."
  (let ((tab (%allocate-tab-record :url url :group group :profile profile :lifecycle :hibernated)))
    (if background-p
        (progn
          (voyager-save-session)
          (when window (%voyager-sync-chrome window))
          tab)
        (web-select-tab tab :window window))))

(defun web-navigate (tab raw-url)
  "Navigate WEB-TAB to RAW-URL (applying omnibox resolution, *BEFORE-NAVIGATE-HOOKS*,
and per-site Desktop/Reform policy + URL rewrites)."
  (when (null tab) (return-from web-navigate nil))
  (let ((url (voyager-resolve-input-url raw-url)))
    (dolist (fn *before-navigate-hooks*)
      (let ((res (ignore-errors (funcall fn tab url))))
        (when (null res) (return-from web-navigate nil))
        (when (stringp res) (setf url res))))
    (multiple-value-bind (pol rewritten) (resolve-site-policy url)
      (setf (web-tab-url tab) rewritten
            (web-tab-tls-error tab) nil
            (web-tab-js-enabled-p tab) (web-policy-js-p pol)
            (web-tab-keep-alive-p tab) (web-policy-keep-alive-p pol))
      (if (and (eq (web-tab-lifecycle tab) :live)
               *voyager-engine* (web-engine-connected-p *voyager-engine*))
          (progn
            (voyager-send-command *voyager-engine* :tab-set-policy
                                  :tab (web-tab-id tab)
                                  :js (web-policy-js-p pol)
                                  :images (web-policy-images-p pol)
                                  :autoplay (web-policy-autoplay-p pol)
                                  :ua (web-policy-user-agent pol))
            (voyager-send-command *voyager-engine* :tab-navigate
                                  :tab (web-tab-id tab) :url rewritten))
          (web-wake-tab tab))
      (dolist (w *voyager-windows*) (%voyager-sync-chrome w))
      rewritten)))

(defun web-reload (tab &key bypass-cache-p)
  "Reload WEB-TAB (waking it cleanly if crashed or hibernated)."
  (let ((tab (or tab (voyager-active-tab))))
    (when (null tab) (return-from web-reload nil))
    (if (and (eq (web-tab-lifecycle tab) :live)
             *voyager-engine* (web-engine-connected-p *voyager-engine*))
        (voyager-send-command *voyager-engine* :tab-reload
                              :tab (web-tab-id tab) :bypass-cache bypass-cache-p)
        (web-wake-tab tab))
    tab))

(defun web-stop (&optional (tab (voyager-active-tab)))
  "Stop loading WEB-TAB."
  (when (and tab *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (voyager-send-command *voyager-engine* :tab-stop :tab (web-tab-id tab))))

(defun web-back (&optional (tab (voyager-active-tab)))
  "Navigate backward in WEB-TAB's history."
  (when (and tab *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (voyager-send-command *voyager-engine* :tab-history :tab (web-tab-id tab) :delta -1)))

(defun web-forward (&optional (tab (voyager-active-tab)))
  "Navigate forward in WEB-TAB's history."
  (when (and tab *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (voyager-send-command *voyager-engine* :tab-history :tab (web-tab-id tab) :delta 1)))

(defun web-close-tab (&optional (tab (voyager-active-tab)))
  "Close WEB-TAB, push it onto *VOYAGER-CLOSED-TABS* for undo, and destroy its remote view."
  (when (null tab) (return-from web-close-tab nil))
  (push (list :url (web-tab-url tab) :title (web-tab-title tab)
              :group (and (web-tab-group-ref tab) (web-tab-group-name (web-tab-group-ref tab))))
        *voyager-closed-tabs*)
  (when (and *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (voyager-send-command *voyager-engine* :tab-destroy :tab (web-tab-id tab)))
  (let ((grp (web-tab-group-ref tab)))
    (when grp
      (setf (web-tab-group-tabs grp) (delete tab (web-tab-group-tabs grp) :test #'eq))))
  (let ((next (first (voyager-all-tabs))))
    (dolist (w *voyager-windows*)
      (when (eq (slot-value w 'active-tab) tab)
        (setf (slot-value w 'active-tab) next))
      (%voyager-sync-chrome w)))
  (voyager-save-session)
  t)

(defun web-reopen-closed-tab ()
  "Reopen the most recently closed Voyager tab."
  (let ((snap (pop *voyager-closed-tabs*)))
    (when snap
      (web-open (getf snap :url) :group (getf snap :group)))))

(defun web-toggle-js (tab &key persist-p)
  "Toggle untrusted page JS markup on WEB-TAB; when PERSIST-P is T, save a host site rule."
  (let ((tab (or tab (voyager-active-tab))))
    (when (null tab) (return-from web-toggle-js nil))
    (let ((new-js (not (web-tab-js-enabled-p tab)))
          (host (voyager-url-host (web-tab-url tab))))
      (setf (web-tab-js-enabled-p tab) new-js)
      (when (and persist-p (plusp (length host)))
        (define-site-rule host :js-p new-js)
        (voyager-save-policy-overrides))
      (when (and *voyager-engine* (web-engine-connected-p *voyager-engine*)
                 (eq (web-tab-lifecycle tab) :live))
        (voyager-send-command *voyager-engine* :tab-set-policy :tab (web-tab-id tab) :js new-js)
        (voyager-send-command *voyager-engine* :tab-reload :tab (web-tab-id tab) :bypass-cache nil))
      (dolist (w *voyager-windows*) (%voyager-sync-chrome w))
      new-js)))

(defun web-toggle-zen (&optional (window (voyager-active-window)))
  "Toggle Zen mode on WINDOW (hiding vertical tab rail and top bar for full Reform screen height)."
  (when window
    (setf (slot-value window 'zen-p) (not (slot-value window 'zen-p)))
    (when (voyager-top-bar window)
      (setf (ui-visible-p (voyager-top-bar window)) (not (slot-value window 'zen-p))))
    (%voyager-mark-dirty window)
    (slot-value window 'zen-p)))

(defun web-toggle-rail (&optional (window (voyager-active-window)))
  "Toggle visibility of the vertical tab group rail on WINDOW."
  (when window
    (setf (slot-value window 'rail-visible-p) (not (slot-value window 'rail-visible-p)))
    (%voyager-mark-dirty window)
    (slot-value window 'rail-visible-p)))

(defun web-eval-js (tab code &key callback)
  "Evaluate CODE in TAB's isolated \"voyager-chrome\" script world and invoke CALLBACK (OK VAL ERR)."
  (let ((eng *voyager-engine*))
    (when (and tab eng (web-engine-connected-p eng))
      (let ((req (prog1 (web-engine-next-req-id eng) (incf (web-engine-next-req-id eng)))))
        (when (functionp callback)
          (setf (gethash req (web-engine-eval-callbacks eng)) callback))
        (voyager-send-command eng :tab-eval-js :tab (web-tab-id tab) :req req :code code)
        req))))

(defun web-find (tab query &key case-sensitive-p (direction :next))
  "Search for QUERY inside WEB-TAB."
  (when (and tab *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (voyager-send-command *voyager-engine* :tab-find
                          :tab (web-tab-id tab) :query query
                          :case-sensitive case-sensitive-p :direction direction)))

(defun web-find-clear (&optional (tab (voyager-active-tab)))
  "Clear active find-in-page highlights on WEB-TAB."
  (when (and tab *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (voyager-send-command *voyager-engine* :tab-find-clear :tab (web-tab-id tab))))

(defun web-allow-tls (&optional (tab (voyager-active-tab)))
  "Accept the pending untrusted TLS certificate for TAB's host (scoped to that exact cert+host) and reload."
  (when (and tab (web-tab-tls-error tab)
             *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (setf (web-tab-tls-error tab) nil)
    (voyager-send-command *voyager-engine* :tab-allow-tls :tab (web-tab-id tab))
    (dolist (w *voyager-windows*)
      (%voyager-sync-embedded-surface w)
      (%voyager-sync-chrome w))
    t))

(defun web-detach-tab (&optional (tab (voyager-active-tab)))
  "Detach WEB-TAB into its own dedicated BSP tiled Voyager window."
  (when (null tab) (return-from web-detach-tab nil))
  (let ((new-app (voyager-open-window :initial-tab tab :rail-visible-p nil)))
    (dolist (w *voyager-windows*)
      (when (and (not (eq w new-app)) (eq (slot-value w 'active-tab) tab))
        (let ((other (find-if (lambda (x) (not (eq x tab))) (voyager-all-tabs))))
          (setf (slot-value w 'active-tab) other)
          (%voyager-sync-chrome w))))
    new-app))

(defun web-absorb-window (&optional (src-window (voyager-active-window)))
  "Absorb a detached Voyager BSP window back into the primary Voyager window."
  (when (and src-window (> (length *voyager-windows*) 1))
    (let* ((dst (find-if (lambda (w) (not (eq w src-window))) *voyager-windows*))
           (tab (slot-value src-window 'active-tab))
           (nw (%voyager-find-native-window src-window)))
      (when (and dst tab) (web-select-tab tab :window dst))
      (when nw
        (ignore-errors (win:window-close-request nw (session:session-engine session:*active-session*))))
      dst)))

;;; ---------------------------------------------------------------------------
;;; Link Hints & Spacemacs Leader Interaction
;;; ---------------------------------------------------------------------------

(defun voyager-enter-hints (&optional (window (voyager-active-window)))
  "Activate :gpu-ui link hints on WINDOW by scanning visible clickable elements."
  (let ((tab (and window (slot-value window 'active-tab))))
    (when (and window tab)
      (setf (slot-value window 'leader-active-p) nil
            (slot-value window 'hints-active-p) t
            (slot-value window 'hints-prefix) ""
            (slot-value window 'hint-targets) nil
            (slot-value window 'overlay-dirty-p) t)
      (%voyager-sync-focus window)
      (web-eval-js tab +voyager-hint-scan-js+
                   :callback (lambda (ok val err)
                               (declare (ignore err))
                               (when (and ok (slot-value window 'hints-active-p))
                                 (setf (slot-value window 'hint-targets) (voyager-parse-hint-targets val)
                                       (slot-value window 'overlay-dirty-p) t)
                                 (%voyager-sync-embedded-surface window)
                                 (%voyager-mark-dirty window))))
      t)))

(defun voyager-exit-hints (&optional (window (voyager-active-window)))
  "Exit :gpu-ui link-hint mode on WINDOW and return focus to the webpage."
  (when window
    (setf (slot-value window 'hints-active-p) nil
          (slot-value window 'hints-prefix) ""
          (slot-value window 'hint-targets) nil)
    (%voyager-sync-embedded-surface window)
    (%voyager-sync-focus window)))

(defun voyager-leader-active-p (&optional (window (voyager-active-window)))
  "Return T when Spacemacs-style leader mode is active on WINDOW."
  (and window (not (null (slot-value window 'leader-active-p)))))

(defun voyager-enter-leader (&optional (window (voyager-active-window)))
  "Open the Spacemacs-style Which-Key leader HUD over WINDOW's viewport."
  (when window
    (setf (slot-value window 'hints-active-p) nil
          (slot-value window 'leader-active-p) t
          (slot-value window 'leader-prefix) nil
          (slot-value window 'overlay-dirty-p) t)
    (%voyager-sync-embedded-surface window)
    (%voyager-sync-focus window)
    t))

(defun voyager-exit-leader (&optional (window (voyager-active-window)))
  "Dismiss the Spacemacs-style leader HUD on WINDOW."
  (when window
    (setf (slot-value window 'leader-active-p) nil
          (slot-value window 'leader-prefix) nil)
    (%voyager-sync-embedded-surface window)
    (%voyager-sync-focus window)))

(defun %execute-leader-action (app action)
  (voyager-exit-leader app)
  (let ((tab (slot-value app 'active-tab)))
    (case action
      (:hints (voyager-enter-hints app))
      (:focus-url
       (setf (slot-value app 'chrome-focus-p) t)
       (when (voyager-url-input app)
         (ui-focus (ui-app-root app) (voyager-url-input app)))
       (%voyager-sync-focus app))
      (:focus-find
       (setf (slot-value app 'find-open-p) t
             (slot-value app 'chrome-focus-p) t)
       (when (voyager-find-bar app) (setf (ui-visible-p (voyager-find-bar app)) t))
       (when (voyager-find-input app) (ui-focus (ui-app-root app) (voyager-find-input app)))
       (%voyager-sync-focus app))
      (:folio (web-read-in-folio tab))
      (:password (web-fill-password tab))
      (:zen (web-toggle-zen app))
      (:toggle-rail (web-toggle-rail app))
      (:bookmark (when tab (voyager-add-bookmark (web-tab-url tab) (web-tab-title tab))))
      (:toggle-js (web-toggle-js tab :persist-p nil))
      (:toggle-js-persist (web-toggle-js tab :persist-p t))
      (:new-tab (web-open "about:blank" :window app))
      (:close-tab (web-close-tab tab))
      (:reopen-tab (web-reopen-closed-tab))
      (:hibernate-tab (web-hibernate-tab tab))
      (:detach-tab (web-detach-tab tab))
      (:absorb-window (web-absorb-window app))
      (:allow-tls (web-allow-tls tab))
      (:next-tab (%cycle-tab app 1))
      (:prev-tab (%cycle-tab app -1))
      (:new-group
       (voyager-create-group (format nil "Group ~D" (1+ (length *voyager-groups*))))
       (voyager-save-session)
       (%voyager-mark-dirty app))
      (:toggle-group-collapse
       (when (and tab (web-tab-group-ref tab))
         (voyager-toggle-group-collapsed (web-tab-group-ref tab))
         (voyager-save-session)
         (%voyager-mark-dirty app)))
      (:move-tab-next-group
       (let ((open (voyager-open-groups)))
         (when (and tab (> (length open) 1))
           (let* ((pos (or (position (web-tab-group-ref tab) open :test #'eq) 0))
                  (nxt (nth (mod (1+ pos) (length open)) open)))
             (voyager-move-tab-to-group tab nxt)
             (voyager-save-session)
             (%voyager-mark-dirty app)))))
      (:close-group
       (when (and tab (web-tab-group-ref tab))
         (%voyager-close-group-ui app (web-tab-group-ref tab))))
      (:reopen-group
       (let ((g (voyager-reopen-group)))
         (when g
           (voyager-save-session :active-tab-id (and (slot-value app 'active-tab)
                                                     (web-tab-id (slot-value app 'active-tab))))
           (%voyager-mark-dirty app))))
      (:delete-group
       (when (and tab (web-tab-group-ref tab))
         (%voyager-delete-group-ui app (web-tab-group-ref tab))))
      (:clip-url (web-clip-to-shelf tab :kind :url))
      (:clip-selection (web-clip-to-shelf tab :kind :selection)))))

(defun %voyager-close-group-ui (app grp)
  (when grp
    (voyager-close-group grp :hibernate-fn #'web-hibernate-tab)
    (let ((next (first (voyager-all-tabs :include-closed-p nil))))
      (dolist (w *voyager-windows*)
        (let ((at (slot-value w 'active-tab)))
          (when (and at (eq (web-tab-group-ref at) grp))
            (setf (slot-value w 'active-tab) next)))
        (%voyager-sync-chrome w)
        (%voyager-sync-embedded-surface w)))
    (voyager-save-session :active-tab-id (and (slot-value app 'active-tab)
                                              (web-tab-id (slot-value app 'active-tab))))))

(defun %voyager-delete-group-ui (app grp)
  (when grp
    (voyager-delete-group
     grp
     :destroy-fn (lambda (tab)
                   (when (and *voyager-engine* (web-engine-connected-p *voyager-engine*))
                     (voyager-send-command *voyager-engine* :tab-destroy :tab (web-tab-id tab)))
                   (setf (web-tab-lifecycle tab) :hibernated
                         (web-tab-surface-id tab) 0
                         (web-tab-surface-tag tab) nil)))
    (let ((next (first (voyager-all-tabs :include-closed-p nil))))
      (dolist (w *voyager-windows*)
        (let ((at (slot-value w 'active-tab)))
          (when (and at (eq (web-tab-group-ref at) grp))
            (setf (slot-value w 'active-tab) next)))
        (%voyager-sync-chrome w)
        (%voyager-sync-embedded-surface w)))
    (voyager-save-session :active-tab-id (and (slot-value app 'active-tab)
                                              (web-tab-id (slot-value app 'active-tab))))))

(defun %cycle-tab (app delta)
  (let* ((tabs (voyager-all-tabs :include-closed-p nil))
         (n (length tabs)))
    (when (> n 1)
      (let* ((cur (or (position (slot-value app 'active-tab) tabs :test #'eq) 0))
             (nxt (nth (mod (+ cur delta) n) tabs)))
        (web-select-tab nxt :window app)))))

;;; ---------------------------------------------------------------------------
;;; Window Initialization, Keyboard Grab Arbitration & Chords
;;; ---------------------------------------------------------------------------

(defmethod win:app-wants-keyboard-grab-p ((app voyager-app))
  (let ((tab (slot-value app 'active-tab)))
    (or (slot-value app 'chrome-focus-p)
        (slot-value app 'leader-active-p)
        (slot-value app 'hints-active-p)
        (null tab)
        (not (eq (web-tab-lifecycle tab) :live))
        (zerop (web-tab-surface-id tab)))))

(defun %leader-chord-p (ks mods)
  (and (eql ks (getf *voyager-leader-key* :keysym))
       (eql (logand mods #x4F) (getf *voyager-leader-key* :mods))))

(defmethod win:app-handle-key ((app voyager-app) win eng kc ks mods state)
  (declare (ignore win eng kc))
  (when (= state hal:+hal-key-pressed+)
    ;; 1. Configurable Spacemacs leader chord
    (when (%leader-chord-p ks mods)
      (if (slot-value app 'leader-active-p)
          (voyager-exit-leader app)
          (voyager-enter-leader app))
      (return-from win:app-handle-key t))
    ;; 2. Active Spacemacs leader state
    (when (slot-value app 'leader-active-p)
      (when (= ks #xFF1B) (voyager-exit-leader app) (return-from win:app-handle-key t))
      (when (and (<= #x20 ks #x7E) (zerop (logand mods #x4C)))
        (let* ((ch (string (char-downcase (code-char ks))))
               (entries (voyager-leader-bindings (slot-value app 'leader-prefix)))
               (hit (assoc ch entries :test #'string-equal)))
          (cond
            ((null hit) (voyager-exit-leader app))
            ((getf (cddr hit) :submenu)
             (setf (slot-value app 'leader-prefix) ch
                   (slot-value app 'overlay-dirty-p) t)
             (%voyager-sync-embedded-surface app)
             (%voyager-mark-dirty app))
            ((getf (cddr hit) :action)
             (%execute-leader-action app (getf (cddr hit) :action))))))
      (return-from win:app-handle-key t))
    ;; 3. Active :gpu-ui Link Hints state
    (when (slot-value app 'hints-active-p)
      (cond
        ((= ks #xFF1B) (voyager-exit-hints app))
        ((= ks #xFF08)
         (let ((p (slot-value app 'hints-prefix)))
           (when (plusp (length p))
             (setf (slot-value app 'hints-prefix) (subseq p 0 (1- (length p)))
                   (slot-value app 'overlay-dirty-p) t)
             (%voyager-sync-embedded-surface app)
             (%voyager-mark-dirty app))))
        ((and (<= #x20 ks #x7E) (zerop (logand mods #x4C)))
         (let* ((next (concatenate 'string (slot-value app 'hints-prefix)
                                   (string (char-downcase (code-char ks)))))
                (matches (remove-if-not
                          (lambda (ht)
                            (let ((l (hint-target-label ht)))
                              (and (>= (length l) (length next))
                                   (string-equal l next :end1 (length next)))))
                          (slot-value app 'hint-targets))))
           (cond
             ((null matches) (voyager-exit-hints app))
             ((and (= (length matches) 1)
                   (string-equal (hint-target-label (first matches)) next))
              (let ((tid (hint-target-id (first matches)))
                    (tab (slot-value app 'active-tab)))
                (voyager-exit-hints app)
                (when tab (web-eval-js tab (%voyager-click-hint-js tid)))))
             (t
              (setf (slot-value app 'hints-prefix) next
                    (slot-value app 'overlay-dirty-p) t)
              (%voyager-sync-embedded-surface app)
              (%voyager-mark-dirty app))))))
      (return-from win:app-handle-key t))
    ;; 4. Modeless browser chords (Ctrl+L/T/W/R/F/Tab, Alt+Left/Right, Esc leaves chrome)
    (let ((ctrl-p (logtest mods #x04))
          (alt-p  (logtest mods #x08))
          (shift-p (logtest mods #x01)))
      (cond
        ((and (= ks #xFF1B) (slot-value app 'chrome-focus-p))
         (setf (slot-value app 'chrome-focus-p) nil
               (slot-value app 'find-open-p) nil)
         (when (voyager-find-bar app) (setf (ui-visible-p (voyager-find-bar app)) nil))
         (ui-focus (ui-app-root app) nil)
         (web-find-clear (slot-value app 'active-tab))
         (%voyager-sync-focus app)
         (return-from win:app-handle-key t))
        ((and ctrl-p (member ks '(#x62 #x42))) (web-toggle-rail app) (return-from win:app-handle-key t))
        ((and ctrl-p (member ks '(#x6C #x4C))) (%execute-leader-action app :focus-url) (return-from win:app-handle-key t))
        ((and ctrl-p (member ks '(#x74 #x54))) (%execute-leader-action app :new-tab) (return-from win:app-handle-key t))
        ((and ctrl-p (member ks '(#x77 #x57))) (%execute-leader-action app :close-tab) (return-from win:app-handle-key t))
        ((and ctrl-p (member ks '(#x72 #x52))) (web-reload (slot-value app 'active-tab) :bypass-cache-p shift-p) (return-from win:app-handle-key t))
        ((and ctrl-p (member ks '(#x66 #x46)))
         (if shift-p (voyager-enter-hints app) (%execute-leader-action app :focus-find))
         (return-from win:app-handle-key t))
        ((and ctrl-p shift-p (member ks '(#x6A #x4A))) (web-toggle-js (slot-value app 'active-tab) :persist-p t) (return-from win:app-handle-key t))
        ((and ctrl-p (= ks #xFF09)) (%cycle-tab app (if shift-p -1 1)) (return-from win:app-handle-key t))
        ((and alt-p (= ks #xFF51)) (web-back (slot-value app 'active-tab)) (return-from win:app-handle-key t))
        ((and alt-p (= ks #xFF53)) (web-forward (slot-value app 'active-tab)) (return-from win:app-handle-key t)))))
  (call-next-method))

(defmethod initialize-instance :after ((app voyager-app) &key initial-tab (rail-visible-p t))
  (setf (slot-value app 'rail-visible-p) rail-visible-p)
  (let* ((uinput (make-instance 'ui-text-input
                                :id :voyager-url
                                :value ""
                                :weight 1
                                :action (lambda (node)
                                          (let ((val (ui-value node)))
                                            (setf (slot-value app 'chrome-focus-p) nil)
                                            (ui-focus (ui-app-root app) nil)
                                            (let ((tab (or (slot-value app 'active-tab)
                                                           (web-open val :window app))))
                                              (web-navigate tab val))
                                            (%voyager-sync-focus app)))))
         (finput (make-instance 'ui-text-input
                                :id :voyager-find
                                :value ""
                                :weight 1
                                :on-change (lambda (node val)
                                             (declare (ignore node))
                                             (if (plusp (length val))
                                                 (web-find (slot-value app 'active-tab) val)
                                                 (web-find-clear (slot-value app 'active-tab))))
                                :action (lambda (node)
                                          (web-find (slot-value app 'active-tab)
                                                    (ui-value node) :direction :next))))
         (js-btn (make-instance 'ui-button :id :voyager-js :label "JS" :font :mono-small
                                :hint "Toggle JavaScript for current tab"
                                :on-click (lambda () (web-toggle-js (slot-value app 'active-tab)))))
         (top-bar (make-instance
                   'ui-hstack :id :voyager-topbar :padding 4 :gap 4 :children
                   (list (make-instance 'ui-button :label "<" :font :mono-small :hint "Back"
                                        :on-click (lambda () (web-back (slot-value app 'active-tab))))
                         (make-instance 'ui-button :label ">" :font :mono-small :hint "Forward"
                                        :on-click (lambda () (web-forward (slot-value app 'active-tab))))
                         (make-instance 'ui-button :label "R" :font :mono-small :hint "Reload"
                                        :on-click (lambda () (web-reload (slot-value app 'active-tab))))
                         uinput
                         js-btn
                         (make-instance 'ui-button :label "Folio" :font :mono-small
                                        :hint "Read in apps/smallweb Folio"
                                        :on-click (lambda () (web-read-in-folio (slot-value app 'active-tab))))
                         (make-instance 'ui-button :label "Zen" :font :mono-small
                                        :hint "Toggle Zen chrome"
                                        :on-click (lambda () (web-toggle-zen app)))
                         (make-instance 'ui-button :label "Tile" :font :mono-small
                                        :hint "Detach tab to BSP tile"
                                        :on-click (lambda () (web-detach-tab (slot-value app 'active-tab)))))))
         (find-bar (make-instance
                    'ui-hstack :id :voyager-findbar :padding 4 :gap 4 :visible-p nil :children
                    (list (make-instance 'ui-label :text "Find:" :font :mono-small)
                          finput
                          (make-instance 'ui-button :label "Prev" :font :mono-small
                                         :on-click (lambda () (web-find (slot-value app 'active-tab)
                                                                        (ui-value finput) :direction :prev)))
                          (make-instance 'ui-button :label "Next" :font :mono-small
                                         :on-click (lambda () (web-find (slot-value app 'active-tab)
                                                                        (ui-value finput) :direction :next)))
                          (make-instance 'ui-button :label "x" :font :mono-small
                                         :on-click (lambda ()
                                                     (setf (slot-value app 'find-open-p) nil
                                                           (ui-visible-p (voyager-find-bar app)) nil)
                                                     (web-find-clear (slot-value app 'active-tab))
                                                     (%voyager-mark-dirty app))))))
         (rail (make-instance 'voyager-tab-rail :id :voyager-rail :app app))
         (vp   (make-instance 'voyager-viewport-node :id :voyager-viewport :app app :weight 1))
         (status-lbl (make-instance 'ui-label :text "Voyager" :color-role :well :font :mono-small :weight 1))
         (body (make-instance 'ui-hstack :padding 0 :gap 0 :weight 1
                              :children (list rail
                                              (make-instance 'ui-vstack :padding 0 :gap 0 :weight 1
                                                             :children (list top-bar vp find-bar)))))
         (root-stack (make-instance 'ui-vstack :padding 0 :gap 0
                                    :children (list body
                                                    (make-instance 'ui-readout-strip :padding 2 :gap 4
                                                                   :children (list status-lbl))))))
    (setf (voyager-url-input app) uinput
          (voyager-find-input app) finput
          (voyager-top-bar app) top-bar
          (voyager-find-bar app) find-bar
          (voyager-rail-node app) rail
          (voyager-vp-node app) vp
          (voyager-js-btn app) js-btn
          (voyager-status-lbl app) status-lbl)
    (ui-attach (ui-app-root app) root-stack)
    (push app *voyager-windows*)
    (unless *voyager-groups*
      (voyager-load-policy-overrides)
      (voyager-load-bookmarks)
      (multiple-value-bind (loaded-p saved-active-id) (voyager-load-session)
        (unless loaded-p (voyager-ensure-default-group))
        (unless (voyager-all-tabs)
          (%allocate-tab-record :url "about:blank" :title "New Tab" :lifecycle :hibernated))
        (setf (slot-value app 'active-tab)
              (or initial-tab
                  (and saved-active-id (voyager-find-tab saved-active-id))
                  (first (voyager-all-tabs))))))
    (when initial-tab
      (setf (slot-value app 'active-tab) initial-tab))
    (%voyager-sync-chrome app)))

(defmethod win:app-window-closing :after ((app voyager-app) window)
  (let ((entry (and window (win:window-entry window))))
    (%voyager-destroy-overlay-quad app entry)
    (when entry (wm:surface-entry-detach-foreign-surface entry)))
  (setf *voyager-windows* (delete app *voyager-windows* :test #'eq))
  (voyager-save-session :active-tab-id (and (slot-value app 'active-tab)
                                            (web-tab-id (slot-value app 'active-tab))))
  ;; 0 MB RAM when the last Voyager window closes!
  (when (null *voyager-windows*)
    (voyager-stop-engine)))

(define-application voyager (:title "Voyager" :default-activity :web)
  "Native Lisp-driven WPE WebKit 2.54+ browser with vertical persistent tab groups and :gpu-ui link hints."
  (make-instance 'voyager-app))

(define-command open-voyager ((object presentation-object)) ()
  "Open a native Voyager browser window."
  (declare (ignore object))
  (voyager-register-integrations)
  (let ((s session:*active-session*))
    (when s
      (let ((win (win:launch-application 'voyager (session:session-engine s))))
        (push win (session:session-native-windows s))
        (invoke-command 'focus-window (win:window-entry win))
        (voyager-sync-theme)
        (win:native-window-app win)))))

(defun voyager-open-window (&key initial-tab (rail-visible-p t))
  "Programmatically open a Voyager native window (or construct one headlessly if no session is active)."
  (voyager-register-integrations)
  (let ((s session:*active-session*))
    (if s
        (let* ((app (make-instance 'voyager-app :initial-tab initial-tab :rail-visible-p rail-visible-p))
               (win (win:make-native-lisp-window (session:session-engine s) app
                                                 :title "Voyager" :app-id "voyager")))
          (push win (session:session-native-windows s))
          (invoke-command 'focus-window (win:window-entry win))
          (voyager-sync-theme)
          app)
        (make-instance 'voyager-app :initial-tab initial-tab :rail-visible-p rail-visible-p))))

(define-command voyager-open-url ((url presentation-object)) ()
  "Open URL in Voyager."
  (web-open (if (stringp url) url (princ-to-string url))))

(defun voyager-package-version ()
  "Return the current Voyager live-package SemVer string."
  "0.1.4")

(defmethod generix.keymap-overlay:contextual-keymap-entries ((target voyager-app))
  "Publish Voyager's modeless browser chords and Spacemacs leader tree into Super+/."
  (declare (ignore target))
  (let ((rows
          (list
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+Space" :command "voyager-enter-leader"
                          :doc "Open Spacemacs Which-Key leader HUD" :section "leader")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+L" :command "focus-url"
                          :doc "Focus omnibox / enter URL or search" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+T" :command "web-open"
                          :doc "Open a new tab in current group" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+W" :command "web-close-tab"
                          :doc "Close (delete) active tab" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+Tab" :command "next-tab"
                          :doc "Switch to next tab" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+Shift+Tab" :command "prev-tab"
                          :doc "Switch to previous tab" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+R / Shift+R" :command "web-reload"
                          :doc "Reload tab (Shift bypasses cache)" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+F" :command "web-find"
                          :doc "Find text in current page" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+Shift+F" :command "voyager-enter-hints"
                          :doc "Follow link with :gpu-ui home-row hints" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+Shift+J" :command "web-toggle-js"
                          :doc "Toggle & persist JavaScript for host" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Ctrl+B" :command "web-toggle-rail"
                          :doc "Show/hide vertical tab rail" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Alt+Left / Right" :command "web-back / web-forward"
                          :doc "Navigate backward / forward in history" :section "chords")
           (make-instance 'generix.keymap-overlay:keymap-binding-row
                          :chord "Esc" :command "return-to-page"
                          :doc "Leave chrome / close find, hints, or leader" :section "chords"))))
    ;; Append live Spacemacs leader bindings dynamically from *voyager-leader-tree*
    (let ((leader-rows nil))
      (dolist (entry *voyager-leader-tree*)
        (let* ((k (first entry))
               (lbl (second entry))
               (sub (getf (cddr entry) :submenu))
               (act (getf (cddr entry) :action)))
          (if sub
              (dolist (s sub)
                (push (make-instance 'generix.keymap-overlay:keymap-binding-row
                                     :chord (format nil "C-Spc ~A ~A" k (first s))
                                     :command (string-downcase (symbol-name (or (getf (cddr s) :action) :leader)))
                                     :doc (format nil "~A: ~A" lbl (second s))
                                     :section "leader")
                      leader-rows))
              (push (make-instance 'generix.keymap-overlay:keymap-binding-row
                                   :chord (format nil "C-Spc ~A" k)
                                   :command (string-downcase (symbol-name (or act :leader)))
                                   :doc lbl
                                   :section "leader")
                    leader-rows))))
      (values "Voyager Browser (Chords & Ctrl+Space Leader)"
              (append rows (nreverse leader-rows))))))

(defun voyager-package-self-check ()
  "Headless self-check for Tier 2 worker verification of generix-pkg-voyager."
  (let ((labels (voyager-generate-hint-labels 12))
        (resolved (voyager-resolve-input-url "github.com/cl-LILAC")))
    (multiple-value-bind (pol rewritten)
        (resolve-site-policy "https://www.reddit.com/r/lisp" :reform-p t)
      (assert (= 12 (length labels)))
      (assert (web-policy-js-p pol))
      (assert (string= "https://old.reddit.com/r/lisp" rewritten))
      (assert (string= "https://github.com/cl-LILAC" resolved))
      (list :ok t :app :voyager :version (voyager-package-version)))))
