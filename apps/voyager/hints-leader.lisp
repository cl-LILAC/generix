;;;; Voyager full :gpu-ui Link Hints & configurable Spacemacs-style Leader HUD.
;;;; Composites crisp Litho/Motif hint badges and Which-Key strips directly over
;;;; the embedded DMA-BUF web viewport via Tier 0 GPU-SUB-QUADs (0 B idle).

(in-package #:generix.voyager)

(defvar *voyager-hint-alphabet* "asdfghjkl"
  "Home-row alphabet used to assign prefix-free Voyager link-hint labels.")

(defvar *voyager-leader-key* '(:keysym #x20 :mods 4)
  "Configurable Spacemacs-style leader chord plist (:KEYSYM K :MODS M). Defaults to Ctrl+Space.")

(defparameter +voyager-hint-scan-js+
  "(() => {
    const sel = 'a[href],button,input:not([type=\"hidden\"]),textarea,select,[role=\"button\"],[role=\"link\"],[tabindex]:not([tabindex=\"-1\"])';
    const vw = window.innerWidth || 1280, vh = window.innerHeight || 720;
    const out = [];
    const list = [];
    let id = 0;
    for (const el of document.querySelectorAll(sel)) {
      const r = el.getBoundingClientRect();
      if (r.width < 3 || r.height < 3) continue;
      if (r.bottom <= 0 || r.top >= vh || r.right <= 0 || r.left >= vw) continue;
      const st = getComputedStyle(el);
      if (st.visibility === 'hidden' || st.display === 'none' || parseFloat(st.opacity) === 0) continue;
      list.push(el);
      out.push({id: id, x: Math.round(r.left), y: Math.round(r.top), w: Math.round(r.width), h: Math.round(r.height)});
      id++;
      if (id >= 120) break;
    }
    window.__voyagerHintEls = list;
    return JSON.stringify(out);
  })()"
  "Isolated-world JS scanner returning visible clickable element rectangles for :gpu-ui link hints.")

(defstruct hint-target
  "Single clickable DOM element rectangle discovered for :gpu-ui link hinting."
  (id 0 :type fixnum)
  (label "" :type simple-string)
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum))

(defun voyager-generate-hint-labels (count &optional (alphabet *voyager-hint-alphabet*))
  "Generate COUNT unambiguous, prefix-free home-row hint labels from ALPHABET."
  (let* ((alpha (if (and (stringp alphabet) (>= (length alphabet) 2)) alphabet "asdfghjkl"))
         (base (length alpha))
         (n (max 0 count)))
    (cond
      ((zerop n) nil)
      ((<= n base)
       (loop for i below n collect (string (char alpha i))))
      (t
       ;; Fixed-width length k = ceil(log_base(n)) guarantees prefix-free labels.
       (let ((width 2)
             (cap (* base base)))
         (loop while (< cap n) do (incf width) (setf cap (* cap base)))
         (loop for i below n
               collect
               (let ((buf (make-string width))
                     (v i))
                 (loop for pos from (1- width) downto 0 do
                   (multiple-value-bind (q r) (floor v base)
                     (setf (char buf pos) (char alpha r)
                           v q)))
                 buf)))))))

(defun %json-obj-get (obj key)
  (cond
    ((hash-table-p obj) (gethash key obj))
    ((listp obj) (cdr (assoc key obj :test #'string=)))
    (t nil)))

(defun voyager-parse-hint-targets (json-str)
  "Parse JSON array from +VOYAGER-HINT-SCAN-JS+ into labeled HINT-TARGET structs."
  (when (and (stringp json-str) (plusp (length json-str)))
    (let ((parsed (ignore-errors (json:parse-json json-str))))
      (let ((items (cond ((vectorp parsed) (coerce parsed 'list))
                         ((listp parsed) parsed)
                         (t nil))))
        (when items
          (let* ((labels (voyager-generate-hint-labels (length items)))
                 (out nil))
            (loop for item in items
                  for lbl in labels
                  when (or (hash-table-p item) (listp item)) do
                    (push (make-hint-target
                           :id (truncate (or (%json-obj-get item "id") 0))
                           :label lbl
                           :x (truncate (or (%json-obj-get item "x") 0))
                           :y (truncate (or (%json-obj-get item "y") 0))
                           :w (truncate (or (%json-obj-get item "w") 0))
                           :h (truncate (or (%json-obj-get item "h") 0)))
                          out))
            (nreverse out)))))))

(defun %voyager-click-hint-js (id)
  (format nil "(() => {
    const els = window.__voyagerHintEls || [];
    const el = els[~D];
    if (!el) return 'missing';
    if (el.tagName === 'INPUT' || el.tagName === 'TEXTAREA' || el.tagName === 'SELECT') {
      el.focus();
      if (el.select) el.select();
      return 'focused';
    }
    el.focus();
    el.click();
    return 'clicked';
  })()" id))

;;; ---------------------------------------------------------------------------
;;; Spacemacs-Style Leader Tree (Which-Key)
;;; ---------------------------------------------------------------------------

(defparameter *voyager-leader-tree*
  '(("f" "Hints"       :action :hints)
    ("l" "URL Bar"     :action :focus-url)
    ("/" "Find"        :action :focus-find)
    ("r" "Folio Read"  :action :folio)
    ("p" "Password"    :action :password)
    ("z" "Zen Mode"    :action :zen)
    ("v" "Toggle Rail" :action :toggle-rail)
    ("b" "Bookmark"    :action :bookmark)
    ("j" "+JS"         :submenu
     (("j" "Toggle JS (tab)"     :action :toggle-js)
      ("p" "Toggle JS (persist)" :action :toggle-js-persist)))
    ("t" "+Tabs"       :submenu
     (("n" "New tab"       :action :new-tab)
      ("d" "Close tab"     :action :close-tab)
      ("u" "Reopen closed" :action :reopen-tab)
      ("h" "Hibernate tab" :action :hibernate-tab)
      ("p" "Detach -> BSP" :action :detach-tab)
      ("a" "Absorb tile"   :action :absorb-window)
      ("c" "Trust TLS cert"     :action :allow-tls)
      ("C" "Remember TLS cert"  :action :allow-tls-remember)
      ("j" "Next tab"           :action :next-tab)
      ("k" "Prev tab"      :action :prev-tab)))
    ("g" "+Groups"     :submenu
     (("n" "New group"        :action :new-group)
      ("r" "Rename group"     :action :rename-group)
      ("c" "Collapse active"  :action :toggle-group-collapse)
      ("m" "Next group"       :action :move-tab-next-group)
      ("x" "Close group"      :action :close-group)
      ("u" "Reopen group"     :action :reopen-group)
      ("d" "Delete group"     :action :delete-group)))
    ("s" "+Shelf"      :submenu
     (("u" "Clip URL"       :action :clip-url)
      ("t" "Clip Selection" :action :clip-selection))))
  "Declarative Spacemacs-style leader keybinding tree for Voyager.")

(defun voyager-leader-bindings (&optional prefix)
  "Return the active Which-Key binding entries for PREFIX (NIL for root leader menu)."
  (if (null prefix)
      *voyager-leader-tree*
      (let ((node (assoc prefix *voyager-leader-tree* :test #'string-equal)))
        (when node (getf (cddr node) :submenu)))))

;;; ---------------------------------------------------------------------------
;;; :gpu-ui Overlay Renderer (Hints + Spacemacs Which-Key over Viewport)
;;; ---------------------------------------------------------------------------

(defun %voyager-destroy-overlay-quad (app entry)
  (let ((tex (slot-value app 'overlay-tex))
        (cvs (slot-value app 'overlay-canvas))
        (s session:*active-session*))
    (when entry
      (wm:surface-entry-remove-gpu-quad entry :voyager-overlay))
    (when (and tex (/= tex hal:+hal-handle-null+) s)
      (ignore-errors (hal:backend-destroy-texture (session:session-backend s) tex)))
    (when cvs
      (ignore-errors (destroy-rgba-canvas cvs)))
    (setf (slot-value app 'overlay-tex) hal:+hal-handle-null+
          (slot-value app 'overlay-canvas) nil
          (slot-value app 'overlay-w) 0
          (slot-value app 'overlay-h) 0)))

(defun %voyager-sync-gpu-overlay (app win-entry)
  "Render active link-hint badges or Spacemacs Which-Key HUD into a Tier 0 GPU-SUB-QUAD
positioned directly over Voyager's embedded viewport rect (0 B when inactive)."
  (let* ((hints-p (slot-value app 'hints-active-p))
         (leader-p (slot-value app 'leader-active-p))
         (cx 0) (cy 0)
         (vx (slot-value app 'vp-x))
         (vy (slot-value app 'vp-y))
         (vw (slot-value app 'vp-w))
         (vh (slot-value app 'vp-h))
         (s session:*active-session*))
    (when win-entry
      (multiple-value-bind (fx fy fw fh)
          (frame-content-geometry *active-theme*
                                  (wm:surface-entry-width win-entry)
                                  (wm:surface-entry-height win-entry))
        (declare (ignore fw fh))
        (setf cx fx cy fy)))
    (incf vx cx)
    (incf vy cy)
    (when (or (null win-entry) (null s) (<= vw 32) (<= vh 32)
              (and (not hints-p) (not leader-p)))
      (when win-entry
        (wm:surface-entry-remove-gpu-quad win-entry :voyager-overlay))
      (return-from %voyager-sync-gpu-overlay nil))
    (unless (slot-value app 'overlay-dirty-p)
      (wm:surface-entry-upsert-gpu-quad
       win-entry :voyager-overlay (slot-value app 'overlay-tex) vx vy vw vh :visible-p t)
      (return-from %voyager-sync-gpu-overlay t))
    (let* ((be (session:session-backend s))
           (th *active-theme*)
           (cvs (slot-value app 'overlay-canvas))
           (tex (slot-value app 'overlay-tex)))
      (when (or (null cvs) (/= (slot-value app 'overlay-w) vw) (/= (slot-value app 'overlay-h) vh))
        (when (and tex (/= tex hal:+hal-handle-null+))
          (ignore-errors (hal:backend-destroy-texture be tex)))
        (when cvs (ignore-errors (destroy-rgba-canvas cvs)))
        (setf cvs (make-rgba-canvas vw vh)
              tex (hal:backend-create-texture be vw vh)
              (slot-value app 'overlay-canvas) cvs
              (slot-value app 'overlay-tex) tex
              (slot-value app 'overlay-w) vw
              (slot-value app 'overlay-h) vh))
      ;; Clear transparent so live DMA-BUF webpage shows cleanly underneath!
      (canvas-fill-rect cvs 0 0 vw vh #x00000000)
      (let* ((ramp (theme-chrome-ramp th))
             (accent (theme-chrome-accent-fg th))
             (badge-bg (theme-warn-bg th))
             (badge-fg (auto-contrast-fg badge-bg))
             (hud-bg (bevel-ramp-base ramp))
             (hi (bevel-ramp-hi ramp))
             (lo (bevel-ramp-lo ramp))
             (hud-fg (theme-semantic-fg th :fg :surface :chrome))
             (hud-muted (theme-chrome-muted-fg th))
             (prefix (slot-value app 'hints-prefix)))
        ;; 1. Link-Hint Badges
        (when hints-p
          (dolist (ht (slot-value app 'hint-targets))
            (let ((lbl (hint-target-label ht)))
              (when (or (zerop (length prefix))
                        (and (>= (length lbl) (length prefix))
                             (string-equal lbl prefix :end1 (length prefix))))
                (let* ((up (string-upcase lbl))
                       (bw (max 20 (+ 10 (* 8 (length up)))))
                       (bh 18)
                       (bx (max 2 (min (- vw bw 2) (hint-target-x ht))))
                       (by (max 2 (min (- vh bh 2) (hint-target-y ht)))))
                  (paint-bevel cvs bx by bw bh badge-bg hi lo :bevel 1)
                  (canvas-draw-text cvs up (+ bx 5) (+ by 3) badge-fg :font :mono-small)))))
          ;; Top-right hint prompt strip
          (let* ((msg (format nil "HINTS: ~A_  (Esc cancel)" (string-upcase prefix)))
                 (mw (min (- vw 16) (+ 24 (* 8 (length msg)))))
                 (mx (- vw mw 8)))
            (paint-bevel cvs mx 8 mw 24 hud-bg hi lo :bevel 1)
            (canvas-draw-text cvs msg (+ mx 10) 13 accent :font :mono-small)))
        ;; 2. Spacemacs Which-Key Leader HUD
        (when leader-p
          (let* ((lpre (slot-value app 'leader-prefix))
                 (entries (voyager-leader-bindings lpre))
                 (hud-h 56)
                 (hy (- vh hud-h 8))
                 (hx 8)
                 (hw (- vw 16)))
            (paint-bevel cvs hx hy hw hud-h hud-bg hi lo :bevel 2)
            (canvas-fill-rect cvs hx hy 4 hud-h accent)
            (canvas-draw-text cvs
                              (if lpre
                                  (format nil "SPC ~A — Voyager Leader  (Esc cancel)" lpre)
                                  "SPC — Voyager Leader  (Esc cancel)")
                              (+ hx 12) (+ hy 6)
                              accent :font :mono-small)
            (let ((cx (+ hx 12))
                  (cy (+ hy 28)))
              (dolist (item entries)
                (let* ((k (first item))
                       (desc (second item))
                       (pill (format nil "[~A] ~A" k desc))
                       (pw (+ 14 (* 7 (length pill)))))
                  (when (< (+ cx pw) (+ hx hw -8))
                    (canvas-draw-text cvs (format nil "[~A]" k) cx cy accent :font :mono-small)
                    (canvas-draw-text cvs desc (+ cx 24) cy hud-fg :font :mono-small)
                    (incf cx (+ pw 10)))))
              (when (< (+ cx 40) (+ hx hw))
                (canvas-draw-text cvs "Esc: close" (- (+ hx hw) 96) (+ hy 6) hud-muted :font :mono-small))))))
      (generix.hal:backend-upload-texture be tex 0 0 vw vh (canvas-sap cvs) (* vw 4))
      (setf (slot-value app 'overlay-dirty-p) nil)
      (wm:surface-entry-upsert-gpu-quad
       win-entry :voyager-overlay tex vx vy vw vh :visible-p t)
      t)))
