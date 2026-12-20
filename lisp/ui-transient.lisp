;;;; Reusable Magit-style docked Transient Command Bar (generix.ui:ui-transient-bar).
;;;;
;;;; Verb -> Flags -> Action dispatch without blocking modal dialogs:
;;;;   - Press `-` followed by a flag letter (or click a flag chip) to toggle
;;;;     CLI flags (e.g. `-a` -> `--all`, `-f` -> `--force-with-lease`).
;;;;   - Press an action key (or click an action button) to invoke the action
;;;;     with the list of active flag strings and close the bar.
;;;;   - Press `Esc` or `q` to dismiss cleanly.
;;;;   - Strictly 0 B allocation when hidden and on steady-state open renders.

(in-package #:generix.ui)

(defstruct (transient-flag (:conc-name tf-))
  "One toggleable flag inside a UI-TRANSIENT-BAR."
  (key "" :type string)          ; e.g. "-a"
  (flag "" :type string)         ; e.g. "--all"
  (label "" :type string)        ; e.g. "All modified"
  (value nil :type boolean)
  (danger-p nil :type boolean)
  (button nil))

(defstruct (transient-action (:conc-name ta-))
  "One executable action inside a UI-TRANSIENT-BAR."
  (key "" :type string)          ; e.g. "p"
  (label "" :type string)        ; e.g. "Push"
  (danger-p nil :type boolean)
  (fn nil)
  (button nil))

(defclass ui-transient-bar (ui-vstack)
  ((title :initform "" :accessor transient-title
          :documentation "Current transient menu title string.")
   (flags :initform nil :accessor %tb-flags)
   (actions :initform nil :accessor %tb-actions)
   (on-close :initform nil :accessor %tb-on-close)
   (dash-pending-p :initform nil :accessor %tb-dash-pending-p)
   (title-lbl :accessor %tb-title-lbl)
   (prefix-lbl :accessor %tb-prefix-lbl)
   (flags-row :accessor %tb-flags-row)
   (actions-row :accessor %tb-actions-row))
  (:default-initargs :raised-p t :padding 5 :gap 4 :visible-p nil :focusable-p t)
  (:documentation "Magit-style docked command bar implementing verb -> toggleable flags -> action dispatch."))

(eval-when (:load-toplevel :execute)
  (let ((cls (find-class 'ui-transient-bar nil)))
    (when cls
      (dolist (slot (sb-mop:class-direct-slots cls))
        (let ((doc (documentation slot t)))
          (when doc
            (dolist (reader (sb-mop:slot-definition-readers slot))
              (unless (documentation reader 'function)
                (setf (documentation reader 'function) doc)))))))))

(defmethod initialize-instance :after ((bar ui-transient-bar) &key)
  (let* ((title-lbl (ui-lbl "" :font :ui-bold :color-role :accent :weight 1))
         (prefix-lbl (ui-lbl "Toggle: -x  ·  Run: key  ·  Esc: cancel"
                             :font :mono-small :color-role :muted))
         (close-btn (ui-btn "Esc" (lambda () (transient-close bar)) :hint "Close transient menu (Esc)"))
         (hdr (ui-row :padding 0 :gap 6 title-lbl prefix-lbl close-btn))
         (flags-row (ui-row :padding 0 :gap 4 :visible-p nil))
         (actions-row (ui-row :padding 0 :gap 4)))
    (setf (%tb-title-lbl bar) title-lbl
          (%tb-prefix-lbl bar) prefix-lbl
          (%tb-flags-row bar) flags-row
          (%tb-actions-row bar) actions-row)
    (ui-rebuild-children bar (list hdr flags-row actions-row))))

(defmethod ui-render :before ((bar ui-transient-bar) canvas theme root)
  (when (ui-visible-p bar)
    (let ((x (ui-draw-x bar root))
          (y (ui-draw-y bar root))
          (w (ui-w bar)))
      (canvas-fill-rect canvas x y w 2 (theme-signal-accent theme)))))

(defun transient-open-p (bar)
  "Return T while BAR is currently open and visible."
  (and bar (not (null (ui-visible-p bar)))))

(defun transient-active-flags (bar)
  "Return a list of flag strings currently toggled ON in BAR."
  (loop for f in (%tb-flags bar)
        when (tf-value f)
          collect (tf-flag f)))

(defun %tb-sync-flag-button (f)
  (let ((btn (tf-button f)))
    (when btn
      (setf (ui-button-latched-p btn) (tf-value f)
            (ui-label-text btn) (format nil "[~A] ~A~:[~; *~]"
                                        (tf-key f) (tf-label f) (tf-value f)))
      (ui-invalidate btn))))

(defun transient-toggle-flag (bar key-or-flag)
  "Toggle a flag in BAR matching KEY-OR-FLAG (by :key like \"-a\" or :flag like \"--all\").
Returns the new boolean value, or NIL if no matching flag exists."
  (let ((hit (find-if (lambda (f)
                        (or (string= (tf-key f) key-or-flag)
                            (string= (tf-flag f) key-or-flag)))
                      (%tb-flags bar))))
    (when hit
      (setf (tf-value hit) (not (tf-value hit))
            (%tb-dash-pending-p bar) nil)
      (%tb-sync-flag-button hit)
      (setf (ui-label-text (%tb-prefix-lbl bar))
            (format nil "~A ~:[OFF~;ON~]" (tf-flag hit) (tf-value hit)))
      (ui-invalidate bar)
      (ui-play-sound :click)
      (tf-value hit))))

(defun transient-close (bar)
  "Dismiss BAR, clear pending prefix state, and invoke its :on-close hook if any."
  (when (transient-open-p bar)
    (let ((cb (%tb-on-close bar)))
      (setf (ui-visible-p bar) nil
            (%tb-dash-pending-p bar) nil
            (%tb-on-close bar) nil)
      (let ((root (ui-root-of bar)))
        (when root (ui-repair-root root)))
      (when cb (funcall cb))))
  bar)

(defun transient-trigger-action (bar key)
  "Invoke the action matching single-character KEY in BAR with the active flags and close BAR."
  (let ((act (find key (%tb-actions bar) :key #'ta-key :test #'string=)))
    (when act
      (let ((flags (transient-active-flags bar))
            (fn (ta-fn act)))
        (transient-close bar)
        (when fn (funcall fn flags))
        t))))

(defun transient-open (bar title flags actions &key on-close)
  "Open BAR with TITLE, list of flag plists FLAGS, and list of action plists ACTIONS.
Each flag plist has :KEY (e.g. \"-a\"), :FLAG (e.g. \"--all\"), :LABEL, and optional
:VALUE and :DANGER-P. Each action plist has :KEY (e.g. \"p\"), :LABEL, :FN
(called with the list of active flag strings), and optional :DANGER-P."
  (let ((flag-objs nil)
        (flag-widgets nil)
        (action-objs nil)
        (action-widgets nil))
    (dolist (fs flags)
      (let* ((f (make-transient-flag :key (or (getf fs :key) "")
                                     :flag (or (getf fs :flag) "")
                                     :label (or (getf fs :label) "")
                                     :value (not (null (getf fs :value)))
                                     :danger-p (not (null (getf fs :danger-p)))))
             (btn (ui-btn (format nil "[~A] ~A~:[~; *~]" (tf-key f) (tf-label f) (tf-value f))
                          (lambda () (transient-toggle-flag bar (tf-key f)))
                          :hint (format nil "Toggle ~A (~A)" (tf-flag f) (tf-key f)))))
        (setf (ui-button-latched-p btn) (tf-value f)
              (tf-button f) btn)
        (push f flag-objs)
        (push btn flag-widgets)))
    (dolist (as actions)
      (let* ((a (make-transient-action :key (or (getf as :key) "")
                                       :label (or (getf as :label) "")
                                       :danger-p (not (null (getf as :danger-p)))
                                       :fn (getf as :fn)))
             (btn (ui-btn (format nil "[~A] ~A" (ta-key a) (ta-label a))
                          (lambda () (transient-trigger-action bar (ta-key a)))
                          :primary (and (not (ta-danger-p a)) (null action-objs))
                          :hint (format nil "Run ~A (~A)" (ta-label a) (ta-key a)))))
        (setf (ta-button a) btn)
        (push a action-objs)
        (push btn action-widgets)))
    (setf (transient-title bar) (or title "Transient")
          (%tb-flags bar) (nreverse flag-objs)
          (%tb-actions bar) (nreverse action-objs)
          (%tb-on-close bar) on-close
          (%tb-dash-pending-p bar) nil
          (ui-label-text (%tb-title-lbl bar)) (string-upcase (or title "TRANSIENT"))
          (ui-label-text (%tb-prefix-lbl bar))
          (if flags "Flags: -x  ·  Run: key  ·  Esc: cancel" "Run: key  ·  Esc: cancel")
          (ui-visible-p (%tb-flags-row bar)) (not (null flag-widgets))
          (ui-visible-p bar) t)
    (ui-rebuild-children (%tb-flags-row bar)
                         (if flag-widgets
                             (cons (ui-lbl "FLAGS:" :font :mono-small :color-role :muted)
                                   (nreverse flag-widgets))
                             nil))
    (ui-rebuild-children (%tb-actions-row bar)
                         (cons (ui-lbl "ACTIONS:" :font :mono-small :color-role :muted)
                               (nreverse action-widgets)))
    (let ((root (ui-root-of bar)))
      (when root
        (ui-invalidate root :layout t)
        (ui-focus root bar)))
    bar))

(defun %tb-keysym-char (ks)
  (when (and (integerp ks) (<= #x20 ks #x7e))
    (code-char ks)))

(defmethod ui-handle-key ((bar ui-transient-bar) kc ks mods state)
  (declare (ignore kc))
  (when (and (= state 1) (transient-open-p bar) (zerop (logand mods #x4c)))
    (cond
      ;; Esc cancels pending `-` or closes transient
      ((= ks #xff1b)
       (if (%tb-dash-pending-p bar)
           (progn
             (setf (%tb-dash-pending-p bar) nil
                   (ui-label-text (%tb-prefix-lbl bar)) "Flags: -x  ·  Run: key  ·  Esc: cancel")
             (ui-invalidate bar))
           (transient-close bar))
       t)
      ;; `q` closes transient unless bound as an action key
      ((and (not (%tb-dash-pending-p bar)) (= ks #x71)
            (not (find "q" (%tb-actions bar) :key #'ta-key :test #'string=)))
       (transient-close bar) t)
      ;; `-` starts a flag toggle prefix
      ((and (not (%tb-dash-pending-p bar)) (= ks #x2d) (%tb-flags bar))
       (setf (%tb-dash-pending-p bar) t
             (ui-label-text (%tb-prefix-lbl bar)) "Flag prefix: -_  (press flag letter)")
       (ui-invalidate bar)
       t)
      ;; Pending `-` + letter -> toggle matching flag
      ((%tb-dash-pending-p bar)
       (let ((ch (%tb-keysym-char ks)))
         (setf (%tb-dash-pending-p bar) nil)
         (if ch
             (let ((key (format nil "-~C" ch)))
               (or (progn (transient-toggle-flag bar key) t)))
             t)))
      ;; Single action key
      (t
       (let ((ch (%tb-keysym-char ks)))
         (when ch
           (transient-trigger-action bar (string ch))))))))
