;;;; Generix Passwords — Native Motif/CDE × Chroma Lithograph read-only
;;;; password vault browser, ephemeral reveal inspector, auto-clearing Wayland
;;;; clipboard manager, idle/screen-lock auto-lock, and Command Palette quick-copy.

(in-package #:generix.passwords)

;;; ---------------------------------------------------------------------------
;;; 1. Visual Helpers & Theme-Adaptive Pill Colors (0 B at Render Time)
;;; ---------------------------------------------------------------------------

(defun %entry-kind-pill (kind)
  (case kind
    (:login    "LOG")
    (:note     "NOTE")
    (:card     "CARD")
    (:identity "ID")
    (:ssh-key  "SSH")
    (otherwise "ITEM")))

(defun %entry-kind-colors (theme kind)
  "Return (VALUES BG-RGBA FG-RGBA) for vault entry KIND without allocating."
  (case kind
    (:login    (values (theme-ok-bg theme) (theme-ok-fg theme)))
    (:note     (values (theme-warn-bg theme) (theme-warn-fg theme)))
    (:card     (values (theme-well-dim-bg theme) (theme-syn-num theme)))
    (:ssh-key  (values (theme-well-dim-bg theme) (theme-syn-kw theme)))
    (otherwise (values (theme-well-dim-bg theme) (theme-muted-fg theme)))))

(defun %state-led-role (state)
  (case state
    (:unlocked        :ok)
    (:locked          :warn)
    (:unauthenticated :warn)
    (:missing         :err)
    (:error           :err)
    (otherwise        :muted)))

(defun %state-badge-caption (state)
  (case state
    (:unlocked        "UNLOCKED")
    (:locked          "LOCKED")
    (:unauthenticated "LOGIN REQUIRED")
    (:missing         "CLI MISSING")
    (:error           "ERROR")
    (otherwise        "CHECKING...")))

(defun %field-display-label (field)
  (case field
    (:password "password")
    (:totp     "TOTP code")
    (:notes    "secure note")
    (:username "username")
    (:uri      "URI")
    (otherwise "field")))

(defun %now-ticks ()
  (get-internal-real-time))

(defun %seconds-to-ticks (sec)
  (* sec internal-time-units-per-second))

(defun %ticks-remaining-sec (deadline now)
  (if (and deadline (> deadline now))
      (ceiling (- deadline now) internal-time-units-per-second)
      0))

(defun %inspect-vault-metadata (obj)
  (when (and obj (boundp 'session:*active-session*) session:*active-session*)
    (when (find-command 'open-inspector)
      (ignore-errors (invoke-command 'open-inspector nil)))
    (when (find-command 'inspect-anything)
      (ignore-errors (invoke-command 'inspect-anything obj)))
    obj))

;;; ---------------------------------------------------------------------------
;;; 2. Zero-Allocation Vault Entry List Widget (VAULT-ENTRY-LIST-VIEW)
;;; ---------------------------------------------------------------------------

(defconstant +vault-row-h+ 44)

(defstruct (vault-row-cache (:conc-name vrow-))
  entry
  (kind :login :type keyword)
  (pill-str "LOG" :type string)
  (pill-w 42 :type fixnum)
  (name-str "" :type string)
  (name-w 60 :type fixnum)
  (fav-p nil)
  (totp-p nil)
  (folder-str "" :type string)
  (folder-w 0 :type fixnum)
  (sub-str "" :type string))

(defclass vault-entry-list-view (ui-node)
  ((rows           :initform #() :accessor vault-list-rows)
   (selected-index :initform -1  :accessor vault-list-selected-index)
   (hovered-index  :initform -1  :accessor vault-list-hovered-index)
   (on-select      :initarg :on-select :initform nil :accessor vault-list-on-select))
  (:default-initargs :focusable-p t :min-w 260 :min-h 120)
  (:documentation "Zero-allocation two-line vault entry list showing kind pills, names, 2FA badges, folders, and usernames/hosts."))

(defun vault-list-selected (widget)
  (let ((rows (vault-list-rows widget))
        (idx (vault-list-selected-index widget)))
    (when (and (<= 0 idx) (< idx (length rows)))
      (vrow-entry (svref rows idx)))))

(defun vault-list-rebuild-cache (widget entries &key keep-id)
  "Pre-compute row strings and widths for ENTRIES so UI-RENDER allocates 0 B."
  (let* ((n (length entries))
         (vec (make-array n))
         (new-sel 0))
    (loop for e in entries for i from 0 do
      (when (and keep-id (string= keep-id (vault-entry-id e)))
        (setf new-sel i))
      (let* ((kind (vault-entry-kind e))
             (pill (%entry-kind-pill kind))
             (pill-w (max 42 (+ 10 (measure-text pill :font :mono-small))))
             (name (vault-entry-name e))
             (name-w (measure-text name :font :ui-bold))
             (folder (vault-entry-folder-name e))
             (folder-w (if (plusp (length folder)) (measure-text folder :font :mono-small) 0))
             (uname (vault-entry-username e))
             (host (vault-entry-primary-host e))
             (card-info (when (and (eq kind :card) (plusp (length (vault-entry-card-last4 e))))
                          (format nil "~A •••• ~A"
                                  (if (plusp (length (vault-entry-card-brand e)))
                                      (vault-entry-card-brand e) "Card")
                                  (vault-entry-card-last4 e))))
             (sub (cond
                    ((and (plusp (length uname)) (plusp (length host)))
                     (format nil "~A  ·  ~A" uname host))
                    ((plusp (length uname)) uname)
                    (card-info card-info)
                    ((plusp (length host)) host)
                    ((plusp (length folder)) folder)
                    (t (string-capitalize (symbol-name kind))))))
        (setf (svref vec i)
              (make-vault-row-cache
               :entry e
               :kind kind
               :pill-str pill
               :pill-w pill-w
               :name-str name
               :name-w name-w
               :fav-p (vault-entry-favorite-p e)
               :totp-p (vault-entry-has-totp-p e)
               :folder-str folder
               :folder-w folder-w
               :sub-str sub))))
    (setf (vault-list-rows widget) vec
          (vault-list-selected-index widget)
          (if (zerop n) -1 (max 0 (min new-sel (1- n)))))
    (ui-invalidate widget :layout t)))

(defun vault-list-select-index (widget idx &key notify)
  (let* ((rows (vault-list-rows widget))
         (n (length rows)))
    (when (plusp n)
      (let ((clamped (max 0 (min idx (1- n)))))
        (setf (vault-list-selected-index widget) clamped)
        (ui-invalidate widget)
        (when (and notify (vault-list-on-select widget))
          (funcall (vault-list-on-select widget) (vrow-entry (svref rows clamped))))
        clamped))))

(defmethod ui-measure ((w vault-entry-list-view) width height)
  (declare (ignore height))
  (let ((n (length (vault-list-rows w))))
    (values (max (ui-min-w w) width)
            (max (ui-min-h w) (max 64 (* n +vault-row-h+))))))

(defmethod ui-render ((w vault-entry-list-view) c theme root)
  ;; Strictly zero allocations: renders solely from pre-cached VROW-* fields.
  (let* ((x (ui-draw-x w root))
         (y (ui-draw-y w root))
         (ww (ui-w w))
         (wh (ui-h w))
         (rows (vault-list-rows w))
         (count (length rows))
         (sel (vault-list-selected-index w))
         (hov (vault-list-hovered-index w))
         (well-bg (theme-well-base theme))
         (cur-bg (theme-cur-line-bg theme))
         (dim-bg (theme-well-dim-bg theme))
         (fg (theme-well-fg theme))
         (muted (theme-muted-fg theme))
         (warn-fg (theme-warn-fg theme))
         (ok-fg (theme-ok-fg theme))
         (ok-bg (theme-ok-bg theme))
         (hair (theme-hairline theme))
         (accent (theme-active-base theme)))
    (canvas-fill-rect c x y ww wh well-bg)
    (when (zerop count)
      (canvas-draw-text c "No vault entries match the current filter/search."
                        (+ x 12) (+ y 16) muted :font :ui)
      (return-from ui-render nil))
    (dotimes (i count)
      (let* ((row (svref rows i))
             (ry (+ y (* i +vault-row-h+))))
        (when (and (< ry (+ y wh)) (> (+ ry +vault-row-h+) y))
          (cond
            ((= i sel)
             (canvas-fill-rect c x ry ww +vault-row-h+ cur-bg)
             (canvas-fill-rect c x ry 3 +vault-row-h+ accent))
            ((= i hov)
             (canvas-fill-rect c x ry ww +vault-row-h+ dim-bg)))
          ;; Line 1: Kind pill, star (if favorite), title, right-aligned 2FA pill + folder
          (let ((cx (+ x 8))
                (ly1 (+ ry 5))
                (pw (vrow-pill-w row)))
            (multiple-value-bind (pbg pfg) (%entry-kind-colors theme (vrow-kind row))
              (canvas-fill-rect c cx ly1 pw 17 pbg)
              (canvas-draw-text c (vrow-pill-str row) (+ cx 5) (+ ly1 2) pfg :font :mono-small))
            (incf cx (+ pw 8))
            (when (vrow-fav-p row)
              (canvas-draw-text c "*" cx (+ ly1 1) warn-fg :font :ui-bold)
              (incf cx 12))
            (let* ((right-x (+ x ww -8))
                   (totp-x (if (vrow-totp-p row) (- right-x 32) right-x))
                   (folder-x (if (plusp (vrow-folder-w row))
                                 (- totp-x (vrow-folder-w row) 8)
                                 totp-x))
                   (name-max (max 24 (- folder-x cx 6))))
              (with-widget-clip (c cx (- ly1 1) name-max 20)
                (canvas-draw-text c (vrow-name-str row) cx (+ ly1 1) fg :font :ui-bold))
              (when (and (plusp (vrow-folder-w row)) (> folder-x (+ cx 30)))
                (canvas-draw-text c (vrow-folder-str row) folder-x (+ ly1 2) muted :font :mono-small))
              (when (and (vrow-totp-p row) (> totp-x (+ cx 24)))
                (canvas-fill-rect c totp-x ly1 30 16 ok-bg)
                (canvas-draw-text c "2FA" (+ totp-x 4) (+ ly1 1) ok-fg :font :mono-small))))
          ;; Line 2: username / host / card summary
          (let ((ly2 (+ ry 25)))
            (with-widget-clip (c (+ x 58) ly2 (max 0 (- ww 66)) 16)
              (canvas-draw-text c (vrow-sub-str row) (+ x 58) ly2 muted :font :mono-small)))
          (canvas-fill-rect c (+ x 6) (+ ry +vault-row-h+ -1) (max 0 (- ww 12)) 1 hair))))))

(defmethod ui-pointer-action ((w vault-entry-list-view) (button (eql 272)))
  (values :select "Select vault entry"))
(defmethod ui-pointer-action ((w vault-entry-list-view) (button (eql 273)))
  (values :inspect "Inspect VAULT-ENTRY metadata"))

(defmethod ui-handle-pointer ((w vault-entry-list-view) phase x y button mods)
  (declare (ignore x mods))
  (let* ((rows (vault-list-rows w))
         (n (length rows))
         (idx (if (plusp n) (floor (- y (ui-y w)) +vault-row-h+) -1))
         (valid (and (<= 0 idx) (< idx n))))
    (case phase
      (:motion
       (let ((next (if valid idx -1)))
         (unless (= next (vault-list-hovered-index w))
           (setf (vault-list-hovered-index w) next)
           (ui-invalidate w)))
       t)
      (:press
       (when valid
         (cond
           ((= button 272)
            (vault-list-select-index w idx :notify t)
            t)
           ((= button 273)
            (%inspect-vault-metadata (vrow-entry (svref rows idx)))
            t)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Passwords Application State & Security Hygiene
;;; ---------------------------------------------------------------------------

(defparameter +backend-options+
  '((:bitwarden . "Bitwarden CLI")
    (:mock      . "Mock Vault"))
  "Selectable vault backends for the Passwords backend cycle button.")

(defparameter +category-options+
  '((:all       . "All")
    (:login     . "Logins")
    (:favorites . "Favorites")
    (:totp      . "2FA")
    (:note      . "Notes")
    (:card      . "Cards"))
  "Filter chips for browsing read-only vault entries.")

(defvar *active-passwords-apps* nil
  "Live PASSWORDS-APP instances serviced by POLL-PASSWORDS.")

(defvar *passwords-window* nil
  "Singleton native window for OPEN-PASSWORDS.")

(defvar *initial-vault-backend* nil
  "Dynamically bound backend for OPEN-PASSWORDS tests and explicit launches.")

(defvar *initial-passwords-sync-p* nil
  "When T, PASSWORDS-APP executes backend operations synchronously (for deterministic tests).")

(defclass passwords-app (ui-window-app)
  ((backend         :initarg :backend :initform nil :accessor pwd-app-backend)
   (backend-choice  :initarg :backend-choice :initform :bitwarden :accessor pwd-app-backend-choice)
   (sync-p          :initarg :sync-p :initform nil :accessor %pwd-sync-p)
   (status-info     :initform (make-vault-status-info :state :locked) :accessor pwd-app-status-info)
   (folders         :initform nil :accessor pwd-app-folders)
   (entries         :initform nil :accessor pwd-app-entries)
   (filtered        :initform nil :accessor pwd-app-filtered-entries)
   (selected        :initform nil :accessor pwd-app-selected-entry)
   (category        :initform :all :accessor pwd-app-category)
   (folder-id       :initform nil :accessor pwd-app-folder-id)
   (search-query    :initform "" :accessor pwd-app-search-query)
   (busy-p          :initform nil :accessor %pwd-busy-p)
   (closed-p        :initform nil :accessor %pwd-closed-p)
   (inbox           :initform (async:make-async-channel) :reader %pwd-inbox)
   (op-seq          :initform 0 :accessor %pwd-op-seq)
   ;; Idle auto-lock tracking (fixnum internal-real-time ticks -> 0 B poll)
   (idle-deadline   :initform nil :accessor %pwd-idle-deadline)
   ;; Clipboard auto-clear tracking (stores ONLY FNV-1a hash + length, never plaintext!)
   (clip-hash       :initform nil :accessor %pwd-clip-hash)
   (clip-len        :initform 0   :accessor %pwd-clip-len)
   (clip-label      :initform ""  :accessor %pwd-clip-label)
   (clip-deadline   :initform nil :accessor %pwd-clip-deadline)
   (clip-last-sec   :initform -1  :accessor %pwd-clip-last-sec)
   ;; Ephemeral reveal state (scrubbed on hide, selection change, lock, timeout, or close)
   (reveal-secret   :initform nil :accessor %pwd-reveal-secret)
   (reveal-field    :initform nil :accessor pwd-app-reveal-field)
   (reveal-entry-id :initform nil :accessor %pwd-reveal-entry-id)
   (reveal-deadline :initform nil :accessor %pwd-reveal-deadline)
   (reveal-last-sec :initform -1  :accessor %pwd-reveal-last-sec)
   ;; Widget references
   (w-backend-btn   :initform nil :accessor %w-backend-btn)
   (w-status-led    :initform nil :accessor %w-status-led)
   (w-status-pill   :initform nil :accessor %w-status-pill)
   (w-sync-btn      :initform nil :accessor %w-sync-btn)
   (w-lock-btn      :initform nil :accessor %w-lock-btn)
   (w-clip-banner   :initform nil :accessor %w-clip-banner)
   (w-clip-lbl      :initform nil :accessor %w-clip-lbl)
   (w-deck          :initform nil :accessor %w-deck)
   ;; Setup / unauthenticated card widgets
   (w-setup-title   :initform nil :accessor %w-setup-title)
   (w-setup-body    :initform nil :accessor %w-setup-body)
   ;; Locked gate widgets
   (w-gate-meta     :initform nil :accessor %w-gate-meta)
   (w-gate-input    :initform nil :accessor %w-gate-input)
   (w-gate-error    :initform nil :accessor %w-gate-error)
   ;; Unlocked browser widgets
   (w-cat-bar       :initform nil :accessor %w-cat-bar)
   (w-folder-btn    :initform nil :accessor %w-folder-btn)
   (w-search-in     :initform nil :accessor %w-search-in)
   (w-list          :initform nil :accessor %w-list)
   (w-scroll        :initform nil :accessor %w-scroll)
   ;; Detail pane widgets
   (w-det-name      :initform nil :accessor %w-det-name)
   (w-det-badge     :initform nil :accessor %w-det-badge)
   (w-det-sub       :initform nil :accessor %w-det-sub)
   (w-det-meta      :initform nil :accessor %w-det-meta)
   (w-det-uris      :initform nil :accessor %w-det-uris)
   (w-btn-copy-user :initform nil :accessor %w-btn-copy-user)
   (w-btn-copy-pw   :initform nil :accessor %w-btn-copy-pw)
   (w-btn-copy-totp :initform nil :accessor %w-btn-copy-totp)
   (w-btn-copy-note :initform nil :accessor %w-btn-copy-note)
   (w-btn-copy-uri  :initform nil :accessor %w-btn-copy-uri)
   (w-btn-rev-pw    :initform nil :accessor %w-btn-rev-pw)
   (w-btn-rev-totp  :initform nil :accessor %w-btn-rev-totp)
   (w-btn-rev-note  :initform nil :accessor %w-btn-rev-note)
   (w-btn-hide-rev  :initform nil :accessor %w-btn-hide-rev)
   (w-reveal-hdr    :initform nil :accessor %w-reveal-hdr)
   (w-reveal-val    :initform nil :accessor %w-reveal-val)
   (w-footer-status :initform nil :accessor %w-footer-status))
  (:documentation "Read-only Generix Passwords desktop application backed by VAULT-PROTOCOL."))

(defmethod print-object ((app passwords-app) stream)
  (print-unreadable-object (app stream :type t)
    (format stream "~A [~A]" (pwd-app-backend-choice app) (pwd-app-state app))))

(defmethod agent:serialize-for-agent ((app passwords-app) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :passwords-app "Passwords (Read-Only)"
    :fields (agent:context-fields
             "Backend" (pwd-app-backend-choice app)
             "State" (pwd-app-state app)
             "Entry Count" (length (pwd-app-entries app))
             "Secrets" "[redacted]")
    :body nil))

(defun pwd-app-state (app)
  "Return the current vault state keyword (:MISSING :UNAUTHENTICATED :LOCKED :UNLOCKED :ERROR)."
  (if (pwd-app-status-info app)
      (vault-status-state (pwd-app-status-info app))
      :locked))

(defun pwd-app-clipboard-active-p (app)
  "Return T when APP is currently tracking an auto-expiring secret on the clipboard."
  (not (null (%pwd-clip-deadline app))))

(defun pwd-app-clipboard-remaining-sec (app)
  "Return remaining seconds before APP auto-clears the clipboard (0 when inactive)."
  (%ticks-remaining-sec (%pwd-clip-deadline app) (%now-ticks)))

(defun pwd-app-reveal-active-p (app)
  "Return T when APP is currently showing an ephemeral revealed secret."
  (not (null (%pwd-reveal-deadline app))))

(defun pwd-app-reveal-remaining-sec (app)
  "Return remaining seconds before APP auto-hides the revealed secret (0 when hidden)."
  (%ticks-remaining-sec (%pwd-reveal-deadline app) (%now-ticks)))

(defmethod win:app-title ((app passwords-app))
  "Passwords")

;;; ---------------------------------------------------------------------------
;;; 4. Status, Clipboard Auto-Clear & Ephemeral Reveal Management
;;; ---------------------------------------------------------------------------

(defun %pwd-touch-activity (app)
  "Reset APP's idle auto-lock deadline when the vault is unlocked."
  (if (eq :unlocked (pwd-app-state app))
      (setf (%pwd-idle-deadline app)
            (+ (%now-ticks) (%seconds-to-ticks (max 15 *vault-idle-lock-seconds*))))
      (setf (%pwd-idle-deadline app) nil)))

(defun %pwd-set-footer (app text &key error-p)
  (let ((lbl (%w-footer-status app)))
    (when lbl
      (setf (ui-label-text lbl) (or text "")
            (label-color-role lbl) (if error-p :err :well)))))

(defun %pwd-active-hal-backend ()
  (let ((sess (and (boundp 'session:*active-session*) session:*active-session*)))
    (when sess
      (let ((eng (session:session-engine sess)))
        (and eng (generix.tier1:engine-backend eng))))))

(defun %pwd-write-clipboard (text)
  (let ((hal (%pwd-active-hal-backend)))
    (when hal
      (ignore-errors (generix.hal:backend-clipboard-set hal text))
      t)))

(defun %pwd-read-clipboard ()
  (let ((hal (%pwd-active-hal-backend)))
    (when hal
      (ignore-errors (generix.hal:backend-clipboard-get hal)))))

(defun %pwd-update-clip-banner (app &optional force-sec)
  (let* ((banner (%w-clip-banner app))
         (lbl (%w-clip-lbl app))
         (active (pwd-app-clipboard-active-p app)))
    (when banner
      (setf (ui-visible-p banner) active))
    (when (and active lbl)
      (let ((sec (or force-sec (pwd-app-clipboard-remaining-sec app))))
        (unless (= sec (%pwd-clip-last-sec app))
          (setf (%pwd-clip-last-sec app) sec
                (ui-label-text lbl)
                (format nil "Clipboard holds ~A — auto-clears in ~Ds"
                        (%pwd-clip-label app) sec)))))))

(defun pwd-app-clear-clipboard (app &key force-p)
  "Clear the Wayland clipboard if it still matches APP's last copied secret (or when FORCE-P).
Always disarms the clipboard auto-clear timer."
  (let ((expected-hash (%pwd-clip-hash app))
        (expected-len (%pwd-clip-len app))
        (cleared-p nil))
    (when (or force-p expected-hash)
      (let ((cur (%pwd-read-clipboard)))
        (unwind-protect
             (when (or force-p
                       (and (stringp cur)
                            (= (length cur) expected-len)
                            (= (fnv1a-64-string cur) expected-hash)))
               (%pwd-write-clipboard "")
               (setf cleared-p t))
          (scrub-string cur))))
    (setf (%pwd-clip-hash app) nil
          (%pwd-clip-len app) 0
          (%pwd-clip-label app) ""
          (%pwd-clip-deadline app) nil
          (%pwd-clip-last-sec app) -1)
    (%pwd-update-clip-banner app)
    (when cleared-p
      (%pwd-set-footer app "Clipboard cleared."))
    cleared-p))

(defun %pwd-arm-clipboard (app secret label &key (auto-clear-p t))
  "Copy SECRET onto the Wayland clipboard and arm the ownership-checked auto-clear timer."
  (let ((written (%pwd-write-clipboard secret)))
    (if (and written auto-clear-p)
        (let ((sec (max 5 *clipboard-clear-seconds*)))
          (setf (%pwd-clip-hash app) (fnv1a-64-string secret)
                (%pwd-clip-len app) (length secret)
                (%pwd-clip-label app) label
                (%pwd-clip-deadline app) (+ (%now-ticks) (%seconds-to-ticks sec))
                (%pwd-clip-last-sec app) -1)
          (%pwd-update-clip-banner app sec)
          (%pwd-set-footer app (format nil "Copied ~A (auto-clears in ~Ds)." label sec)))
        (%pwd-set-footer app (if written
                                 (format nil "Copied ~A." label)
                                 (format nil "Copied ~A (no Wayland clipboard attached)." label))))
    written))

(defun pwd-app-hide-reveal (app)
  "Hide any revealed secret immediately and scrub its buffer."
  (scrub-string (%pwd-reveal-secret app))
  (setf (%pwd-reveal-secret app) nil
        (pwd-app-reveal-field app) nil
        (%pwd-reveal-entry-id app) nil
        (%pwd-reveal-deadline app) nil
        (%pwd-reveal-last-sec app) -1)
  (when (%w-reveal-hdr app)
    (setf (ui-label-text (%w-reveal-hdr app)) "SECRET INSPECTOR  (hidden by default)"))
  (when (%w-reveal-val app)
    (setf (ui-label-text (%w-reveal-val app)) "••••••••••••  (use Copy actions above, or Reveal briefly)"
          (label-color-role (%w-reveal-val app)) :muted))
  (when (%w-btn-hide-rev app)
    (setf (ui-visible-p (%w-btn-hide-rev app)) nil))
  t)

(defun %pwd-update-reveal-header (app &optional force-sec)
  (when (and (pwd-app-reveal-active-p app) (%w-reveal-hdr app))
    (let ((sec (or force-sec (pwd-app-reveal-remaining-sec app))))
      (unless (= sec (%pwd-reveal-last-sec app))
        (setf (%pwd-reveal-last-sec app) sec
              (ui-label-text (%w-reveal-hdr app))
              (format nil "REVEALED ~A  (auto-hides in ~Ds)"
                      (string-upcase (%field-display-label (pwd-app-reveal-field app)))
                      sec))))))

(defun %pwd-show-reveal (app entry-id field secret)
  (pwd-app-hide-reveal app)
  (let* ((sec (max 5 *reveal-auto-hide-seconds*))
         (totp-note (when (eq field :totp)
                      (format nil "  (~Ds left in window)" (totp-seconds-remaining))))
         (display (if totp-note
                      (concatenate 'string secret totp-note)
                      (copy-seq secret))))
    (setf (%pwd-reveal-secret app) display
          (pwd-app-reveal-field app) field
          (%pwd-reveal-entry-id app) entry-id
          (%pwd-reveal-deadline app) (+ (%now-ticks) (%seconds-to-ticks sec))
          (%pwd-reveal-last-sec app) -1)
    (%pwd-update-reveal-header app sec)
    (when (%w-reveal-val app)
      (setf (ui-label-text (%w-reveal-val app)) display
            (label-color-role (%w-reveal-val app)) :ok))
    (when (%w-btn-hide-rev app)
      (setf (ui-visible-p (%w-btn-hide-rev app)) t))
    (%pwd-set-footer app (format nil "Revealed ~A (auto-hides in ~Ds)."
                                 (%field-display-label field) sec))))

;;; ---------------------------------------------------------------------------
;;; 5. Filtering, Detail Rendering & Deck State Transitions
;;; ---------------------------------------------------------------------------

(defun %pwd-entry-matches-p (entry category folder-id query-down)
  (and (case category
         (:all       t)
         (:login     (eq (vault-entry-kind entry) :login))
         (:favorites (vault-entry-favorite-p entry))
         (:totp      (vault-entry-has-totp-p entry))
         (:note      (eq (vault-entry-kind entry) :note))
         (:card      (eq (vault-entry-kind entry) :card))
         (otherwise  t))
       (or (null folder-id)
           (and (vault-entry-folder-id entry)
                (string= folder-id (vault-entry-folder-id entry))))
       (or (zerop (length query-down))
           (search query-down (string-downcase (vault-entry-name entry)))
           (search query-down (string-downcase (vault-entry-username entry)))
           (search query-down (string-downcase (vault-entry-primary-host entry)))
           (search query-down (string-downcase (vault-entry-folder-name entry))))))

(defun %pwd-sync-detail (app)
  (let ((e (pwd-app-selected-entry app)))
    (when (and (pwd-app-reveal-active-p app)
               (or (null e)
                   (not (equal (vault-entry-id e) (%pwd-reveal-entry-id app)))))
      (pwd-app-hide-reveal app))
    (cond
      ((null e)
       (when (%w-det-name app) (setf (ui-label-text (%w-det-name app)) "No entry selected"))
       (when (%w-det-badge app)
         (setf (ui-badge-caption (%w-det-badge app)) "--"
               (ui-badge-color-role (%w-det-badge app)) :muted))
       (when (%w-det-sub app) (setf (ui-label-text (%w-det-sub app)) ""))
       (when (%w-det-meta app) (setf (ui-label-text (%w-det-meta app)) ""))
       (when (%w-det-uris app) (setf (ui-label-text (%w-det-uris app)) ""))
       (dolist (btn (list (%w-btn-copy-user app) (%w-btn-copy-pw app) (%w-btn-copy-totp app)
                          (%w-btn-copy-note app) (%w-btn-copy-uri app)
                          (%w-btn-rev-pw app) (%w-btn-rev-totp app) (%w-btn-rev-note app)))
         (when btn (setf (ui-visible-p btn) nil))))
      (t
       (let ((has-user (plusp (length (vault-entry-username e))))
             (has-uri  (not (null (vault-entry-uris e))))
             (has-pw   (vault-entry-has-password-p e))
             (has-totp (vault-entry-has-totp-p e))
             (has-note (vault-entry-has-notes-p e)))
         (when (%w-det-name app)
           (setf (ui-label-text (%w-det-name app))
                 (if (vault-entry-favorite-p e)
                     (format nil "* ~A" (vault-entry-name e))
                     (vault-entry-name e))))
         (when (%w-det-badge app)
           (setf (ui-badge-caption (%w-det-badge app)) (%entry-kind-pill (vault-entry-kind e))
                 (ui-badge-color-role (%w-det-badge app))
                 (case (vault-entry-kind e)
                   (:login :ok) (:note :warn) (:ssh-key :kw) (otherwise :accent))))
         (when (%w-det-sub app)
           (setf (ui-label-text (%w-det-sub app))
                 (cond
                   ((and has-user (plusp (length (vault-entry-primary-host e))))
                    (format nil "~A  ·  ~A" (vault-entry-username e) (vault-entry-primary-host e)))
                   (has-user (vault-entry-username e))
                   ((and (eq (vault-entry-kind e) :card) (plusp (length (vault-entry-card-last4 e))))
                    (format nil "~A ending in ~A"
                            (if (plusp (length (vault-entry-card-brand e)))
                                (vault-entry-card-brand e) "Card")
                            (vault-entry-card-last4 e)))
                   (t (or (vault-entry-folder-name e) "")))))
         (when (%w-det-meta app)
           (setf (ui-label-text (%w-det-meta app))
                 (format nil "Folder: ~A   |   2FA: ~A   |   ID: ~A"
                         (if (plusp (length (vault-entry-folder-name e)))
                             (vault-entry-folder-name e) "(None)")
                         (if has-totp "Yes" "No")
                         (vault-entry-id e))))
         (when (%w-det-uris app)
           (setf (ui-label-text (%w-det-uris app))
                 (if has-uri
                     (format nil "URI: ~{~A~^, ~}" (vault-entry-uris e))
                     (if (plusp (length (vault-entry-revision-date e)))
                         (format nil "Revised: ~A" (vault-entry-revision-date e))
                         "Read-only metadata view — secrets fetched only on Copy or Reveal."))))
         (when (%w-btn-copy-user app) (setf (ui-visible-p (%w-btn-copy-user app)) has-user))
         (when (%w-btn-copy-pw app)   (setf (ui-visible-p (%w-btn-copy-pw app)) has-pw))
         (when (%w-btn-copy-totp app) (setf (ui-visible-p (%w-btn-copy-totp app)) has-totp))
         (when (%w-btn-copy-note app) (setf (ui-visible-p (%w-btn-copy-note app)) has-note))
         (when (%w-btn-copy-uri app)  (setf (ui-visible-p (%w-btn-copy-uri app)) has-uri))
         (when (%w-btn-rev-pw app)    (setf (ui-visible-p (%w-btn-rev-pw app)) has-pw))
         (when (%w-btn-rev-totp app)  (setf (ui-visible-p (%w-btn-rev-totp app)) has-totp))
         (when (%w-btn-rev-note app)  (setf (ui-visible-p (%w-btn-rev-note app)) has-note)))))))

(defun %pwd-rebuild-folder-options (app)
  (let ((btn (%w-folder-btn app)))
    (when btn
      (let ((opts (cons (cons nil "All Folders")
                        (mapcar (lambda (f) (cons (vault-folder-id f) (vault-folder-name f)))
                                (pwd-app-folders app)))))
        (setf (cycle-options btn) opts)
        (unless (assoc (pwd-app-folder-id app) opts :test #'equal)
          (setf (pwd-app-folder-id app) nil))
        (setf (ui-value btn) (pwd-app-folder-id app))))))

(defun %pwd-apply-filter (app)
  (let* ((q (string-downcase (string-trim '(#\Space #\Tab) (or (pwd-app-search-query app) ""))))
         (cat (pwd-app-category app))
         (fid (pwd-app-folder-id app))
         (keep-id (and (pwd-app-selected-entry app) (vault-entry-id (pwd-app-selected-entry app))))
         (filtered (remove-if-not (lambda (e) (%pwd-entry-matches-p e cat fid q))
                                  (pwd-app-entries app))))
    (setf (pwd-app-filtered-entries app) filtered)
    (when (%w-list app)
      (vault-list-rebuild-cache (%w-list app) filtered :keep-id keep-id)
      (setf (pwd-app-selected-entry app) (vault-list-selected (%w-list app))))
    (%pwd-sync-detail app)
    filtered))

(defun %pwd-sync-chrome-for-state (app)
  (let* ((st (pwd-app-status-info app))
         (state (vault-status-state st))
         (unlocked-p (eq state :unlocked))
         (deck-idx (case state
                     ((:missing :unauthenticated :error) 0)
                     (:locked 1)
                     (:unlocked 2)
                     (otherwise 1))))
    (when (%w-status-led app)
      (setf (led-state (%w-status-led app)) (%state-led-role state)))
    (when (%w-status-pill app)
      (setf (ui-badge-caption (%w-status-pill app))
            (if unlocked-p
                (format nil "UNLOCKED  (~D ITEMS)" (length (pwd-app-entries app)))
                (%state-badge-caption state))
            (ui-badge-color-role (%w-status-pill app)) (%state-led-role state)))
    (when (%w-sync-btn app) (setf (ui-visible-p (%w-sync-btn app)) unlocked-p))
    (when (%w-lock-btn app) (setf (ui-visible-p (%w-lock-btn app)) unlocked-p))
    (when (%w-deck app) (setf (ui-selected-index (%w-deck app)) deck-idx))
    (case state
      ((:missing :unauthenticated :error)
       (when (%w-setup-title app)
         (setf (ui-label-text (%w-setup-title app))
               (case state
                 (:missing "Official Bitwarden CLI (`bw`) Not Installed")
                 (:unauthenticated "One-Time Terminal Login Required")
                 (otherwise "Vault Status Error"))))
       (when (%w-setup-body app)
         (setf (ui-label-text (%w-setup-body app))
               (case state
                 (:missing
                  "Install the official Bitwarden CLI (`bw`) onto your PATH or ~/.local/bin, then run `bw login` once in a terminal and click Refresh Status. You can also switch to Mock Vault to inspect the UI offline.")
                 (:unauthenticated
                  "For security, initial account login and 2FA stay in the official CLI. Open a terminal, run `bw login` (or `bw config server <url>` then `bw login` for self-hosted Vaultwarden), and click Refresh Status.")
                 (otherwise (vault-status-message st))))))
      (:locked
       (when (%w-gate-meta app)
         (setf (ui-label-text (%w-gate-meta app))
               (format nil "Account: ~A   |   Server: ~A"
                       (if (plusp (length (vault-status-user-email st)))
                           (vault-status-user-email st) "(configured in bw)")
                       (if (plusp (length (vault-status-server-url st)))
                           (vault-status-server-url st) "https://vault.bitwarden.com"))))
       (when (%w-gate-input app)
         (ui-focus (ui-app-root app) (%w-gate-input app)))))
    (%pwd-touch-activity app)))

;;; ---------------------------------------------------------------------------
;;; 6. Vault Actions (Async Worker Thread or Sync Test Mode)
;;; ---------------------------------------------------------------------------

(defun %pwd-dispatch (app op-name worker-fn)
  "Run WORKER-FN synchronously in test mode, or on a background worker thread posting to APP's inbox."
  (let ((seq (incf (%pwd-op-seq app)))
        (inbox (%pwd-inbox app)))
    (setf (%pwd-busy-p app) t)
    (cond
      ((%pwd-sync-p app)
       (let ((msg (funcall worker-fn seq)))
         (when msg (%pwd-handle-reply app msg))))
      (t
       (async:submit-async-job
        (lambda ()
          (let ((msg (funcall worker-fn seq)))
            (when msg (async:channel-post inbox msg))))
        :name (format nil "passwords-~A" op-name))))))

(defun %pwd-handle-reply (app msg)
  (let ((tag (first msg))
        (seq (second msg)))
    (unless (or (eq tag :palette-copy) (= seq (%pwd-op-seq app)))
      (return-from %pwd-handle-reply nil))
    (setf (%pwd-busy-p app) nil)
    (case tag
      (:status
       (destructuring-bind (status folders entries) (cddr msg)
         (setf (pwd-app-status-info app) status)
         (if (eq (vault-status-state status) :unlocked)
             (setf (pwd-app-folders app) folders
                   (pwd-app-entries app) entries)
             (setf (pwd-app-folders app) nil
                   (pwd-app-entries app) nil
                   (pwd-app-filtered-entries app) nil
                   (pwd-app-selected-entry app) nil))
         (%pwd-rebuild-folder-options app)
         (%pwd-apply-filter app)
         (%pwd-sync-chrome-for-state app)
         (%pwd-set-footer app (vault-status-message status)
                          :error-p (member (vault-status-state status) '(:missing :error)))))
      (:unlock
       (destructuring-bind (ok message status folders entries) (cddr msg)
         (if ok
             (progn
               (when (%w-gate-error app) (setf (ui-label-text (%w-gate-error app)) ""))
               (setf (pwd-app-status-info app) status
                     (pwd-app-folders app) folders
                     (pwd-app-entries app) entries)
               (%pwd-rebuild-folder-options app)
               (%pwd-apply-filter app)
               (%pwd-sync-chrome-for-state app)
               (when (%w-list app) (ui-focus (ui-app-root app) (%w-list app)))
               (%pwd-set-footer app (format nil "Unlocked — ~D read-only entries loaded." (length entries))))
             (progn
               (when (%w-gate-error app)
                 (setf (ui-label-text (%w-gate-error app)) (or message "Unlock failed.")))
               (%pwd-set-footer app (or message "Unlock failed.") :error-p t)))))
      (:sync
       (destructuring-bind (ok message status folders entries) (cddr msg)
         (if ok
             (progn
               (setf (pwd-app-status-info app) status
                     (pwd-app-folders app) folders
                     (pwd-app-entries app) entries)
               (%pwd-rebuild-folder-options app)
               (%pwd-apply-filter app)
               (%pwd-sync-chrome-for-state app)
               (%pwd-set-footer app (format nil "Synced — ~D entries." (length entries))))
             (%pwd-set-footer app (or message "Sync failed.") :error-p t))))
      (:copy-secret
       (destructuring-bind (ok secret entry-name field message toast-p) (cddr msg)
         (unwind-protect
              (if ok
                  (let* ((auto-clear (member field '(:password :totp :notes)))
                         (lbl (format nil "~A for ~A" (%field-display-label field) entry-name)))
                    (%pwd-arm-clipboard app secret lbl :auto-clear-p auto-clear)
                    (when toast-p
                      (generix.notifications:push-notification
                       :app-name "Passwords"
                       :summary (format nil "Copied ~A" (%field-display-label field))
                       :body (if auto-clear
                                 (format nil "~A (auto-clears in ~Ds)" entry-name *clipboard-clear-seconds*)
                                 entry-name))))
                  (%pwd-set-footer app (or message "Could not fetch secret.") :error-p t))
           (scrub-string secret))))
      (:reveal-secret
       (destructuring-bind (ok secret entry-id field message) (cddr msg)
         (unwind-protect
              (if ok
                  (%pwd-show-reveal app entry-id field secret)
                  (%pwd-set-footer app (or message "Could not reveal secret.") :error-p t))
           (scrub-string secret))))
      (:palette-copy
       (destructuring-bind (ok secret entry-name field message) (cddr msg)
         (unwind-protect
              (if ok
                  (let* ((auto-clear (member field '(:password :totp :notes)))
                         (lbl (format nil "~A for ~A" (%field-display-label field) entry-name)))
                    (%pwd-arm-clipboard app secret lbl :auto-clear-p auto-clear)
                    (generix.notifications:push-notification
                     :app-name "Passwords"
                     :summary (format nil "Copied ~A" (%field-display-label field))
                     :body (if auto-clear
                               (format nil "~A (auto-clears in ~Ds)" entry-name *clipboard-clear-seconds*)
                               entry-name)))
                  (generix.notifications:push-notification
                   :app-name "Passwords"
                   :summary "Vault copy failed"
                   :body (or message "Unlock Passwords first.")))
           (scrub-string secret)))))
    t))

(defun pwd-app-refresh-status (app)
  "Probe APP's backend status (and load metadata folders/entries if already unlocked)."
  (let ((backend (pwd-app-backend app)))
    (when backend
      (%pwd-set-footer app (format nil "Checking ~A status..." (vault-backend-label backend)))
      (%pwd-dispatch app "status"
        (lambda (seq)
          (let* ((st (vault-status backend))
                 (folders (when (eq (vault-status-state st) :unlocked)
                            (vault-list-folders backend)))
                 (entries (when (eq (vault-status-state st) :unlocked)
                            (vault-list-entries backend))))
            (list :status seq st folders entries))))))
  app)

(defun pwd-app-unlock (app &optional passphrase-override)
  "Unlock APP's vault using PASSPHRASE-OVERRIDE or APP's UI-SECRET-INPUT, immediately scrubbing the buffer."
  (let* ((backend (pwd-app-backend app))
         (pass (if passphrase-override
                   (copy-seq passphrase-override)
                   (ui-take-secret (%w-gate-input app)))))
    (when (or (null pass) (zerop (length pass)))
      (scrub-string pass)
      (when (%w-gate-error app)
        (setf (ui-label-text (%w-gate-error app)) "Enter your master passphrase."))
      (%pwd-set-footer app "Master passphrase cannot be empty." :error-p t)
      (return-from pwd-app-unlock nil))
    (when (%w-gate-error app) (setf (ui-label-text (%w-gate-error app)) ""))
    (%pwd-set-footer app (format nil "Unlocking ~A..." (vault-backend-label backend)))
    (%pwd-dispatch app "unlock"
      (lambda (seq)
        (unwind-protect
             (multiple-value-bind (ok message) (vault-unlock backend pass)
               (if ok
                   (let* ((st (vault-status backend))
                          (folders (vault-list-folders backend))
                          (entries (vault-list-entries backend)))
                     (list :unlock seq t message st folders entries))
                   (list :unlock seq nil message nil nil nil)))
          (scrub-string pass))))
    t))

(defun pwd-app-lock (app &key (reason "Vault locked."))
  "Immediately lock APP's vault, wipe session state, clear cached metadata, hide reveals, and clear clipboard."
  (incf (%pwd-op-seq app))
  (pwd-app-hide-reveal app)
  (pwd-app-clear-clipboard app)
  (when (%w-gate-input app) (ui-clear-secret (%w-gate-input app)))
  (when (%w-gate-error app) (setf (ui-label-text (%w-gate-error app)) ""))
  (when (%w-search-in app) (setf (ui-value (%w-search-in app)) ""))
  (let ((backend (pwd-app-backend app)))
    (when backend
      (ignore-errors (vault-lock backend))))
  (setf (pwd-app-folders app) nil
        (pwd-app-entries app) nil
        (pwd-app-filtered-entries app) nil
        (pwd-app-selected-entry app) nil
        (pwd-app-search-query app) ""
        (pwd-app-folder-id app) nil
        (%pwd-idle-deadline app) nil
        (pwd-app-status-info app)
        (make-vault-status-info
         :state (if (and (pwd-app-backend app) (vault-backend-available-p (pwd-app-backend app)))
                    :locked :missing)
         :server-url (vault-status-server-url (pwd-app-status-info app))
         :user-email (vault-status-user-email (pwd-app-status-info app))
         :backend-kind (pwd-app-backend-choice app)
         :message reason))
  (%pwd-rebuild-folder-options app)
  (%pwd-apply-filter app)
  (%pwd-sync-chrome-for-state app)
  (%pwd-set-footer app reason)
  t)

(defun pwd-app-sync (app)
  "Sync APP's unlocked vault from upstream and reload metadata-only folders and entries."
  (unless (eq :unlocked (pwd-app-state app))
    (%pwd-set-footer app "Unlock the vault before syncing." :error-p t)
    (return-from pwd-app-sync nil))
  (%pwd-touch-activity app)
  (let ((backend (pwd-app-backend app)))
    (%pwd-set-footer app "Syncing vault...")
    (%pwd-dispatch app "sync"
      (lambda (seq)
        (multiple-value-bind (ok message) (vault-sync backend)
          (if ok
              (let* ((st (vault-status backend))
                     (folders (vault-list-folders backend))
                     (entries (vault-list-entries backend)))
                (list :sync seq t message st folders entries))
              (list :sync seq nil message nil nil nil))))))
  t)

(defun pwd-app-switch-backend (app choice &key backend)
  "Lock the previous backend cleanly and switch APP to :BITWARDEN or :MOCK (or explicit BACKEND)."
  (pwd-app-lock app :reason "Switched backend — previous vault locked.")
  (let ((resolved (or backend
                      (ecase choice
                        (:bitwarden (make-instance 'bitwarden-cli-backend))
                        (:mock      (make-instance 'mock-vault-backend))))))
    (setf (pwd-app-backend-choice app) choice
          (pwd-app-backend app) resolved)
    (when (%w-backend-btn app)
      (setf (ui-value (%w-backend-btn app)) choice))
    (pwd-app-refresh-status app)
    resolved))

(defun pwd-app-select-category (app category)
  "Switch APP's category filter chip (:ALL :LOGIN :FAVORITES :TOTP :NOTE :CARD)."
  (%pwd-touch-activity app)
  (setf (pwd-app-category app) category)
  (when (%w-cat-bar app) (setf (ui-value (%w-cat-bar app)) category))
  (%pwd-apply-filter app)
  category)

(defun pwd-app-cycle-folder (app folder-id)
  "Filter APP's entries to FOLDER-ID (or NIL for all folders)."
  (%pwd-touch-activity app)
  (setf (pwd-app-folder-id app) folder-id)
  (%pwd-apply-filter app)
  folder-id)

(defun pwd-app-set-search (app query)
  "Update APP's live metadata search query."
  (%pwd-touch-activity app)
  (setf (pwd-app-search-query app) (or query ""))
  (%pwd-apply-filter app)
  (pwd-app-search-query app))

(defun %pwd-scroll-selection-into-view (app)
  (let ((scroll (%w-scroll app))
        (listw (%w-list app)))
    (when (and scroll listw (>= (vault-list-selected-index listw) 0))
      (let* ((idx (vault-list-selected-index listw))
             (row-top (* idx +vault-row-h+))
             (row-bot (+ row-top +vault-row-h+))
             (vh (max 1 (- (ui-h scroll) 16)))
             (sy (ui-scroll-y scroll)))
        (cond
          ((< row-top sy) (ui-scroll-to scroll :y row-top))
          ((> row-bot (+ sy vh)) (ui-scroll-to scroll :y (max 0 (- row-bot vh)))))))))

(defun pwd-app-select-entry (app entry)
  "Select metadata VAULT-ENTRY in APP, hiding any revealed secret from a prior entry."
  (%pwd-touch-activity app)
  (setf (pwd-app-selected-entry app) entry)
  (when (and entry (%w-list app))
    (let* ((rows (vault-list-rows (%w-list app)))
           (pos (position (vault-entry-id entry) rows
                          :key (lambda (r) (vault-entry-id (vrow-entry r)))
                          :test #'string=)))
      (when pos
        (setf (vault-list-selected-index (%w-list app)) pos)
        (ui-invalidate (%w-list app))
        (%pwd-scroll-selection-into-view app))))
  (%pwd-sync-detail app)
  entry)

(defun pwd-app-copy-field (app field &key entry toast-p)
  "Fetch FIELD (:PASSWORD :TOTP :NOTES :USERNAME :URI) on demand and copy it to the Wayland clipboard."
  (validate-secret-field field)
  (let ((target (or entry (pwd-app-selected-entry app)))
        (backend (pwd-app-backend app)))
    (unless (and target backend (eq :unlocked (pwd-app-state app)))
      (%pwd-set-footer app "Select an entry in an unlocked vault first." :error-p t)
      (return-from pwd-app-copy-field nil))
    (%pwd-touch-activity app)
    ;; Username and URI are non-secret metadata already present on VAULT-ENTRY.
    (when (and (eq field :username) (plusp (length (vault-entry-username target))))
      (let ((lbl (format nil "username for ~A" (vault-entry-name target))))
        (%pwd-arm-clipboard app (vault-entry-username target) lbl :auto-clear-p nil)
        (when toast-p
          (generix.notifications:push-notification
           :app-name "Passwords" :summary "Copied username" :body (vault-entry-name target)))
        (return-from pwd-app-copy-field t)))
    (when (and (eq field :uri) (first (vault-entry-uris target)))
      (let ((lbl (format nil "URI for ~A" (vault-entry-name target))))
        (%pwd-arm-clipboard app (first (vault-entry-uris target)) lbl :auto-clear-p nil)
        (return-from pwd-app-copy-field t)))
    (let ((id (vault-entry-id target))
          (name (vault-entry-name target)))
      (%pwd-set-footer app (format nil "Fetching ~A for ~A..." (%field-display-label field) name))
      (%pwd-dispatch app (format nil "copy-~(~A~)" field)
        (lambda (seq)
          (multiple-value-bind (secret ok msg) (vault-get-secret backend id field)
            (list :copy-secret seq ok secret name field msg toast-p))))
      t)))

(defun pwd-app-reveal-field-action (app field)
  "Fetch FIELD (:PASSWORD :TOTP :NOTES) on demand and display it transiently with auto-hide."
  (validate-secret-field field)
  (let ((target (pwd-app-selected-entry app))
        (backend (pwd-app-backend app)))
    (unless (and target backend (eq :unlocked (pwd-app-state app)))
      (%pwd-set-footer app "Select an entry in an unlocked vault first." :error-p t)
      (return-from pwd-app-reveal-field-action nil))
    (%pwd-touch-activity app)
    (let ((id (vault-entry-id target))
          (name (vault-entry-name target)))
      (%pwd-set-footer app (format nil "Fetching ~A for ~A..." (%field-display-label field) name))
      (%pwd-dispatch app (format nil "reveal-~(~A~)" field)
        (lambda (seq)
          (multiple-value-bind (secret ok msg) (vault-get-secret backend id field)
            (list :reveal-secret seq ok secret id field msg))))
      t)))

(defun pwd-app-inspect-selected (app)
  "Open Generix Object Inspector on the selected metadata-only VAULT-ENTRY."
  (let ((e (pwd-app-selected-entry app)))
    (when e (%inspect-vault-metadata e))))

;;; ---------------------------------------------------------------------------
;;; 7. Session Poller (0 B Idle) & Command Palette Quick-Copy Provider
;;; ---------------------------------------------------------------------------

(defun %pwd-mark-dirty-in-session (session app)
  (dolist (w (session:session-native-windows session))
    (when (eq app (win:native-window-app w))
      (setf (win:native-window-dirty-p w) t)
      (return))))

(defun poll-passwords (session)
  "Session poller draining async Passwords replies, enforcing idle/screen-lock auto-lock,
and ticking clipboard auto-clear and reveal auto-hide timers. Allocates 0 B when idle."
  (when *active-passwords-apps*
    (let* ((eng (and session (session:session-engine session)))
           (screen-locked-p (and eng (generix.tier1:engine-locked-p eng)))
           (now 0)
           (now-fetched-p nil))
      (flet ((current-ticks ()
               (unless now-fetched-p
                 (setf now (%now-ticks) now-fetched-p t))
               now))
        (dolist (app *active-passwords-apps*)
          (unless (%pwd-closed-p app)
            (let ((changed nil))
              ;; 1. Screen lock immediately locks any unlocked vault and clears secrets.
              (when (and screen-locked-p
                         (or (eq :unlocked (pwd-app-state app))
                             (%pwd-clip-deadline app)
                             (%pwd-reveal-deadline app)))
                (pwd-app-lock app :reason "Auto-locked because Generix session locked.")
                (setf changed t))
              ;; 2. Drain async worker replies (0 B when mailbox empty).
              (when (symbol-value (%pwd-inbox app))
                (dolist (msg (async:channel-drain (%pwd-inbox app)))
                  (when (%pwd-handle-reply app msg)
                    (setf changed t))))
              ;; 3. Clipboard auto-clear timer (only allocates when displayed second changes).
              (let ((cdead (%pwd-clip-deadline app)))
                (when cdead
                  (let ((tnow (current-ticks)))
                    (if (>= tnow cdead)
                        (progn (pwd-app-clear-clipboard app) (setf changed t))
                        (let ((sec (%ticks-remaining-sec cdead tnow)))
                          (unless (= sec (%pwd-clip-last-sec app))
                            (%pwd-update-clip-banner app sec)
                            (setf changed t)))))))
              ;; 4. Ephemeral reveal auto-hide timer.
              (let ((rdead (%pwd-reveal-deadline app)))
                (when rdead
                  (let ((tnow (current-ticks)))
                    (if (>= tnow rdead)
                        (progn
                          (pwd-app-hide-reveal app)
                          (%pwd-set-footer app "Revealed secret auto-hidden and scrubbed.")
                          (setf changed t))
                        (let ((sec (%ticks-remaining-sec rdead tnow)))
                          (unless (= sec (%pwd-reveal-last-sec app))
                            (%pwd-update-reveal-header app sec)
                            (setf changed t)))))))
              ;; 5. Idle auto-lock timer (0 B comparison until expired).
              (let ((idead (%pwd-idle-deadline app)))
                (when (and idead (>= (current-ticks) idead))
                  (pwd-app-lock app :reason "Auto-locked after inactivity.")
                  (setf changed t)))
              (when (and changed session)
                (%pwd-mark-dirty-in-session session app)))))))))

(defun %pwd-palette-trigger-copy (app entry field)
  "Trigger an on-demand copy from the Command Palette or Meta-Run without retaining any secret in palette items."
  (when (and app entry (not (%pwd-closed-p app)) (eq :unlocked (pwd-app-state app)))
    (%pwd-touch-activity app)
    (let ((backend (pwd-app-backend app))
          (id (vault-entry-id entry))
          (name (vault-entry-name entry)))
      (cond
        ((eq field :username)
         (if (plusp (length (vault-entry-username entry)))
             (progn
               (%pwd-arm-clipboard app (vault-entry-username entry)
                                   (format nil "username for ~A" name) :auto-clear-p nil)
               (generix.notifications:push-notification
                :app-name "Passwords" :summary "Copied username" :body name))
             (generix.notifications:push-notification
              :app-name "Passwords" :summary "No username stored" :body name)))
        ((eq field :uri)
         (if (first (vault-entry-uris entry))
             (progn
               (%pwd-arm-clipboard app (first (vault-entry-uris entry))
                                   (format nil "URI for ~A" name) :auto-clear-p nil)
               (generix.notifications:push-notification
                :app-name "Passwords" :summary "Copied URI" :body name))
             (generix.notifications:push-notification
              :app-name "Passwords" :summary "No URI stored" :body name)))
        ((%pwd-sync-p app)
         (multiple-value-bind (secret ok msg) (vault-get-secret backend id field)
           (%pwd-handle-reply app (list :palette-copy 0 ok secret name field msg))))
        (t
         (let ((inbox (%pwd-inbox app)))
           (async:submit-async-job
            (lambda ()
              (multiple-value-bind (secret ok msg) (vault-get-secret backend id field)
                (async:channel-post inbox (list :palette-copy 0 ok secret name field msg))))
            :name "passwords-palette-copy")))))))

(defun %pwd-entry-summary-detail (entry)
  "Build a concise metadata-only summary string for ENTRY (never includes secrets)."
  (let* ((uname (vault-entry-username entry))
         (host (vault-entry-primary-host entry))
         (folder (vault-entry-folder-name entry))
         (base (cond
                 ((and (plusp (length uname)) (plusp (length host)))
                  (format nil "~A · ~A" uname host))
                 ((plusp (length uname)) uname)
                 ((and (eq (vault-entry-kind entry) :card)
                       (plusp (length (vault-entry-card-last4 entry))))
                  (format nil "~A ••••~A"
                          (if (plusp (length (vault-entry-card-brand entry)))
                              (vault-entry-card-brand entry) "Card")
                          (vault-entry-card-last4 entry)))
                 ((plusp (length host)) host)
                 ((plusp (length folder)) folder)
                 (t "Read-only vault entry"))))
    (if (vault-entry-has-totp-p entry)
        (format nil "~A · 2FA" base)
        base)))

(defun vault-meta-run-candidates ()
  "Return one metadata-only [VAULT] candidate per unlocked Bitwarden entry for Meta-Run.
Enter copies password (or note/username fallback), Shift+Enter copies username,
and Ctrl+Enter copies TOTP when present. Zero subprocess I/O and zero secret leakage."
  (let ((app (find-if (lambda (a) (and (not (%pwd-closed-p a)) (eq :unlocked (pwd-app-state a))))
                      *active-passwords-apps*)))
    (unless app (return-from vault-meta-run-candidates nil))
    (loop for entry in (pwd-app-entries app)
          collect
          (let* ((e entry)
                 (primary-field (cond
                                  ((vault-entry-has-password-p e) :password)
                                  ((vault-entry-has-notes-p e)    :notes)
                                  ((plusp (length (vault-entry-username e))) :username)
                                  ((first (vault-entry-uris e))   :uri)
                                  (t :password)))
                 (shift-field (cond
                                ((plusp (length (vault-entry-username e))) :username)
                                ((first (vault-entry-uris e)) :uri)
                                (t :username))))
            (make-instance 'palette:palette-item
                           :kind :vault
                           :label (vault-entry-name e)
                           :detail (%pwd-entry-summary-detail e)
                           :object e
                           :action-fn (lambda () (%pwd-palette-trigger-copy app e primary-field))
                           :shift-action-fn (lambda () (%pwd-palette-trigger-copy app e shift-field))
                           :ctrl-action-fn (when (vault-entry-has-totp-p e)
                                             (lambda () (%pwd-palette-trigger-copy app e :totp))))))))

(defun vault-palette-candidates ()
  "Return metadata-only Command Palette quick-copy items for unlocked vaults.
Zero subprocess I/O and zero secret values in candidate labels, details, or objects."
  (let ((app (find-if (lambda (a) (and (not (%pwd-closed-p a)) (eq :unlocked (pwd-app-state a))))
                      *active-passwords-apps*)))
    (unless app (return-from vault-palette-candidates nil))
    (let ((items '()))
      (dolist (entry (pwd-app-entries app))
        (let* ((e entry)
               (detail (%pwd-entry-summary-detail e)))
          (when (vault-entry-has-password-p e)
            (push (make-instance 'palette:palette-item
                   :kind :vault
                   :label (format nil "Copy Password: ~A" (vault-entry-name e))
                   :detail detail
                   :object e
                   :action-fn (lambda () (%pwd-palette-trigger-copy app e :password))
                   :shift-action-fn (lambda () (%pwd-palette-trigger-copy app e :username))
                   :ctrl-action-fn (when (vault-entry-has-totp-p e)
                                     (lambda () (%pwd-palette-trigger-copy app e :totp))))
                  items))
          (when (vault-entry-has-totp-p e)
            (push (make-instance 'palette:palette-item
                   :kind :vault
                   :label (format nil "Copy TOTP: ~A" (vault-entry-name e))
                   :detail detail
                   :object e
                   :action-fn (lambda () (%pwd-palette-trigger-copy app e :totp)))
                  items))
          (when (plusp (length (vault-entry-username e)))
            (push (make-instance 'palette:palette-item
                   :kind :vault
                   :label (format nil "Copy Username: ~A" (vault-entry-name e))
                   :detail detail
                   :object e
                   :action-fn (lambda () (%pwd-palette-trigger-copy app e :username)))
                  items))))
      (nreverse items))))

(defmethod win:app-window-closing :after ((app passwords-app) win)
  (pwd-app-hide-reveal app)
  (when (%w-gate-input app) (ui-clear-secret (%w-gate-input app)))
  (when *vault-lock-on-close-p*
    (pwd-app-lock app :reason "Vault locked on window close."))
  (setf (%pwd-closed-p app) t
        *active-passwords-apps* (remove app *active-passwords-apps*))
  (when (eq win *passwords-window*)
    (setf *passwords-window* nil))
  (unless *active-passwords-apps*
    (session:unregister-session-poller :passwords)))

;;; ---------------------------------------------------------------------------
;;; 8. Retained Motif/Chroma Lithograph Widget Tree Construction
;;; ---------------------------------------------------------------------------

(defmethod initialize-instance :after ((app passwords-app) &key)
  (unless (pwd-app-backend app)
    (let ((b (or *initial-vault-backend* *vault-backend*
                 (make-instance 'bitwarden-cli-backend))))
      (setf (pwd-app-backend app) b
            (pwd-app-backend-choice app) (vault-backend-kind b))))
  (when *initial-passwords-sync-p*
    (setf (%pwd-sync-p app) t))
  (let* (;; Header bar: Backend cycle, LED, status pill, Read-Only badge, Sync/Lock/Refresh
         (backend-btn (make-instance 'ui-cycle-button
                        :id :pwd-backend-btn
                        :prefix "Vault: "
                        :options +backend-options+
                        :value (pwd-app-backend-choice app)
                        :hint "Switch vault backend (Bitwarden CLI / Mock Vault)"
                        :on-change (lambda (btn val)
                                     (declare (ignore btn))
                                     (pwd-app-switch-backend app val))))
         (status-led (make-instance 'ui-status-led :id :pwd-status-led :state :warn :size 9))
         (status-pill (make-instance 'ui-badge
                        :id :pwd-status-pill
                        :surface :sunken-well
                        :color-role :warn
                        :caption "CHECKING..."
                        :weight 1
                        :hint "Live vault lock status"))
         (ro-badge (make-instance 'ui-badge
                     :id :pwd-ro-badge
                     :surface :pill
                     :color-role :accent
                     :caption "READ-ONLY"
                     :hint "Vault mutations are disabled by design"))
         (sync-btn (ui-btn "Sync" (lambda () (pwd-app-sync app))
                           :id :pwd-sync-btn :visible-p nil :hint "Sync Bitwarden vault [s]"))
         (lock-btn (ui-btn "Lock" (lambda () (pwd-app-lock app :reason "Vault locked."))
                           :id :pwd-lock-btn :primary t :visible-p nil :hint "Lock vault & wipe session [l]"))
         (refresh-btn (ui-btn "Refresh" (lambda () (pwd-app-refresh-status app))
                              :id :pwd-refresh-btn :hint "Re-check CLI status"))
         (header-bar (make-instance 'ui-hstack :raised-p t :gap 5 :padding 4
                       :children (list backend-btn status-led status-pill ro-badge
                                       sync-btn lock-btn refresh-btn)))
         ;; Clipboard auto-clear countdown banner (hidden until a secret is copied)
         (clip-lbl (make-instance 'ui-label :id :pwd-clip-lbl :font :mono-small :color-role :warn
                     :text "" :weight 1))
         (clip-clear-btn (ui-btn "Clear Now" (lambda () (pwd-app-clear-clipboard app :force-p t))
                                 :id :pwd-clip-clear-btn :hint "Clear clipboard immediately"))
         (clip-banner (make-instance 'ui-hstack :id :pwd-clip-banner :well-p t :gap 6 :padding 5
                        :visible-p nil
                        :children (list (make-instance 'ui-status-led :state :warn :size 9)
                                        clip-lbl clip-clear-btn)))
         ;; --- Deck 0: Setup / Unauthenticated / Missing CLI ---
         (setup-title (make-instance 'ui-label :id :pwd-setup-title :font :ui-bold :color-role :well
                        :text "One-Time Terminal Login Required"))
         (setup-body (make-instance 'ui-wrapped-label :id :pwd-setup-body :font :ui :color-role :well
                       :text ""))
         (setup-cmd (make-instance 'ui-label :font :mono-small :color-role :kw
                      :text "Terminal:  bw login    (or:  bw config server <url> && bw login)"))
         (setup-actions (make-instance 'ui-hstack :gap 6 :padding 2
                          :children (list (ui-btn "Refresh Status" (lambda () (pwd-app-refresh-status app))
                                                  :id :pwd-setup-refresh :primary t)
                                          (ui-btn "Switch to Mock Vault"
                                                  (lambda () (pwd-app-switch-backend app :mock))
                                                  :id :pwd-setup-mock))))
         (setup-card (make-instance 'ui-section-card
                       :title "Bitwarden CLI Setup (Read-Only)"
                       :subtitle "Official bw binary wrapper — login & 2FA stay in terminal"
                       :well-body-p t
                       :children (list setup-title setup-body setup-cmd setup-actions)))
         (pane-setup (make-instance 'ui-vstack :gap 8 :padding 16 :weight 1
                       :children (list setup-card)))
         ;; --- Deck 1: Locked Unlock Gate ---
         (gate-meta (make-instance 'ui-label :id :pwd-gate-meta :font :mono-small :color-role :num
                      :text "Account: --"))
         (gate-hint (make-instance 'ui-wrapped-label :font :ui :color-role :well
                      :text "Enter your master passphrase to unlock a read-only session. The passphrase is passed strictly via child-only environment to `bw unlock --raw` and scrubbed immediately."))
         (gate-input (make-instance 'ui-secret-input
                       :id :pwd-gate-input :min-w 320 :weight 1))
         (gate-unlock-btn (ui-btn "Unlock Vault" (lambda () (pwd-app-unlock app))
                                  :id :pwd-gate-unlock :primary t :hint "Unlock read-only session [Enter]"))
         (gate-clear-btn (ui-btn "Clear" (lambda () (ui-clear-secret gate-input))
                                 :id :pwd-gate-clear :hint "Scrub passphrase input [Esc]"))
         (gate-row (make-instance 'ui-hstack :gap 6 :padding 2
                     :children (list (make-instance 'ui-label :text "Passphrase:" :font :ui-bold :color-role :well)
                                     gate-input gate-unlock-btn gate-clear-btn)))
         (gate-error (make-instance 'ui-label :id :pwd-gate-error :font :mono-small :color-role :err
                       :text ""))
         (gate-card (make-instance 'ui-section-card
                      :title "Vault Locked"
                      :subtitle "Auto-locks on idle, screen lock, or window close"
                      :well-body-p t
                      :children (list gate-meta gate-hint gate-row gate-error)))
         (pane-locked (make-instance 'ui-vstack :gap 8 :padding 16 :weight 1
                        :children (list gate-card)))
         ;; --- Deck 2: Unlocked Read-Only Browser ---
         (cat-bar (make-instance 'ui-segmented-bar
                    :id :pwd-cat-bar
                    :options +category-options+
                    :value (pwd-app-category app)
                    :min-w 380
                    :hint "Filter vault items by category"
                    :on-change (lambda (bar val)
                                 (declare (ignore bar))
                                 (pwd-app-select-category app val))))
         (folder-btn (make-instance 'ui-cycle-button
                       :id :pwd-folder-btn
                       :prefix "Folder: "
                       :options '((nil . "All Folders"))
                       :value nil
                       :hint "Filter by vault folder"
                       :on-change (lambda (btn val)
                                    (declare (ignore btn))
                                    (pwd-app-cycle-folder app val))))
         (search-in (make-instance 'ui-text-input
                      :id :pwd-search-input :min-w 160 :weight 1 :value ""
                      :on-change (lambda (inp val)
                                   (declare (ignore inp))
                                   (pwd-app-set-search app val))))
         (search-clear (ui-btn "Clear" (lambda ()
                                         (setf (ui-value search-in) "")
                                         (pwd-app-set-search app ""))
                               :id :pwd-search-clear :hint "Clear search filter"))
         (filter-strip (make-instance 'ui-hstack :gap 5 :padding 2
                         :children (list cat-bar folder-btn
                                         (make-instance 'ui-label :text "/" :font :mono-bold)
                                         search-in search-clear)))
         (entry-list (make-instance 'vault-entry-list-view
                       :id :pwd-entry-list
                       :on-select (lambda (e) (pwd-app-select-entry app e))))
         (entry-scroll (make-instance 'ui-scroll-view
                         :id :pwd-entry-scroll :well-p t :shrink-p t :weight 1
                         :children (list entry-list)))
         (left-pane (make-instance 'ui-vstack :gap 4 :padding 2 :min-w 340
                      :children (list entry-scroll)))
         ;; Right detail pane
         (det-name (make-instance 'ui-label :id :pwd-det-name :font :ui-bold :color-role :well
                     :text "No entry selected" :weight 1))
         (det-badge (make-instance 'ui-badge :id :pwd-det-badge :surface :pill
                      :color-role :muted :caption "--"))
         (det-sub (make-instance 'ui-label :id :pwd-det-sub :font :ui :color-role :ok :text ""))
         (det-meta (make-instance 'ui-label :id :pwd-det-meta :font :mono-small :color-role :num :text ""))
         (det-uris (make-instance 'ui-wrapped-label :id :pwd-det-uris :font :mono-small :color-role :muted :text ""))
         (det-card (make-instance 'ui-vstack :well-p t :gap 4 :padding 8
                     :children (list (make-instance 'ui-hstack :gap 6 :padding 0
                                       :children (list det-name det-badge))
                                     det-sub det-meta det-uris)))
         (btn-copy-user (ui-btn "Copy User [u]" (lambda () (pwd-app-copy-field app :username))
                                :id :pwd-btn-copy-user :hint "Copy username to clipboard [u]"))
         (btn-copy-pw   (ui-btn "Copy Password [c]" (lambda () (pwd-app-copy-field app :password))
                                :id :pwd-btn-copy-pw :primary t
                                :hint "Fetch & copy password with 30s auto-clear [c / Enter]"))
         (btn-copy-totp (ui-btn "Copy TOTP [t]" (lambda () (pwd-app-copy-field app :totp))
                                :id :pwd-btn-copy-totp
                                :hint "Fetch & copy current 2FA TOTP code [t]"))
         (btn-copy-note (ui-btn "Copy Notes" (lambda () (pwd-app-copy-field app :notes))
                                :id :pwd-btn-copy-note
                                :hint "Fetch & copy secure note with 30s auto-clear"))
         (btn-copy-uri  (ui-btn "Copy URI" (lambda () (pwd-app-copy-field app :uri))
                                :id :pwd-btn-copy-uri :hint "Copy primary URL"))
         (btn-inspect   (ui-btn "Inspect [i]" (lambda () (pwd-app-inspect-selected app))
                                :id :pwd-btn-inspect :hint "Inspect metadata-only VAULT-ENTRY [i]"))
         (copy-strip (make-instance 'ui-hstack :gap 4 :padding 0
                       :children (list btn-copy-pw btn-copy-totp btn-copy-user
                                       btn-copy-note btn-copy-uri btn-inspect)))
         ;; Ephemeral reveal box (hidden by default; explicit opt-in with 15s auto-hide)
         (reveal-hdr (make-instance 'ui-label :id :pwd-reveal-hdr :font :mono-small :color-role :kw
                       :text "SECRET INSPECTOR  (hidden by default)" :weight 1))
         (btn-hide-rev (ui-btn "Hide [Esc]" (lambda () (pwd-app-hide-reveal app))
                               :id :pwd-btn-hide-rev :visible-p nil))
         (reveal-val (make-instance 'ui-wrapped-label :id :pwd-reveal-val :font :mono-bold :color-role :muted
                       :text "••••••••••••  (use Copy actions above, or Reveal briefly)"))
         (btn-rev-pw   (ui-btn "Reveal Password (15s)" (lambda () (pwd-app-reveal-field-action app :password))
                               :id :pwd-btn-rev-pw :hint "Temporarily reveal password (auto-hides in 15s) [r]"))
         (btn-rev-totp (ui-btn "Reveal TOTP (15s)" (lambda () (pwd-app-reveal-field-action app :totp))
                               :id :pwd-btn-rev-totp :hint "Temporarily reveal current TOTP code"))
         (btn-rev-note (ui-btn "Reveal Notes (15s)" (lambda () (pwd-app-reveal-field-action app :notes))
                               :id :pwd-btn-rev-note :hint "Temporarily reveal secure note"))
         (reveal-actions (make-instance 'ui-hstack :gap 4 :padding 0
                           :children (list btn-rev-pw btn-rev-totp btn-rev-note)))
         (reveal-card (make-instance 'ui-vstack :well-p t :gap 5 :padding 8 :weight 1
                        :children (list (make-instance 'ui-hstack :gap 6 :padding 0
                                          :children (list reveal-hdr btn-hide-rev))
                                        reveal-val reveal-actions)))
         (right-pane (make-instance 'ui-vstack :gap 6 :padding 2 :min-w 400
                       :children (list det-card copy-strip reveal-card)))
         (split-pane (make-instance 'ui-split-pane :orientation :horizontal
                       :ratio 0.45f0 :preserve-ratio-p t :weight 1
                       :children (list left-pane right-pane)))
         (pane-unlocked (make-instance 'ui-vstack :gap 4 :padding 2 :weight 1
                          :children (list filter-strip split-pane)))
         ;; Deck & Footer
         (deck (make-instance 'ui-deck :id :pwd-deck :selected-index 1 :weight 1
                 :children (list pane-setup pane-locked pane-unlocked)))
         (footer-status (make-instance 'ui-label :id :pwd-footer-status :font :mono-small :color-role :well
                          :text "Ready" :weight 1))
         (footer-keys (make-instance 'ui-label :font :mono-small :color-role :muted
                        :text "[j/k] Nav  [/] Search  [c/Enter] Password  [u] User  [t] TOTP  [r] Reveal  [s] Sync  [l] Lock"))
         (footer-bar (make-instance 'ui-readout-strip :padding 4 :gap 8
                       :children (list footer-status footer-keys)))
         (root-stack (make-instance 'ui-vstack :gap 4 :padding 4
                       :children (list header-bar clip-banner deck footer-bar))))
    (setf (%w-backend-btn app) backend-btn
          (%w-status-led app) status-led
          (%w-status-pill app) status-pill
          (%w-sync-btn app) sync-btn
          (%w-lock-btn app) lock-btn
          (%w-clip-banner app) clip-banner
          (%w-clip-lbl app) clip-lbl
          (%w-deck app) deck
          (%w-setup-title app) setup-title
          (%w-setup-body app) setup-body
          (%w-gate-meta app) gate-meta
          (%w-gate-input app) gate-input
          (%w-gate-error app) gate-error
          (%w-cat-bar app) cat-bar
          (%w-folder-btn app) folder-btn
          (%w-search-in app) search-in
          (%w-list app) entry-list
          (%w-scroll app) entry-scroll
          (%w-det-name app) det-name
          (%w-det-badge app) det-badge
          (%w-det-sub app) det-sub
          (%w-det-meta app) det-meta
          (%w-det-uris app) det-uris
          (%w-btn-copy-user app) btn-copy-user
          (%w-btn-copy-pw app) btn-copy-pw
          (%w-btn-copy-totp app) btn-copy-totp
          (%w-btn-copy-note app) btn-copy-note
          (%w-btn-copy-uri app) btn-copy-uri
          (%w-btn-rev-pw app) btn-rev-pw
          (%w-btn-rev-totp app) btn-rev-totp
          (%w-btn-rev-note app) btn-rev-note
          (%w-btn-hide-rev app) btn-hide-rev
          (%w-reveal-hdr app) reveal-hdr
          (%w-reveal-val app) reveal-val
          (%w-footer-status app) footer-status)
    (ui-attach (ui-app-root app) root-stack)
    (pushnew app *active-passwords-apps*)
    (session:register-session-poller :passwords 'poll-passwords)
    (pwd-app-refresh-status app)))

;;; ---------------------------------------------------------------------------
;;; 9. Keyboard Navigation & Application Registration
;;; ---------------------------------------------------------------------------

(defun %pwd-move-selection (app delta)
  (let* ((w (%w-list app))
         (n (length (vault-list-rows w))))
    (when (plusp n)
      (let ((next (max 0 (min (1- n) (+ (vault-list-selected-index w) delta)))))
        (vault-list-select-index w next :notify t)
        t))))

(defmethod win:app-handle-key ((app passwords-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root))
         (no-mods (zerop (logand mods #x4c))))
    (when (= state 1)
      (%pwd-touch-activity app)
      ;; Locked gate shortcuts: Enter submits unlock, Esc scrubs input.
      (when (eq :locked (pwd-app-state app))
        (cond
          ((and no-mods (or (= ks #xff0d) (= ks #xff8d))) ; Return / KP_Enter
           (pwd-app-unlock app)
           (return-from win:app-handle-key t))
          ((and no-mods (= ks #xff1b)) ; Escape
           (ui-clear-secret (%w-gate-input app))
           (return-from win:app-handle-key t))))
      ;; Unlocked shortcuts
      (when (eq :unlocked (pwd-app-state app))
        (cond
          ;; Escape: hide reveal -> exit search -> clear search
          ((and no-mods (= ks #xff1b))
           (cond
             ((pwd-app-reveal-active-p app)
              (pwd-app-hide-reveal app)
              (return-from win:app-handle-key t))
             ((eq focused (%w-search-in app))
              (ui-focus root (%w-list app))
              (return-from win:app-handle-key t))))
          ;; When search box is NOT focused, support fast vim/keyboard workflow
          ((and no-mods (not (typep focused 'ui-text-input)))
           (cond
             ((= ks #x2f) ; '/'
              (ui-focus root (%w-search-in app))
              (return-from win:app-handle-key t))
             ((or (= ks #x6a) (= ks #xff54)) ; j / Down
              (%pwd-move-selection app 1)
              (return-from win:app-handle-key t))
             ((or (= ks #x6b) (= ks #xff52)) ; k / Up
              (%pwd-move-selection app -1)
              (return-from win:app-handle-key t))
             ((or (= ks #x63) (= ks #xff0d) (= ks #xff8d)) ; c / Return
              (let ((e (pwd-app-selected-entry app)))
                (when e
                  (cond
                    ((vault-entry-has-password-p e) (pwd-app-copy-field app :password))
                    ((vault-entry-has-notes-p e)    (pwd-app-copy-field app :notes))
                    ((plusp (length (vault-entry-username e))) (pwd-app-copy-field app :username)))))
              (return-from win:app-handle-key t))
             ((= ks #x75) ; u
              (pwd-app-copy-field app :username)
              (return-from win:app-handle-key t))
             ((= ks #x74) ; t
              (pwd-app-copy-field app :totp)
              (return-from win:app-handle-key t))
             ((= ks #x72) ; r
              (if (pwd-app-reveal-active-p app)
                  (pwd-app-hide-reveal app)
                  (let ((e (pwd-app-selected-entry app)))
                    (when e
                      (cond
                        ((vault-entry-has-password-p e) (pwd-app-reveal-field-action app :password))
                        ((vault-entry-has-totp-p e)     (pwd-app-reveal-field-action app :totp))
                        ((vault-entry-has-notes-p e)    (pwd-app-reveal-field-action app :notes))))))
              (return-from win:app-handle-key t))
             ((= ks #x73) ; s
              (pwd-app-sync app)
              (return-from win:app-handle-key t))
             ((= ks #x6c) ; l
              (pwd-app-lock app :reason "Vault locked.")
              (return-from win:app-handle-key t))
             ((= ks #x69) ; i
              (pwd-app-inspect-selected app)
              (return-from win:app-handle-key t)))))))
    (call-next-method)))

(define-application passwords
    (:title "Passwords" :default-activity :personal)
  "Read-only Bitwarden CLI password vault browser with auto-clearing clipboard and Command Palette quick-copy."
  (make-instance 'passwords-app))

(defun open-passwords (&key backend (sync-p nil) (width 940) (height 640))
  "Open or focus the Generix Passwords read-only vault browser window."
  (declare (ignore width height))
  (unless (and (boundp 'session:*active-session*) session:*active-session*)
    (return-from open-passwords nil))
  (let* ((*initial-vault-backend* backend)
         (*initial-passwords-sync-p* sync-p)
         (nw (session:open-session-tool 'passwords :existing *passwords-window*)))
    (when (win:native-window-live-p nw)
      (setf *passwords-window* nw)
      (let ((app (win:native-window-app nw)))
        (when sync-p (setf (%pwd-sync-p app) t))
        (when (and backend (not (eq backend (pwd-app-backend app))))
          (pwd-app-switch-backend app (vault-backend-kind backend) :backend backend)))
      nw)))

(defun lock-passwords (&optional (reason "Vault locked."))
  "Lock all active Passwords vault sessions immediately and clear any tracked clipboard secrets."
  (dolist (app *active-passwords-apps*)
    (unless (%pwd-closed-p app)
      (pwd-app-lock app :reason reason)))
  t)

(define-command generix.front-panel::open-passwords ((ignored presentation-object))
    ()
  "Open or focus the read-only Passwords vault browser."
  (declare (ignore ignored))
  (open-passwords))

(define-command generix.front-panel::lock-passwords ((ignored presentation-object))
    ()
  "Lock all open Passwords vault sessions and wipe session tokens."
  (declare (ignore ignored))
  (lock-passwords "Vault locked via command."))

(dolist (pair '((pwd-app-backend          . "Active VAULT-PROTOCOL backend instance for a PASSWORDS-APP.")
                (pwd-app-backend-choice   . "Selected vault backend keyword (:BITWARDEN or :MOCK).")
                (pwd-app-status-info      . "Latest VAULT-STATUS-INFO snapshot for a PASSWORDS-APP.")
                (pwd-app-folders          . "Cached metadata-only VAULT-FOLDER list when unlocked.")
                (pwd-app-entries          . "Cached metadata-only VAULT-ENTRY list when unlocked.")
                (pwd-app-filtered-entries . "Currently filtered metadata-only VAULT-ENTRY list.")
                (pwd-app-selected-entry   . "Currently highlighted metadata-only VAULT-ENTRY, or NIL.")
                (pwd-app-category         . "Active entry category filter keyword (:ALL :LOGIN :FAVORITES :TOTP :NOTE :CARD).")
                (pwd-app-folder-id        . "Active folder ID filter string, or NIL for all folders.")
                (pwd-app-search-query     . "Active live metadata search query string.")
                (pwd-app-reveal-field     . "Currently revealed secret field keyword (:PASSWORD :TOTP :NOTES), or NIL.")))
  (setf (documentation (car pair) 'function) (cdr pair)))
