(in-package #:generix.notifications)

;;; ---------------------------------------------------------------------------
;;; 1. Motif / Genera Desktop Notification Data Model
;;; ---------------------------------------------------------------------------

(defclass desktop-notification ()
  ((id         :initarg :id         :initform 0         :accessor notification-id)
   (app-name   :initarg :app-name   :initform "generix" :accessor notification-app-name)
   (summary    :initarg :summary    :initform ""        :accessor notification-summary)
   (body       :initarg :body       :initform ""        :accessor notification-body)
   (urgency    :initarg :urgency    :initform :normal   :accessor notification-urgency)
   (created-ts :initarg :created-ts :initform 0         :accessor notification-created-ts)
   (timeout-ms :initarg :timeout-ms :initform 6000      :accessor notification-timeout-ms)
   (action-fn  :initarg :action-fn  :initform nil       :accessor notification-action-fn))
  (:documentation "CLOS Motif desktop notification toast (live-migratable across hot reloads)."))

(defun make-desktop-notification (&rest initargs)
  (apply #'make-instance 'desktop-notification initargs))

(defmethod present-object ((n desktop-notification))
  (values 'presentation-object
          (format nil "#<NOTIFICATION #~D ~A: ~A>"
                  (notification-id n) (notification-app-name n) (notification-summary n))))

(defvar *notifications* nil)
(defvar *next-notification-id* 1)
(defvar *notifications-dirty-p* nil)
(defvar *toast-hit-boxes* nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'notifications-present-p))

(defun notifications-present-p ()
  "True when at least one desktop notification toast is currently active (0 B GC)."
  (consp *notifications*))

(defun list-notifications ()
  (copy-list *notifications*))

(defun notifications-dirty-p ()
  *notifications-dirty-p*)

(defun mark-notifications-clean ()
  (setf *notifications-dirty-p* nil))

(defun push-notification (&key (app-name "generix") (summary "Notice") (body "")
                               (urgency :normal) (timeout-ms 6000) action-fn)
  "Enqueue a clickable Motif/Genera desktop notification toast."
  (let* ((id (prog1 *next-notification-id* (incf *next-notification-id*)))
         (n (make-desktop-notification
             :id id
             :app-name (or app-name "generix")
             :summary (or summary "")
             :body (or body "")
             :urgency urgency
             :created-ts (get-internal-real-time)
             :timeout-ms timeout-ms
             :action-fn action-fn)))
    (push n *notifications*)
    (setf *toast-hit-boxes* nil)
    ;; Cap visible toast stack at 4 newest items
    (when (> (length *notifications*) 4)
      (setf *notifications* (subseq *notifications* 0 4)))
    (setf *notifications-dirty-p* t)
    n))

(defun copy-text-or-notify (backend text app-name)
  "Return TEXT on success. A failed copy can leave a previous command ready
to paste. Tell the user without disclosing either text in the toast."
  (if (copy-clipboard-text backend text)
      text
      (progn
        (push-notification :app-name app-name :summary "Copy failed"
                           :body (if (plusp (length text)) "Clipboard may hold older text."
                                     "Select some text first."))
        nil)))

(defun dismiss-notification (id)
  "Dismiss notification with numeric ID (or :ALL to clear all)."
  (let ((before (length *notifications*)))
    (if (eq id :all)
        (setf *notifications* nil)
        (setf *notifications* (remove id *notifications* :key #'notification-id :test #'=)))
    (when (/= before (length *notifications*))
      (setf *toast-hit-boxes* nil)
      (setf *notifications-dirty-p* t)
      t)))

(defun expire-notifications ()
  "Remove expired notifications. Returns T if any expired (0 work when empty)."
  (when *notifications*
    (let ((now (get-internal-real-time)) (changed nil))
      (dolist (note *notifications* changed)
        (let ((ms (notification-timeout-ms note)))
          (when (and (plusp ms)
                     (>= (- now (notification-created-ts note))
                         (truncate (* ms internal-time-units-per-second) 1000)))
            (dismiss-notification (notification-id note))
            (setf changed t)))))))

(defun toast-hit-test (sx sy)
  (when *notifications*
    (let ((ix (truncate sx))
          (iy (truncate sy)))
      (dolist (b *toast-hit-boxes*)
        (when (and (>= ix (presentation-box-x b))
                   (< ix (+ (presentation-box-x b) (presentation-box-w b)))
                   (>= iy (presentation-box-y b))
                   (< iy (+ (presentation-box-y b) (presentation-box-h b))))
          (return-from toast-hit-test b)))))
  nil)

;;; ---------------------------------------------------------------------------
;;; 2. Optional D-Bus org.freedesktop.Notifications Bridge (Standalone Safe)
;;; ---------------------------------------------------------------------------

(defvar *dbus-bridge-proc* nil)
(defvar *dbus-bridge-stream* nil)

(defparameter *dbus-bridge-py*
  "import sys, json
try:
    import dbus, dbus.service, dbus.mainloop.glib
    from gi.repository import GLib
except Exception:
    sys.exit(0)
dbus.mainloop.glib.DBusGMainLoop(set_as_default=True)
bus = dbus.SessionBus()
if bus.name_has_owner('org.freedesktop.Notifications'):
    sys.exit(0)
bus_name = dbus.service.BusName('org.freedesktop.Notifications', bus)
nid = 0
class Server(dbus.service.Object):
    @dbus.service.method('org.freedesktop.Notifications', in_signature='susssasa{sv}i', out_signature='u')
    def Notify(self, app_name, replaces_id, app_icon, summary, body, actions, hints, expire_timeout):
        global nid
        nid += 1
        urg = int(hints.get('urgency', 1)) if hints else 1
        print(json.dumps({'app': str(app_name), 'summary': str(summary), 'body': str(body),
                          'urg': urg, 'timeout': int(expire_timeout)}), flush=True)
        return nid
    @dbus.service.method('org.freedesktop.Notifications', in_signature='u', out_signature='')
    def CloseNotification(self, id):
        pass
    @dbus.service.method('org.freedesktop.Notifications', in_signature='', out_signature='as')
    def GetCapabilities(self):
        return ['body']
    @dbus.service.method('org.freedesktop.Notifications', in_signature='', out_signature='ssss')
    def GetServerInformation(self):
        return ('generix', 'cl-LILAC', '0.1', '1.2')
Server(bus_name, '/org/freedesktop/Notifications')
GLib.MainLoop().run()
")

(defun start-dbus-notification-bridge ()
  "Start optional org.freedesktop.Notifications D-Bus bridge if unclaimed on SessionBus."
  (when (null *dbus-bridge-proc*)
    (ignore-errors
      ;; Prefer system /usr/bin/python3 when present so distro dbus/gi bindings are found
      ;; even if a user-space Python (Homebrew, pyenv, venv) shadows python3 on $PATH.
      (let* ((py (if (probe-file "/usr/bin/python3") "/usr/bin/python3" "python3"))
             (p (sb-ext:run-program py (list "-c" *dbus-bridge-py*)
                                    :search t :wait nil :output :stream :error nil)))
        (when p
          (setf *dbus-bridge-proc* p
                *dbus-bridge-stream* (sb-ext:process-output p))))))
  (not (null *dbus-bridge-proc*)))

(defun stop-dbus-notification-bridge ()
  (when *dbus-bridge-proc*
    (ignore-errors (sb-ext:process-kill *dbus-bridge-proc* 15))
    (ignore-errors (sb-ext:process-close *dbus-bridge-proc*))
    (setf *dbus-bridge-proc* nil
          *dbus-bridge-stream* nil)))

(defun %extract-json-str (line key)
  (let* ((pat (format nil "\"~A\": \"" key))
         (pos (search pat line)))
    (when pos
      (let* ((start (+ pos (length pat)))
             (end (position #\" line :start start)))
        (when end (subseq line start end))))))

(defun poll-dbus-notifications ()
  "Non-blockingly drain any incoming D-Bus notification lines into PUSH-NOTIFICATION."
  (when (and *dbus-bridge-stream* (open-stream-p *dbus-bridge-stream*))
    (let ((got nil))
      (loop while (ignore-errors (listen *dbus-bridge-stream*)) do
        (let ((line (ignore-errors (read-line *dbus-bridge-stream* nil nil))))
          (when (and line (> (length line) 2))
            (let ((app (or (%extract-json-str line "app") "dbus"))
                  (sum (or (%extract-json-str line "summary") "Notification"))
                  (bdy (or (%extract-json-str line "body") "")))
              (push-notification :app-name app :summary sum :body bdy)
              (setf got t)))))
      got)))

;;; ---------------------------------------------------------------------------
;;; 3. Motif Presentation Toast Renderer & Session Lock Screen Renderer
;;; ---------------------------------------------------------------------------

(defun render-notification-toasts (canvas screen-x screen-y)
  "Render active Motif/Genera notification cards into CANVAS and record clickable hit-boxes."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (litho-p (litho-theme-p th))
         (notes *notifications*)
         (card-h 66)
         (gap 8)
         (y 0)
         (boxes '()))
    (canvas-clear canvas #x00000000)
    (dolist (n notes)
      (when (<= (+ y card-h) h)
        (let* ((urg (notification-urgency n))
               (bar-col (if litho-p
                            (case urg
                              (:critical (theme-chrome-err-fg th))
                              (:low      (theme-chrome-accent-fg th))
                              (otherwise (theme-signal-accent th)))
                            (case urg
                              (:critical (theme-semantic-fg th :err :surface :chrome))
                              (:low      (theme-semantic-fg th :accent :surface :chrome))
                              (otherwise (bevel-ramp-base ar)))))
               (nid (notification-id n))
               (nobj n)
               (cw (if litho-p (max 40 (- w 3)) w))
               (ch (if litho-p (- card-h 3) card-h)))
          (if litho-p
              (progn
                ;; Crisp 3x3 hard-offset shadow strictly within canvas bounds + paper card + 2px ink border
                (canvas-fill-hard-shadow canvas 0 y cw ch :offset-x 3 :offset-y 3
                                         :rgba (theme-shadow-rgba th))
                (canvas-fill-rect canvas 0 y cw ch (theme-surface-2 th))
                (canvas-stroke-rect canvas 0 y cw ch 2 (theme-hairline th))
                ;; 5px semantic left urgency stripe
                (canvas-fill-rect canvas 2 (+ y 2) 5 (- ch 4) bar-col))
              (progn
                ;; Hairline outline + raised finish-aware card
                (canvas-fill-rect canvas 0 y w card-h (theme-hairline th))
                (theme-paint-bevel canvas 1 (+ y 1) (- w 2) (- card-h 2)
                                   (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                   :bevel 2 :hairline-p nil
                                   :accent-top-rgba (when (eq urg :critical) bar-col))
                ;; Left urgency accent stripe
                (canvas-fill-rect canvas 4 (+ y 4) 5 (- card-h 8) bar-col)))
          ;; Header row: App name + close [x] gadget
          (canvas-draw-text canvas (truncate-text (string-upcase (notification-app-name n)) 18)
                            14 (+ y 5) (theme-semantic-fg th :accent :surface :chrome) :font :mono-bold)
          (let ((cx (if litho-p (- cw 22) (- w 24)))
                (cy (if litho-p (+ y 5) (+ y 4))))
            (if litho-p
                (progn
                  (canvas-fill-rect canvas cx cy 18 16 (theme-surface-0 th))
                  (canvas-stroke-rect canvas cx cy 18 16 1 (theme-hairline th)))
                (theme-paint-bevel canvas cx cy 18 16
                                   (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                   :bevel 1))
            (canvas-draw-text canvas "x" (+ cx 6) (+ cy 1) (bevel-ramp-fg cr) :font :mono-small)
            (push (make-presentation-box :x (+ screen-x cx) :y (+ screen-y cy) :w 18 :h 16
                                         :object nobj :ptype 'presentation-object
                                         :label (format nil "[DISMISS:~D]" nid)
                                         :action-fn (lambda (hh e)
                                                      (declare (ignore hh e))
                                                      (dismiss-notification nid)))
                  boxes))
          ;; Summary + Body lines
          (canvas-draw-text canvas (truncate-text (notification-summary n) 34)
                            14 (+ y 22) (bevel-ramp-fg cr) :font :ui-bold)
          (when (> (length (notification-body n)) 0)
            (canvas-draw-text canvas (truncate-text (notification-body n) 38)
                              14 (+ y 42)
                              (if litho-p (theme-chrome-muted-fg th) (bevel-ramp-fg cr))
                              :font :ui-small))
          ;; Card body click action
          (push (make-presentation-box :x (+ screen-x 2) :y (+ screen-y y 2)
                                       :w (if litho-p (- cw 26) (- w 28)) :h (- ch 4)
                                       :object nobj :ptype 'presentation-object
                                       :label (format nil "[TOAST:~D]" nid)
                                       :action-fn (lambda (hh e)
                                                    (declare (ignore hh e))
                                                    (when (functionp (notification-action-fn nobj))
                                                      (funcall (notification-action-fn nobj)))
                                                    (dismiss-notification nid)))
                boxes)
          (incf y (+ card-h gap)))))
    (setf *toast-hit-boxes* (nreverse boxes))
    *toast-hit-boxes*))

(defun render-lock-screen (canvas input-len &optional status-msg)
  "Render a crisp Motif / Symbolics workstation session lock screen into CANVAS."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (litho-p (litho-theme-p th))
         (bw 420)
         (bh 190)
         (bx (max 16 (truncate (- w bw) 2)))
         (by (max 16 (truncate (- h bh) 2))))
    (render-backdrop-canvas th canvas)
    (if litho-p
        (progn
          ;; Crisp hard-offset graphic shadow + paper dialog frame + 2px ink border
          (canvas-fill-hard-shadow canvas bx by bw bh :offset-x 6 :offset-y 6
                                   :rgba (theme-shadow-rgba th))
          (canvas-fill-rect canvas bx by bw bh (theme-surface-2 th))
          (canvas-stroke-rect canvas bx by bw bh 2 (theme-hairline th))
          ;; Solid-ink titlebar with 5px signal-accent left bar + 2px bottom ink rule
          (canvas-fill-rect canvas (+ bx 2) (+ by 2) (- bw 4) 30 (theme-active-base th))
          (canvas-fill-rect canvas (+ bx 2) (+ by 2) 5 30 (theme-signal-accent th))
          (canvas-fill-rect canvas (+ bx 2) (+ by 32) (- bw 4) 2 (theme-hairline th))
          (canvas-draw-text canvas "GENERIX WORKSTATION :: SESSION LOCKED"
                            (+ bx 16) (+ by 10) (bevel-ramp-fg ar) :font :mono-bold)
          ;; Time + prompt
          (multiple-value-bind (sec min hr) (get-decoded-time)
            (declare (ignore sec))
            (canvas-draw-text canvas (format nil "~2,'0D:~2,'0D  -  Enter passphrase + Return to unlock" hr min)
                              (+ bx 20) (+ by 48) (bevel-ramp-fg cr) :font :ui))
          ;; Crisp bordered password input well
          (canvas-fill-rect canvas (+ bx 20) (+ by 80) (- bw 40) 32 (theme-well-base th))
          (canvas-stroke-rect canvas (+ bx 20) (+ by 80) (- bw 40) 32 2 (theme-signal-accent th))
          (let ((dots (if (> input-len 0)
                          (make-string (min 36 input-len) :initial-element #\*)
                          "(press Return to unlock)")))
            (canvas-draw-text canvas dots (+ bx 30) (+ by 88)
                              (if (> input-len 0) (theme-well-fg th) (theme-muted-fg th))
                              :font :mono-bold))
          (when (and status-msg (> (length status-msg) 0))
            (canvas-draw-text canvas status-msg (+ bx 20) (+ by 126) (theme-chrome-err-fg th) :font :mono-small))
          (canvas-draw-text canvas "Ctrl+Alt+F1..F12 emergency VT switch active in Tier 0"
                            (+ bx 20) (+ by 154) (theme-chrome-muted-fg th) :font :ui-small))
        (progn
          ;; Outer drop shadow + finish-aware Motif dialog frame
          (canvas-fill-rect canvas (+ bx 8) (+ by 8) bw bh #x06080CFF)
          (canvas-fill-rect canvas bx by bw bh (theme-hairline th))
          (theme-paint-bevel canvas (+ bx 2) (+ by 2) (- bw 4) (- bh 4)
                             (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                             :bevel 3 :hairline-p nil)
          ;; Titlebar
          (theme-paint-bevel canvas (+ bx 6) (+ by 6) (- bw 12) 26
                             (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                             :bevel 2 :accent-top-rgba (bevel-ramp-hi ar))
          (canvas-draw-text canvas "GENERIX WORKSTATION :: SESSION LOCKED"
                            (+ bx 16) (+ by 12) (bevel-ramp-fg ar) :font :mono-bold)
          ;; Time + prompt
          (multiple-value-bind (sec min hr) (get-decoded-time)
            (declare (ignore sec))
            (canvas-draw-text canvas (format nil "~2,'0D:~2,'0D  -  Enter passphrase + Return to unlock" hr min)
                              (+ bx 20) (+ by 48) (bevel-ramp-fg cr) :font :ui))
          ;; Sunken password well
          (theme-paint-bevel canvas (+ bx 20) (+ by 80) (- bw 40) 32
                             (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                             :bevel 2 :sunken-p t :sheen-p nil)
          (let ((dots (if (> input-len 0)
                          (make-string (min 36 input-len) :initial-element #\*)
                          "(press Return to unlock)")))
            (canvas-draw-text canvas dots (+ bx 30) (+ by 88)
                              (if (> input-len 0)
                                  (theme-semantic-fg th :kw :surface :well)
                                  (theme-semantic-fg th :muted :surface :well))
                              :font :mono-bold))
          (when (and status-msg (> (length status-msg) 0))
            (canvas-draw-text canvas status-msg (+ bx 20) (+ by 126)
                              (theme-semantic-fg th :warn :surface :chrome) :font :mono-small))
          (canvas-draw-text canvas "Ctrl+Alt+F1..F12 emergency VT switch active in Tier 0"
                            (+ bx 20) (+ by 154) (bevel-ramp-fg cr) :font :ui-small)))))
