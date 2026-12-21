(in-package #:generix.signal)

(defclass signal-app (ui-window-app)
  ((history :initform nil :accessor history)
   (baseline :initform nil :accessor baseline)
   (selected :initform nil :accessor selected)
   (destination :initform nil :accessor destination)
   (watch :initform nil :accessor watch)
   (scenario :initform nil :accessor scenario)
   (sample-index :initform 0 :accessor sample-index)
   (problem :initform nil :accessor problem)
   (pending :initform nil :accessor pending))
  (:default-initargs :title "Generix Signal"))

(defun node (app id) (ui-find-node (ui-app-root app) id))
(defun latest (app) (first (history app)))
(defun paragraph (text &optional role)
  (make-instance 'ui-wrapped-label :text text :color-role role))
(defun badge (label role)
  (make-instance 'ui-badge :text label :led-role role :color-role role :surface :sunken-well))

;; Stack the two inspectors on a tiled desktop. Measure wrapped text at the
;; actual column width so the outer scroll view can reach the last line.
(defclass inspectors (ui-container) ())
(defun column-width (w) (if (< w 900) w (floor (- w 10) 2)))
(defmethod ui-measure ((n inspectors) w h)
  (let* ((cw (column-width w))
         (a (nth-value 1 (ui-measure (first (ui-children n)) cw h)))
         (b (nth-value 1 (ui-measure (second (ui-children n)) cw h))))
    (values 0 (if (= cw w) (+ a b 10) (max a b)))))
(defmethod ui-layout ((n inspectors) x y w h)
  (destructuring-bind (left right) (ui-children n)
    (let ((cw (column-width w)))
      (if (= cw w)
          (let ((top (nth-value 1 (ui-measure left w h))))
            (ui-layout left x y w top)
            (ui-layout right x (+ y top 10) w (max 0 (- h top 10))))
          (progn (ui-layout left x y cw h)
                 (ui-layout right (+ x cw 10) y (- w cw 10) h))))))

(defun port-row (app p)
  (let ((old (port-by-id (baseline app) (port-id p))))
    (list p (port-label p)
          (format nil "~:D" (port-rx p))
          (format nil "~:D" (port-tx p))
          (if (continuous-p p old) (format nil "+~:D" (- (port-rx p) (port-rx old))) "--"))))

(defun port-summary (app p)
  (let ((old (port-by-id (baseline app) (port-id p))))
    (cond ((not (port-online p)) "RNS reports this interface offline. Its totals may predate the outage.")
          ((not (continuous-p p old)) "No continuous counters since the mark. Mark a new baseline to compare.")
          ((= (port-rx p) (port-rx old))
           (if (radio-p p) "No new radio bytes since the mark. An online radio can still be quiet."
               "No new receive bytes on this interface since the mark."))
          (t "Receive traffic increased. Background packets count too. Check the destination's path before drawing conclusions."))))

(defun port-detail (app p)
  (let ((details (radio-details p)))
    (multiple-value-bind (rx tx) (traffic-series (port-id p) (history app))
      (ui-col :padding 0 :gap 6
        (ui-row :padding 0
          (badge (if (port-online p) "ONLINE" "OFFLINE") (if (port-online p) :ok :warn))
          (ui-lbl (port-type p) :weight 1 :shrink-p t :font :ui-bold)
          (when (port-bitrate p)
            (ui-lbl (format nil "~,1F kbps" (/ (port-bitrate p) 1000)) :font :mono)))
        (paragraph (port-name p) :accent)
        (when (plusp (length details)) (paragraph details))
        (ui-row :padding 0
          (ui-lbl "BYTES PER SAMPLE" :font :mono-small :color-role :muted :weight 1 :shrink-p t)
          (ui-lbl "Receive" :color-role :ok :font :ui-bold)
          (ui-lbl "Send" :color-role :warn :font :ui-bold))
        (if (< (length rx) 2)
            (ui-well (paragraph "Refresh to plot consecutive samples. A break in the counters starts a new trace." :muted))
            (let ((peak (max (reduce #'max rx) (reduce #'max tx))))
              (make-instance 'ui-sparkline :min-h 96 :samples rx :secondary-samples tx
                             :max (max 1 peak) :readout (format nil "Peak ~:D B" peak)
                             :tooltip "Each interval covers one refresh. The two lines use the same byte scale.")))
        (paragraph (port-summary app p))))))

(defun update-port (app)
  (let ((p (ui-value (node app :ports))))
    (setf (selected app) (when p (port-id p)))
    (ui-rebuild-children (node app :port-detail)
      (list (if p (port-detail app p)
                (paragraph "No external interfaces reported by this station." :muted))))))

(defun route-row (sample route)
  (let ((p (route-port sample route)))
    (list route (route-address route) (if p (port-label p) (route-interface route))
          (if (expired-p sample route) "Expired" (princ-to-string (route-hops route))))))

(defun path-note (app route p)
  (cond ((expired-p (latest app) route) "This entry had expired by the snapshot time. Refresh to check for a newer route.")
        ((null p) "The path names an interface missing from this snapshot. RNS reads the two tables separately.")
        ((not (port-online p)) "The recorded interface is offline. This cached path may be stale.")
        ((radio-p p) "RNS lists the radio for this destination. That path alone cannot confirm a reply or identify the source of every byte.")
        ((search "AutoInterface" (port-type p))
         "This path uses local discovery. A message delivered on this path leaves the LoRa link untested.")
        (t "RNS reports the next hop and distance. A cached route cannot confirm current delivery.")))

;; The local path table can identify a next hop, never the entire mesh.
(defclass path-trace (ui-node)
  ((next-hop :initarg :next-hop :reader trace-next-hop)
   (target :initarg :target :reader trace-target)
   (role :initarg :role :reader trace-role))
  (:default-initargs :min-h 58))

(defmethod ui-render ((trace path-trace) canvas theme root)
  (let* ((x (ui-draw-x trace root)) (y (ui-draw-y trace root))
         (width (ui-w trace)) (cy (+ y 15)) (mid (+ x (floor width 2)))
         (margin (min 54 (floor width 6)))
         (left (+ x margin)) (right (- (+ x width) margin))
         (color (generix.theme:theme-semantic-fg theme (trace-role trace) :surface :well))
         (ink (generix.theme:theme-semantic-fg theme :fg :surface :well))
         (paper (generix.theme:theme-well-base theme)))
    (with-widget-clip (canvas x y width (ui-h trace))
      (flet ((point (cx text)
               (generix.canvas:canvas-fill-disc canvas cx cy 7 color)
               (generix.canvas:canvas-fill-disc canvas cx cy 4 paper)
               (generix.canvas:canvas-draw-text canvas text
                 (- cx (floor (generix.canvas:measure-text text :font :mono-small) 2))
                 (+ y 30) ink :font :mono-small)))
        (generix.canvas:canvas-draw-line canvas left cy (if (trace-next-hop trace) mid right)
                                           cy color :thickness 2)
        (when (trace-next-hop trace)
          (loop for sx from mid below (- right 5) by 10 do
            (generix.canvas:canvas-draw-line canvas sx cy (+ sx 4) cy color :thickness 2))
          (point mid (trace-next-hop trace)))
        (point left "Local")
        (point right (trace-target trace))))))

(defun path-diagram (r)
  (when (plusp (route-hops r))
    (make-instance 'path-trace
      :role (if (> (route-hops r) 1) :accent :ok)
      :next-hop (when (> (route-hops r) 1)
                  (if (route-via r) (subseq (route-via r) 0 8) "Next hop"))
      :target (subseq (route-address r) 0 8)
      :tooltip "Solid shows the first hop. Dashes cover the unknown route beyond it.")))

(defun update-route (app)
  (let* ((r (ui-value (node app :paths)))
         (p (and r (route-port (latest app) r)))
         (id (and r (route-address r))))
    (setf (destination app) id)
    (ui-rebuild-children (node app :route-detail)
      (list
       (if r
           (ui-col :padding 0 :gap 6
             (ui-row :padding 0
               (ui-lbl "SELECTED PATH" :font :mono-small :color-role :muted :weight 1 :shrink-p t)
               (when p
                 (ui-btn "Show interface"
                         (lambda () (setf (ui-value (node app :ports)) p)
                           (update-port app)
                           (ui-scroll-to (node app :body) :y 0))
                         :id :show-port))
               (ui-btn (if (equal (watch app) id) "Unwatch" "Watch")
                       (lambda () (setf (watch app) (unless (equal (watch app) id) id))
                         (update-route app)) :id :watch))
             (ui-well :gap 2
               (ui-lbl id :font :mono :color-role :accent)
               (when (and p (port-online p) (not (expired-p (latest app) r)))
                 (path-diagram r))
               (paragraph (route-interface r))
               (paragraph (format nil "~D hop~:P~@[   |   Updated ~A~]~@[   |   Expires ~A~]"
                                  (route-hops r)
                                  (when (route-seen r) (clock-text (route-seen r)))
                                  (when (route-expires r) (clock-text (route-expires r)))))
               (when (route-via r)
                 (paragraph (format nil "Next hop   ~A" (route-via r)) :muted)))
             (paragraph (path-note app r p)))
           (paragraph (if (sample-routes (latest app))
                          "No matching destination. Try a shorter hash or interface name."
                          "No cached paths. A missing entry alone cannot establish that a peer is offline.") :muted)))))
  (let* ((id (watch app))
         (r (when id (find id (sample-routes (latest app)) :key #'route-address :test #'equal))))
    (ui-rebuild-children (node app :watched)
      (when id
        (list (ui-row :padding 0
                (ui-lbl (format nil "Watch  ~A..." (subseq id 0 10)) :font :mono-small)
                (ui-lbl (cond ((null r) "No path") ((expired-p (latest app) r) "Expired")
                              (t (route-interface r)))
                        :weight 1 :shrink-p t :color-role :accent)
                (ui-btn "Clear" (lambda () (setf (watch app) nil) (update-route app))
                        :id :clear-watch)))))))

(defun update-paths (app)
  (let* ((table (node app :paths))
         (filter (ui-value (node app :search)))
         (s (latest app))
         (visible (loop for r in (sample-routes s)
                        when (or (search filter (route-address r) :test #'char-equal)
                                 (search filter (route-interface r) :test #'char-equal))
                          collect r)))
    (setf (ui-rows table) (mapcar (lambda (r) (route-row s r)) visible)
          (ui-value table) (or (find (destination app) visible :key #'route-address :test #'equal)
                               (first visible)))
    (update-route app)))

(defun dashboard (app)
  (let* ((s (latest app))
         (ports (sample-ports s))
         (table (node app :ports)))
    (setf (ui-label-text (node app :mark-time))
          (format nil "RX since ~A" (clock-text (sample-time (baseline app))))
          (ui-rows table) (mapcar (lambda (p) (port-row app p)) ports)
          (ui-value table) (or (port-by-id s (selected app)) (find-if #'radio-p ports) (first ports)))
    (update-port app)
    (update-paths app)))

(defun show-status (app)
  (let* ((s (latest app)) (err (problem app)) (busy (pending app)) (demo (scenario app)))
    (setf (ui-enabled-p (node app :refresh)) (not busy)
          (ui-label-text (node app :refresh)) (cond (busy "Reading...") (demo "Sample") (t "Refresh"))
          (ui-enabled-p (node app :mark)) (and s (not err) (not busy))
          (ui-label-text (node app :toggle)) (if demo "Use local" "Simulate")
          (ui-visible-p (node app :scenarios)) (not (null demo))
          (ui-visible-p (node app :panes)) (not (null s)))
    (ui-rebuild-children (node app :status)
      (list (badge (cond (demo "SIMULATION") (busy "READING") ((and err s) "STALE")
                         (err "UNAVAILABLE") (t "LOCAL"))
                   (cond ((or demo err) :warn) (busy :accent) (t :ok)))
            (ui-lbl (if s (format nil "~A   |   ~D interfaces   ~D paths"
                                    (clock-text (sample-time s)) (length (sample-ports s))
                                    (length (sample-routes s)))
                        "Local Reticulum station")
                    :font :mono-small :weight 1 :shrink-p t)))
    (ui-rebuild-children (node app :notice)
      (cond ((and err s) (list (paragraph err :warn)
                               (paragraph "Showing the last successful sample." :muted)))
            (err (list (make-instance 'ui-section-card :title "Local Reticulum station"
                         :padding 12 :gap 10
                         :children (list (paragraph err :warn)
                                         (paragraph "Signal reads interface counters and cached paths from a shared instance on this computer. It never opens the radio port.")
                                         (ui-well :padding 8
                                           (ui-lbl "Offline comparison" :font :ui-bold)
                                           (paragraph "Choose Simulate to compare radio traffic, LAN traffic and a quiet receiver. All sample readings are invented."))))))
            ((not s) (list (paragraph "Reading the existing shared instance...")))))
    (ui-invalidate (ui-app-root app) :layout t)))

(defun counter-snapshot (sample)
  (make-sample :time (sample-time sample) :ports (sample-ports sample)))

(defun observe (app sample)
  (let ((previous (latest app)))
    (setf (problem app) nil)
    ;; Retire any marked interface as soon as it disappears or rolls back.
    (if previous
        (setf (sample-ports (baseline app))
              (remove-if-not
               (lambda (p) (continuous-p (port-by-id sample (port-id p))
                                         (port-by-id previous (port-id p))))
               (sample-ports (baseline app))))
        (setf (baseline app) (counter-snapshot sample)))
    ;; The graph only needs counters. Do not retain 32 copies of a path table.
    (when previous (setf (car (history app)) (counter-snapshot previous)))
    (push sample (history app))
    (when (> (length (history app)) 32) (setf (cdr (nthcdr 31 (history app))) nil))))

(defun mark (app)
  (when (and (latest app) (not (pending app)) (not (problem app)))
    (setf (baseline app) (counter-snapshot (latest app)))
    (dashboard app)))

(defvar *stations* nil)
(defvar *station-reader* 'read-station)

(defun poll-signal (session)
  (declare (ignore session))
  (dolist (app *stations*)
    (when (pending app)
      (dolist (reply (async:channel-drain (pending app)))
        (setf (pending app) nil)
        (cond ((eq :error (car reply)) (setf (problem app) "Invalid station response. Check the local RNS installation."))
              ((second reply) (observe app (second reply)) (dashboard app))
              (t (setf (problem app) (third reply))))
        (show-status app)))))

(defun refresh (app)
  (unless (pending app)
    (if (scenario app)
        (progn
          (observe app (example-sample (scenario app)
                                       (incf (sample-index app))
                                       (get-universal-time)))
          (dashboard app))
        (let ((mailbox (async:make-async-channel)))
          (async:submit-async-job *station-reader* :name "Signal station snapshot" :channel mailbox)
          (setf (pending app) mailbox)))
    (show-status app)))

(defun change-source (app mode)
  ;; Retiring the mailbox also makes a late result from the old source harmless.
  (setf (pending app) nil (history app) nil (baseline app) nil (problem app) nil
        (scenario app) mode (watch app) nil (selected app) nil (destination app) nil
        (ui-value (node app :search)) "")
  (ui-scroll-to (node app :body) :y 0)
  (if mode
      (let ((now (get-universal-time)))
        (setf (ui-value (node app :scenarios)) mode (sample-index app) 8)
        (loop for i from 0 to 8 do (observe app (example-sample mode i (+ (- now 8) i))))
        (setf (destination app) (route-address (car (last (sample-routes (latest app))))))
        (dashboard app)
        (show-status app))
      (refresh app)))

(defun make-inspectors (app)
  (let ((ports (make-instance 'ui-table :id :ports :fit-viewport-p t :sticky-header-p t
                 :headers '("Interface" "RX bytes" "TX bytes" "RX gain")
                 :column-weights '(4 2 2 2)
                 :action (lambda (n) (declare (ignore n)) (update-port app))))
        (paths (make-instance 'ui-table :id :paths :fit-viewport-p t :sticky-header-p t
                 :headers '("Destination hash" "Interface" "Hops") :column-weights '(5 3 2)
                 :action (lambda (n) (declare (ignore n)) (update-route app)))))
    (make-instance 'inspectors :id :panes :weight 1 :children
      (list
       (make-instance 'ui-section-card :title "Station" :gap 8 :padding 10
         :header-actions (list (ui-lbl "" :id :mark-time :font :mono-small :color-role :muted))
         :children (list (ui-scroll ports :shrink-p t :auto-hide-p t :min-h 106 :weight 1 :well-p t)
                         (ui-col :id :port-detail :padding 0)))
       (make-instance 'ui-section-card :title "Destinations" :gap 8 :padding 10
         :children
         (list (ui-row :padding 0 (ui-lbl "Find" :color-role :muted)
                 (make-instance 'ui-text-input :id :search :weight 1
                   :tooltip "Filter cached paths by destination hash or interface."
                   :on-change (lambda (n value) (declare (ignore n value))
                                (when (latest app)
                                  (ui-scroll-to (ui-parent paths) :y 0) (update-paths app)))))
               (ui-scroll paths :shrink-p t :auto-hide-p t :min-h 128 :weight 2 :well-p t)
               (ui-col :id :watched :padding 0)
               (ui-col :id :route-detail :padding 0)))))))

(defmethod initialize-instance :after ((app signal-app) &key)
  (ui-attach (ui-app-root app)
    (ui-col :padding 8 :gap 6
      (ui-toolbar :padding 0 :gap 6
        (ui-btn "Refresh" (lambda () (refresh app)) :id :refresh :primary t
                :tooltip "Read counters and cached paths again. F5")
        (ui-btn "Mark baseline" (lambda () (mark app)) :id :mark
                :tooltip "Compare the next refresh with the displayed receive counters.")
        (ui-btn "Simulate" (lambda () (change-source app (unless (scenario app) :radio))) :id :toggle))
      (ui-status-bar :id :status)
      (make-instance 'ui-segmented-bar :id :scenarios :visible-p nil
        :options '((:radio "Radio RX") (:lan "LAN only") (:quiet "No reception"))
        :on-change (lambda (n mode) (declare (ignore n)) (change-source app mode)))
      (ui-scroll (ui-col :padding 0 :gap 4 (ui-col :padding 0 :id :notice) (make-inspectors app))
                 :id :body :shrink-p t :auto-hide-p t)))
  (pushnew app *stations*)
  (session:register-session-poller :signal 'poll-signal)
  (refresh app))

(defmethod win:app-handle-key ((app signal-app) win engine kc ks mods state)
  (if (and (= state 1) (zerop mods) (= ks #xffc2))
      (progn (refresh app) t)
      (call-next-method)))

(defmethod win:app-window-closing :after ((app signal-app) win)
  (declare (ignore win))
  (setf (pending app) nil *stations* (remove app *stations*))
  (unless *stations* (session:unregister-session-poller :signal)))

;; Advertise rollback only on a desktop that actually bundles Signal.
(when (asdf:find-system "generix/signal" nil)
  (pushnew '("signal" . "generix/signal") generix.packages:*builtin-package-systems*
           :key #'car :test #'equal))

(define-application signal (:title "Generix Signal" :default-activity :dev)
  "Inspect local Reticulum interfaces, traffic and known paths."
  (make-instance 'signal-app))

(define-command open-signal ((ignored presentation-object)) ()
  "Open Generix Signal to compare interface traffic and inspect Reticulum paths."
  (declare (ignore ignored))
  (when session:*active-session*
    (session:open-session-tool 'signal
      :existing (find-if (lambda (w) (and (win:native-window-live-p w)
                                           (typep (win:native-window-app w) 'signal-app)))
                         (session:session-native-windows session:*active-session*)))))
