(in-package #:generix.signal)

(defclass signal-app (ui-window-app)
  ((history :initform nil :accessor history)
   (baseline :initform nil :accessor baseline)
   (rf-metrics :initform nil :accessor rf-metrics)
   (peers :initform nil :accessor peers)
   (selected :initform nil :accessor selected)
   (destination :initform nil :accessor destination)
   (watch :initform nil :accessor watch)
   (scenario :initform nil :accessor scenario)
   (sample-index :initform 0 :accessor sample-index)
   (problem :initform nil :accessor problem)
   (pending :initform nil :accessor pending)
   (action-pending :initform nil :accessor action-pending)
   (action-label :initform nil :accessor action-label)
   (action-refresh-p :initform nil :accessor action-refresh-p)
   (last-action :initform nil :accessor last-action)
   (editing-peer-hash :initform nil :accessor editing-peer-hash)
   (editing-peer-kind :initform :rnsh :accessor editing-peer-kind)
   (service-available-p :initform nil :accessor service-available-p))
  (:default-initargs :title "Generix Signal"))

(defvar *stations* nil)
(defvar *station-reader* 'read-station)
(defvar *route-requester* 'request-route)
(defvar *probe-runner* 'probe-destination)
(defvar *service-controller* 'control-rnsd-service)
(defvar *service-available-p* 'rnsd-user-service-available-p)
(defvar *identity-reader* 'read-local-rnsh-identity)
(defvar *shell-launcher* 'default-shell-launcher)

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

(defun port-rf (app p)
  (when p (cdr (assoc (port-id p) (rf-metrics app) :test #'equal))))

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
  (let* ((details (radio-details p))
         (rf (port-rf app p))
         (rf-line (rf-health-details rf))
         (interf (rf-interference-badge-text rf)))
    (multiple-value-bind (rx tx) (traffic-series (port-id p) (history app))
      (ui-col :padding 0 :gap 6
        (ui-row :padding 0 :gap 6
          (badge (if (port-online p) "ONLINE" "OFFLINE") (if (port-online p) :ok :warn))
          (when interf (badge interf :warn))
          (ui-lbl (port-type p) :weight 1 :shrink-p t :font :ui-bold)
          (when (port-bitrate p)
            (ui-lbl (format nil "~,1F kbps" (/ (port-bitrate p) 1000)) :font :mono)))
        (paragraph (port-name p) :accent)
        (when (plusp (length details)) (paragraph details))
        (when (and rf-line (plusp (length rf-line)))
          (ui-well :padding 6
            (make-instance 'ui-wrapped-label :text rf-line :font :mono-small)))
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

(defun entry-address (entry)
  (etypecase entry
    (null nil)
    (route (route-address entry))
    (peer-bookmark (peer-bookmark-hash entry))))

(defun destination-display-cell (app hash)
  (let ((label (peer-display-name (peers app) hash)))
    (if label
        (format nil "~A (~A)" label (short-hash hash))
        hash)))

(defun route-row (app sample route)
  (let ((p (route-port sample route)))
    (list route
          (destination-display-cell app (route-address route))
          (if p (port-label p) (route-interface route))
          (if (expired-p sample route) "Expired" (princ-to-string (route-hops route))))))

(defun bookmark-row (peer)
  (list peer
        (format nil "~A (~A)" (peer-bookmark-name peer) (short-hash (peer-bookmark-hash peer)))
        (format nil "Saved (~A)" (peer-kind-label (peer-bookmark-kind peer)))
        "No path"))

(defun path-note (app route p)
  (cond ((null route)
         "No cached route on this station yet. Use Find Route to query the network or Probe to check live reachability.")
        ((expired-p (latest app) route) "This entry had expired by the snapshot time. Refresh or Find Route to check for a newer path.")
        ((null p) "The path names an interface missing from this snapshot. RNS reads the two tables separately.")
        ((not (port-online p)) "The recorded interface is offline. This cached path may be stale.")
        ((radio-p p) "RNS lists the radio for this destination. Use Probe for round-trip confirmation or Open Shell to connect.")
        ((search "AutoInterface" (port-type p))
         "This path uses local discovery. A message delivered on this path leaves the LoRa link untested.")
        (t "RNS reports the next hop and distance. Use Probe to confirm live round-trip reachability.")))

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
  (when (and r (plusp (route-hops r)))
    (make-instance 'path-trace
      :role (if (> (route-hops r) 1) :accent :ok)
      :next-hop (when (> (route-hops r) 1)
                  (if (route-via r) (short-hash (route-via r)) "Next hop"))
      :target (short-hash (route-address r))
      :tooltip "Solid shows the first hop. Dashes cover the unknown route beyond it.")))

(defun active-target-hash (app)
  "Resolve the currently focused 32-hex destination hash (table selection or typed hash)."
  (or (entry-address (ui-value (node app :paths)))
      (normalize-hash (ui-value (node app :search)))))

(defun submit-action (app label fn &key refresh-after-p)
  (unless (action-pending app)
    (let ((mailbox (async:make-async-channel)))
      (setf (action-pending app) mailbox
            (action-label app) label
            (action-refresh-p app) refresh-after-p)
      (async:submit-async-job fn :name (format nil "Signal ~A" label) :channel mailbox)
      (show-status app)
      (update-route app))))

(defun trigger-find-route (app hash)
  (let ((h (normalize-hash hash))
        (fn *route-requester*))
    (when (and h (not (scenario app)))
      (submit-action app "Finding route"
                     (lambda () (funcall fn h))
                     :refresh-after-p t))))

(defun trigger-probe (app hash)
  (let* ((peer (find-peer (peers app) hash))
         (target (peer-probe-target peer hash))
         (fn *probe-runner*))
    (when (and target (not (scenario app)))
      (submit-action app "Probing"
                     (lambda () (funcall fn target))
                     :refresh-after-p t))))

(defun trigger-radio-service (app action)
  (let ((fn *service-controller*))
    (submit-action app (if (eq action :start) "Starting radio" "Stopping radio")
                   (lambda () (funcall fn action))
                   :refresh-after-p t)))

(defun trigger-read-identity (app)
  (let ((fn *identity-reader*))
    (submit-action app "Reading rnsh ID"
                   (lambda () (funcall fn))
                   :refresh-after-p nil)))

(defun trigger-open-shell (app hash)
  (let* ((h (normalize-hash hash))
         (peer (and h (find-peer (peers app) h)))
         (label (and peer (peer-bookmark-name peer))))
    (when (and h (not (scenario app)))
      (handler-case
          (let ((argv (build-rnsh-argv h)))
            (funcall *shell-launcher* h label argv)
            (setf (last-action app)
                  (make-action-report :kind :shell :target h :ok t
                                      :summary (format nil "Opened rnsh terminal for ~A"
                                                       (or label (short-hash h)))
                                      :detail (format nil "Target ~A (window stays open on exit)." h))))
        (error (err)
          (setf (last-action app)
                (make-action-report :kind :shell :target h :ok nil
                                    :summary "Could not open rnsh terminal"
                                    :detail (princ-to-string err)))))
      (update-route app)
      (show-status app))))

(defun open-peer-editor (app hash)
  (let* ((h (normalize-hash hash))
         (existing (and h (find-peer (peers app) h))))
    (when h
      (setf (editing-peer-hash app) h
            (editing-peer-kind app) (if existing (peer-bookmark-kind existing) :rnsh))
      (update-route app))))

(defun close-peer-editor (app)
  (setf (editing-peer-hash app) nil)
  (update-route app))

(defun commit-peer-editor (app)
  (let* ((h (editing-peer-hash app))
         (name-node (node app :peer-name))
         (probe-node (node app :peer-probe))
         (name (sanitize-label (and name-node (ui-value name-node))))
         (raw-probe (and probe-node (string-trim '(#\Space #\Tab) (ui-value probe-node))))
         (probe (normalize-hash raw-probe)))
    (cond ((not h) (close-peer-editor app))
          ((zerop (length name))
           (setf (last-action app)
                 (make-action-report :kind :peer :target h :ok nil
                                     :summary "Enter a peer name before saving."
                                     :detail "Use a short label like 'higole-01 shell'."))
           (update-route app))
          ((and raw-probe (plusp (length raw-probe)) (null probe))
           (setf (last-action app)
                 (make-action-report :kind :peer :target h :ok nil
                                     :summary "Invalid optional probe hash."
                                     :detail "Leave Probe hash blank or enter a 32-character hex hash."))
           (update-route app))
          (t
           (let ((peer (make-peer-bookmark :name name :hash h
                                           :kind (editing-peer-kind app)
                                           :probe-hash probe)))
             (setf (peers app) (upsert-signal-peer (peers app) peer)
                   (editing-peer-hash app) nil
                   (last-action app)
                   (make-action-report :kind :peer :target h :ok t
                                       :summary (format nil "Saved peer '~A'" name)
                                       :detail (format nil "~A (~A)" h (peer-kind-label (peer-bookmark-kind peer)))))
             (handler-case (save-signal-peers (peers app))
               (error (err)
                 (setf (last-action app)
                       (make-action-report :kind :peer :target h :ok nil
                                           :summary "Saved in memory, disk write failed"
                                           :detail (princ-to-string err)))))
             (if (latest app) (update-paths app) (show-status app)))))))

(defun delete-peer-bookmark (app hash)
  (let ((h (normalize-hash hash)))
    (when h
      (setf (peers app) (remove-signal-peer (peers app) h)
            (editing-peer-hash app) nil
            (last-action app)
            (make-action-report :kind :peer :target h :ok t
                                :summary "Removed saved peer"
                                :detail h))
      (ignore-errors (save-signal-peers (peers app)))
      (if (latest app) (update-paths app) (show-status app)))))

(defun make-action-result-view (app)
  (let ((rep (last-action app)))
    (when rep
      (ui-well :padding 6 :gap 4
        (ui-row :padding 0 :gap 6
          (badge (if (action-report-ok rep) "OK" "NOTE")
                 (if (action-report-ok rep) :ok :warn))
          (ui-lbl (action-report-summary rep) :font :ui-bold :weight 1 :shrink-p t)
          (ui-lbl (clock-text (action-report-time rep)) :font :mono-small :color-role :muted)
          (ui-btn "Dismiss" (lambda () (setf (last-action app) nil) (update-route app) (show-status app))
                  :id :dismiss-action))
        (when (and (action-report-detail rep) (plusp (length (action-report-detail rep))))
          (paragraph (action-report-detail rep) :muted))))))

(defun make-peer-editor-view (app hash existing)
  (let ((kind-bar (make-instance 'ui-segmented-bar :id :peer-kind
                    :options '((:rnsh "Shell") (:probe "Probe") (:lxmf "LXMF") (:peer "Peer"))
                    :value (editing-peer-kind app)
                    :on-change (lambda (n val) (declare (ignore n))
                                 (setf (editing-peer-kind app) val)))))
    (ui-well :padding 8 :gap 6
      (ui-lbl (format nil "SAVE PEER  ~A" (short-hash hash)) :font :mono-small :color-role :accent)
      (ui-row :padding 0 :gap 6
        (ui-lbl "Name" :color-role :muted)
        (make-instance 'ui-text-input :id :peer-name :weight 1
          :value (if existing (peer-bookmark-name existing) "")
          :tooltip "Friendly name shown instead of raw 32-hex hash."))
      kind-bar
      (ui-row :padding 0 :gap 6
        (ui-lbl "Probe" :color-role :muted)
        (make-instance 'ui-text-input :id :peer-probe :weight 1
          :value (or (and existing (peer-bookmark-probe-hash existing)) "")
          :tooltip "Optional 32-hex rnstransport.probe hash for this host."))
      (ui-row :padding 0 :gap 6
        (ui-btn "Save" (lambda () (commit-peer-editor app)) :id :save-peer :primary t)
        (when existing
          (ui-btn "Remove" (lambda () (delete-peer-bookmark app hash)) :id :remove-peer))
        (ui-btn "Cancel" (lambda () (close-peer-editor app)) :id :cancel-peer)))))

(defun update-route (app)
  (let* ((s (latest app))
         (entry (ui-value (node app :paths)))
         (r (if (typep entry 'route) entry nil))
         (p (and s r (route-port s r)))
         (id (active-target-hash app))
         (peer (and id (find-peer (peers app) id)))
         (live-p (and (not (scenario app)) (not (action-pending app))))
         (probe-hash (and id (peer-probe-target peer id)))
         (action-card (make-action-result-view app)))
    (setf (destination app) id)
    (ui-rebuild-children (node app :route-detail)
      (remove nil
        (list
         action-card
         (if id
             (ui-col :padding 0 :gap 6
               (ui-row :padding 0 :gap 4
                 (ui-lbl (if peer
                             (format nil "~A  [~A]" (peer-bookmark-name peer)
                                     (peer-kind-label (peer-bookmark-kind peer)))
                             "SELECTED TARGET")
                         :font :mono-small :color-role (if peer :accent :muted)
                         :weight 1 :shrink-p t)
                 (when p
                   (ui-btn "Show interface"
                           (lambda () (setf (ui-value (node app :ports)) p)
                             (update-port app)
                             (ui-scroll-to (node app :body) :y 0))
                           :id :show-port))
                 (ui-btn (if (equal (watch app) id) "Unwatch" "Watch")
                         (lambda () (setf (watch app) (unless (equal (watch app) id) id))
                           (update-route app)) :id :watch))
               ;; Active easymode row
               (ui-row :padding 0 :gap 6
                 (let ((b (ui-btn "Find Route" (lambda () (trigger-find-route app id))
                                  :id :find-route
                                  :tooltip (if (scenario app)
                                               "Switch to Local station to send a path request."
                                               "Request a Reticulum path to this destination via rnpath."))))
                   (setf (ui-enabled-p b) live-p) b)
                 (let ((b (ui-btn "Probe" (lambda () (trigger-probe app id))
                                  :id :probe-target
                                  :tooltip (if (scenario app)
                                               "Switch to Local station to send a link probe."
                                               (format nil "Send a 1-packet rnprobe check to ~A." (short-hash probe-hash))))))
                   (setf (ui-enabled-p b) live-p) b)
                 (let ((b (ui-btn "Open Shell" (lambda () (trigger-open-shell app id))
                                  :id :open-shell :primary t
                                  :tooltip (if (scenario app)
                                               "Switch to Local station to open an rnsh terminal."
                                               "Launch a native Generix terminal running rnsh to this destination."))))
                   (setf (ui-enabled-p b) live-p) b)
                 (ui-btn (if peer "Edit Peer" "Save Peer")
                         (lambda () (open-peer-editor app id))
                         :id :edit-peer
                         :tooltip "Save or edit a friendly name and optional probe hash for this destination."))
               (when (equal (editing-peer-hash app) id)
                 (make-peer-editor-view app id peer))
               (ui-well :gap 2
                 (ui-lbl id :font :mono :color-role :accent)
                 (when (and peer (peer-bookmark-probe-hash peer)
                            (not (equal (peer-bookmark-probe-hash peer) id)))
                   (ui-lbl (format nil "Probe target  ~A" (peer-bookmark-probe-hash peer))
                           :font :mono-small :color-role :muted))
                 (when (and s r p (port-online p) (not (expired-p s r)))
                   (path-diagram r))
                 (when r
                   (paragraph (route-interface r)))
                 (when r
                   (paragraph (format nil "~D hop~:P~@[   |   Updated ~A~]~@[   |   Expires ~A~]"
                                      (route-hops r)
                                      (when (route-seen r) (clock-text (route-seen r)))
                                      (when (route-expires r) (clock-text (route-expires r))))))
                 (when (and r (route-via r))
                   (paragraph (format nil "Next hop   ~A" (route-via r)) :muted)))
               (paragraph (path-note app r p)))
             (paragraph (if (and s (or (sample-routes s) (peers app)))
                            "No matching destination. Enter a 32-hex hash above to discover a route, probe, or open a shell."
                            "No cached paths yet. Paste a 32-hex destination hash above to Find Route, Probe, Save Peer, or Open Shell.")
                        :muted))))))
  (let* ((id (watch app))
         (s (latest app))
         (r (when (and id s) (find id (sample-routes s) :key #'route-address :test #'equal)))
         (label (and id (or (peer-display-name (peers app) id) (format nil "~A..." (subseq id 0 10))))))
    (ui-rebuild-children (node app :watched)
      (when id
        (list (ui-row :padding 0
                (ui-lbl (format nil "Watch  ~A" label) :font :mono-small)
                (ui-lbl (cond ((null r) "No path") ((expired-p s r) "Expired")
                              (t (route-interface r)))
                        :weight 1 :shrink-p t :color-role :accent)
                (ui-btn "Clear" (lambda () (setf (watch app) nil) (update-route app))
                        :id :clear-watch)))))))

(defun destination-matches-filter-p (app filter hash &optional iface)
  (or (zerop (length filter))
      (search filter hash :test #'char-equal)
      (and iface (search filter iface :test #'char-equal))
      (let ((label (peer-display-name (peers app) hash)))
        (and label (search filter label :test #'char-equal)))))

(defun update-paths (app)
  (let* ((table (node app :paths))
         (filter (or (ui-value (node app :search)) ""))
         (s (latest app))
         (routes (if s (sample-routes s) nil))
         (route-hashes (mapcar #'route-address routes))
         (visible-routes
           (loop for r in routes
                 when (destination-matches-filter-p app filter (route-address r) (route-interface r))
                   collect r))
         (visible-bookmarks
           (unless (scenario app)
             (loop for peer in (peers app)
                   unless (member (peer-bookmark-hash peer) route-hashes :test #'equal)
                     when (destination-matches-filter-p app filter (peer-bookmark-hash peer)
                                                        (peer-kind-label (peer-bookmark-kind peer)))
                       collect peer)))
         (rows (append (mapcar (lambda (r) (route-row app s r)) visible-routes)
                       (mapcar #'bookmark-row visible-bookmarks)))
         (entries (mapcar #'first rows)))
    (setf (ui-rows table) rows
          (ui-value table) (or (find (destination app) entries :key #'entry-address :test #'equal)
                               (first entries)))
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
  (let* ((s (latest app)) (err (problem app)) (busy (pending app))
         (act (action-pending app)) (demo (scenario app))
         (svc-avail (service-available-p app))
         (radio-btn (node app :radio-svc))
         (id-btn (node app :my-id)))
    (setf (ui-enabled-p (node app :refresh)) (not busy)
          (ui-label-text (node app :refresh)) (cond (busy "Reading...") (demo "Sample") (t "Refresh"))
          (ui-enabled-p (node app :mark)) (and s (not err) (not busy))
          (ui-label-text (node app :toggle)) (if demo "Use local" "Simulate")
          (ui-visible-p (node app :scenarios)) (not (null demo))
          (ui-visible-p (node app :panes)) (not (null s)))
    (when radio-btn
      (setf (ui-visible-p radio-btn) (and svc-avail (not demo))
            (ui-enabled-p radio-btn) (not (or busy act))
            (ui-label-text radio-btn) (if (and s (not err)) "Stop Radio" "Start Radio")))
    (when id-btn
      (setf (ui-visible-p id-btn) (not demo)
            (ui-enabled-p id-btn) (not act)))
    (ui-rebuild-children (node app :status)
      (remove nil
        (list (badge (cond (demo "SIMULATION") (act (string-upcase (or (action-label app) "WORKING")))
                           (busy "READING") ((and err s) "STALE")
                           (err "UNAVAILABLE") (t "LOCAL"))
                     (cond ((or demo err) :warn) ((or busy act) :accent) (t :ok)))
              (ui-lbl (if s (format nil "~A   |   ~D interfaces   ~D paths~@[   |   ~D saved~]"
                                    (clock-text (sample-time s)) (length (sample-ports s))
                                    (length (sample-routes s))
                                    (when (and (not demo) (peers app)) (length (peers app))))
                          "Local Reticulum station")
                      :font :mono-small :weight 1 :shrink-p t))))
    (ui-rebuild-children (node app :notice)
      (cond ((and err s) (list (paragraph err :warn)
                               (paragraph "Showing the last successful sample." :muted)))
            (err
             (remove nil
               (list (make-instance 'ui-section-card :title "Local Reticulum station"
                       :padding 12 :gap 10
                       :children
                       (remove nil
                         (list (paragraph err :warn)
                               (paragraph "Signal reads interface counters and cached paths from a shared instance on this computer. It never opens the radio port directly.")
                               (when svc-avail
                                 (ui-row :padding 0 :gap 8
                                   (let ((b (ui-btn "Start Radio (rnsd)"
                                                    (lambda () (trigger-radio-service app :start))
                                                    :id :offline-start-radio :primary t)))
                                     (setf (ui-enabled-p b) (not (or busy act))) b)
                                   (ui-lbl "Starts your per-user cl-init :rnsd service." :color-role :muted)))
                               (make-action-result-view app)
                               (ui-well :padding 8
                                 (ui-lbl "Offline comparison" :font :ui-bold)
                                 (paragraph "Choose Simulate to compare radio traffic, LAN traffic and a quiet receiver. All sample readings are invented."))))))))
            ((not s) (list (paragraph "Reading the existing shared instance...")))))
    (ui-invalidate (ui-app-root app) :layout t)))

(defun counter-snapshot (sample)
  (make-sample :time (sample-time sample) :ports (sample-ports sample)))

(defun observe (app sample &optional rf-alist)
  (let ((previous (latest app)))
    (setf (problem app) nil
          (rf-metrics app) rf-alist)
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

(defun poll-signal (session)
  (declare (ignore session))
  (dolist (app *stations*)
    (when (pending app)
      (dolist (reply (async:channel-drain (pending app)))
        (setf (pending app) nil)
        (cond ((eq :error (car reply))
               (setf (problem app) "Invalid station response. Check the local RNS installation."))
              ((second reply)
               (observe app (second reply) (fourth reply))
               (dashboard app))
              (t (setf (problem app) (third reply))))
        (show-status app)))
    (when (action-pending app)
      (dolist (reply (async:channel-drain (action-pending app)))
        (let ((refresh-p (action-refresh-p app)))
          (setf (action-pending app) nil
                (action-label app) nil
                (action-refresh-p app) nil)
          (cond ((eq :error (car reply))
                 (setf (last-action app)
                       (make-action-report :kind :error :ok nil
                                           :summary "Action failed"
                                           :detail (princ-to-string (second reply)))))
                ((typep (second reply) 'action-report)
                 (setf (last-action app) (second reply))))
          (when (latest app) (update-route app))
          (show-status app)
          (when (and refresh-p (not (scenario app)))
            (refresh app)))))))

(defun refresh (app)
  (unless (pending app)
    (if (scenario app)
        (progn
          (observe app (example-sample (scenario app)
                                       (incf (sample-index app))
                                       (get-universal-time))
                   (example-rf-metrics (scenario app)))
          (dashboard app))
        (let ((mailbox (async:make-async-channel)))
          (async:submit-async-job *station-reader* :name "Signal station snapshot" :channel mailbox)
          (setf (pending app) mailbox)))
    (show-status app)))

(defun change-source (app mode)
  ;; Retiring the mailboxes makes any late result from the old source harmless.
  (setf (pending app) nil (action-pending app) nil (action-label app) nil
        (history app) nil (baseline app) nil (rf-metrics app) nil
        (problem app) nil (last-action app) nil (editing-peer-hash app) nil
        (scenario app) mode (watch app) nil (selected app) nil (destination app) nil
        (ui-value (node app :search)) "")
  (ui-scroll-to (node app :body) :y 0)
  (if mode
      (let ((now (get-universal-time))
            (rf (example-rf-metrics mode)))
        (setf (ui-value (node app :scenarios)) mode (sample-index app) 8)
        (loop for i from 0 to 8 do (observe app (example-sample mode i (+ (- now 8) i)) rf))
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
                 :headers '("Destination" "Interface" "Hops") :column-weights '(5 3 2)
                 :action (lambda (n) (declare (ignore n))
                           (setf (editing-peer-hash app) nil)
                           (update-route app)))))
    (make-instance 'inspectors :id :panes :weight 1 :children
      (list
       (make-instance 'ui-section-card :title "Station" :gap 8 :padding 10
         :header-actions (list (ui-lbl "" :id :mark-time :font :mono-small :color-role :muted))
         :children (list (ui-scroll ports :shrink-p t :auto-hide-p t :min-h 106 :weight 1 :well-p t)
                         (ui-col :id :port-detail :padding 0)))
       (make-instance 'ui-section-card :title "Destinations" :gap 8 :padding 10
         :children
         (list (ui-row :padding 0 (ui-lbl "Target" :color-role :muted)
                 (make-instance 'ui-text-input :id :search :weight 1
                   :tooltip "Filter saved peers/paths, or paste any 32-hex hash to Find Route, Probe, or Open Shell."
                   :on-change (lambda (n value) (declare (ignore n value))
                                (when (latest app)
                                  (ui-scroll-to (ui-parent paths) :y 0) (update-paths app)))))
               (ui-scroll paths :shrink-p t :auto-hide-p t :min-h 128 :weight 2 :well-p t)
               (ui-col :id :watched :padding 0)
               (ui-col :id :route-detail :padding 0)))))))

(defmethod initialize-instance :after ((app signal-app) &key)
  (setf (peers app) (load-signal-peers)
        (service-available-p app) (and *service-available-p* (funcall *service-available-p*)))
  (ui-attach (ui-app-root app)
    (ui-col :padding 8 :gap 6
      (ui-toolbar :padding 0 :gap 6
        (ui-btn "Refresh" (lambda () (refresh app)) :id :refresh :primary t
                :tooltip "Read counters and cached paths again. F5")
        (ui-btn "Mark baseline" (lambda () (mark app)) :id :mark
                :tooltip "Compare the next refresh with the displayed receive counters.")
        (ui-btn "Start Radio"
                (lambda ()
                  (trigger-radio-service app (if (and (latest app) (not (problem app))) :stop :start)))
                :id :radio-svc
                :tooltip "Start or stop the local per-user cl-init :rnsd radio service.")
        (ui-btn "My ID" (lambda () (trigger-read-identity app)) :id :my-id
                :tooltip "Display this machine's local rnsh client identity hash for remote allowlisting.")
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
  (setf (pending app) nil (action-pending app) nil *stations* (remove app *stations*))
  (unless *stations* (session:unregister-session-poller :signal)))

;; Advertise rollback only on a desktop that actually bundles Signal.
(when (asdf:find-system "generix/signal" nil)
  (pushnew '("signal" . "generix/signal") generix.packages:*builtin-package-systems*
           :key #'car :test #'equal))

(define-application signal (:title "Generix Signal" :default-activity :dev)
  "Inspect Reticulum interfaces, discover routes, probe links and launch rnsh shells."
  (make-instance 'signal-app))

(define-command open-signal ((ignored presentation-object)) ()
  "Open Generix Signal to inspect Reticulum stations, discover routes and launch rnsh shells."
  (declare (ignore ignored))
  (when session:*active-session*
    (session:open-session-tool 'signal
      :existing (find-if (lambda (w) (and (win:native-window-live-p w)
                                           (typep (win:native-window-app w) 'signal-app)))
                         (session:session-native-windows session:*active-session*)))))
