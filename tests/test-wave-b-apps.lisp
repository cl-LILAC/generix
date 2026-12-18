;;;; Standalone fixture tests, including real Wayland pixels.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(unless (find-package :generix.ai-quota)
  (load "apps/ai-quota/ai-quota.lisp"))
(unless (find-package :generix.switchyard-app)
  (load "apps/switchyard/switchyard-app.lisp"))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(defpackage #:generix.wave-b-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:q #:generix.ai-quota) (#:sy #:generix.switchyard-app) (#:fp #:generix.front-panel)))
(in-package #:generix.wave-b-tests)

(defun check (label ok) (record-check label ok))
(defun write-text (path text)
  (let ((tmp (make-pathname :type "tmp" :defaults path)))
    (with-open-file (out tmp :direction :output :if-exists :supersede) (write-string text out))
    (uiop:rename-file-overwriting-target tmp path)))

(defun snapshot (capture reset &optional (codex-capture capture))
  (format nil "{\"schema_version\":1,\"generated_at\":~D,\"providers\":[
    {\"id\":\"claude\",\"model\":\"Sonnet\",\"plan\":\"Pro\",\"source_host\":\"studio\",\"captured_at\":~D,
     \"quota_captured_at\":~D,\"items\":[
     {\"key\":\"five_hour\",\"kind\":\"percent\",\"label\":\"Claude 5h\",\"available\":true,\"primary\":true,
      \"remaining_pct\":38,\"raw_remaining_pct\":38,\"resets_at\":~D},
     {\"key\":\"seven_day\",\"kind\":\"percent\",\"label\":\"Claude 7d\",\"available\":true,\"remaining_pct\":82},
     {\"key\":\"credits\",\"kind\":\"credits\",\"label\":\"Extra usage\",\"available\":true,\"display_value\":\"$18.50\"}]},
    {\"id\":\"codex\",\"model\":\"GPT-6\",\"source_host\":\"studio\",\"captured_at\":~D,\"items\":[
     {\"key\":\"primary\",\"kind\":\"percent\",\"label\":\"Codex 5h\",\"available\":true,\"remaining_pct\":66,\"resets_at\":~D},
     {\"key\":\"secondary\",\"kind\":\"percent\",\"label\":\"Codex 7d\",\"available\":true,\"remaining_pct\":91},
     {\"key\":\"credits\",\"kind\":\"credits\",\"label\":\"Credits\",\"available\":true,\"display_value\":\"240\"}]},
    {\"id\":\"agy\",\"model\":\"Gemini\",\"source_host\":\"render\",\"captured_at\":~D,\"items\":[
     {\"key\":\"gemini-hour\",\"label\":\"Gemini hourly\",\"kind\":\"percent\",\"available\":true,\"primary\":true,\"remaining_pct\":54.5},
     {\"key\":\"other\",\"label\":\"Model reserve\",\"kind\":\"percent\",\"available\":true,\"primary\":false,\"remaining_pct\":12}]}]}"
    capture (+ capture 7200) capture reset codex-capture (+ reset 3600) capture))

(defun quota-tests (path)
  (let ((obj (q:parse-json "{\"a\":[null,false,true,-2.5e2],\"glyph\":\"\\uD83D\\uDE80\\n\"}")))
    (check "JSON arrays, escaped surrogate pairs, null and false"
      (and (equalp #(nil :false t -250) (q:json-field obj "a"))
           (equal (format nil "🚀~%") (q:json-field obj "glyph")))))
  (dolist (bad '("01" "1e+" "[false,]" "{\"x\": 1}x" "\"\\ud800\"" "#.(error)"))
    (check "Invalid JSON rejected" (handler-case (progn (q:parse-json bad) nil) (error () t))))
  (let ((q:*stale-seconds* 10))
    (write-text path (snapshot 100 120))
    (q:refresh-quota 109)
    (let* ((p (first (q:quota-providers))) (b (first (q:provider-buckets p))))
      (check "Raw provider, primary model and credit balance"
        (and (= 38 (q:remaining-percent p)) (eq :current (q:quota-state p))
             (= 54.5 (q:remaining-percent (third (q:quota-providers))))
             (equal "$18.50" (q::bucket-value (third (q:provider-buckets p))))))
      (let* ((codex (second (q:quota-providers)))
             (primary (first (q:provider-buckets codex)))
             (record (q::bucket-record primary)))
        (check "Different providers can each own a credits key"
          (and (equal "240" (q::bucket-value (third (q:provider-buckets codex))))
               (not (eq (third (q:provider-buckets p)) (third (q:provider-buckets codex))))))
        (flet ((reject (items message)
                 (write-text path (format nil "{\"schema_version\":1,\"providers\":[
                   {\"id\":\"claude\",\"items\":[]},~A]}" items))
                 (q:refresh-quota 109)
                 (check message
                   (and (equal message q::*snapshot-message*)
                        (eq b (first (q:provider-buckets p))) (= 38 (q:remaining-percent p))
                        (eq primary (first (q:provider-buckets codex)))
                        (eq record (q::bucket-record primary)) (= 66 (q:remaining-percent codex))))))
          (reject "{\"id\":\"codex\",\"items\":[
                    {\"key\":\"primary\",\"kind\":\"percent\",\"label\":\"Short\",\"available\":true,\"remaining_pct\":12},
                    {\"key\":\"primary\",\"kind\":\"percent\",\"label\":\"Long\",\"available\":true,\"remaining_pct\":67}]}"
                  "Duplicate quota item key")
          (reject "{\"id\":\"claude\",\"items\":[]}" "Duplicate quota provider ID"))
        (write-text path (snapshot 100 120))
        (q:refresh-quota 109)
        (check "A corrected snapshot reuses the original bucket with a fresh record"
          (and (equal "Collector snapshot" q::*snapshot-message*)
               (eq primary (first (q:provider-buckets codex)))
               (not (eq record (q::bucket-record primary))))))
      (q:refresh-quota 110)
      (check "Staleness uses quota_captured_at including equality" (eq :stale (q:quota-state p)))
      (q:refresh-quota 119)
      (check "Pre-reset percentage is retained" (= 38 (q:remaining-percent b)))
      (check "The countdown keeps its last minute before reset"
        (equal "Resets in 0h 01m" (q::countdown b)))
      (q:refresh-quota 120)
      (check "The reset replaces the cached minute"
        (equal "Reset passed" (q::countdown b)))
      (check "At the reset second the window rolls over and the limiting stale window signals reset"
        (and (= 100 (q:remaining-percent b)) (= 82 (q:remaining-percent p))
             (eq :stale-reset (q:quota-state b)) (eq :stale-reset (q:quota-state p))))
      (let ((theme (generix.theme:active-theme)))
        (check "Stale reset alternates muted and amber ink"
               (and (= (let ((q::*blink-lit* nil)) (q::ink b theme)) (generix.theme:theme-muted-fg theme))
                    (= (let ((q::*blink-lit* t)) (q::ink b theme)) (generix.theme:theme-warn-fg theme)))))
      (write-text path "{bad")
      (q:refresh-quota 121)
      (check "Interrupted snapshot retains last readable metrics" (= 100 (q:remaining-percent b)))
      (write-text path (snapshot (q::unix-now) (+ (q::unix-now) 9300) (- (q::unix-now) 8300)))
      (q:refresh-quota)
      (check "Fresh snapshot reuses provider and window objects"
        (and (eq p (first (q:quota-providers))) (eq b (first (q:provider-buckets p)))
             (eq :current (q:quota-state p)))))))

(defun async-quota-test (path)
  (let ((saved (uiop:read-file-string path))
        (provider (first (q:quota-providers))))
    (flet ((await-result ()
             (loop repeat 500
                   when (sb-thread:with-mutex (q::*async-parse-lock*) q::*async-parse-result*)
                     return t
                   do (sleep .01)
                   finally (error "Quota parser did not reply"))))
      (unwind-protect
           (progn
             (write-text path (concatenate 'string (snapshot 147 180)
                                           (make-string 66000 :initial-element #\Space)))
             (q::read-snapshot :allow-async t)
             (await-result)
             (check "Large collector snapshots install once on the compositor thread"
               (and (q::%drain-async-snapshot) (null (q::%drain-async-snapshot))
                    (eq provider (first (q:quota-providers))) (= 147 (q::captured provider))
                    (> q::*snapshot-size* q::*async-parse-threshold-bytes*)
                    (not (q::read-snapshot :allow-async t))))
             ;; Force the worker to open the file after a collector rename.
             (write-text path (snapshot 148 180))
             (q::%start-async-snapshot-parse path q::*snapshot-ino* q::*snapshot-mtime* q::*snapshot-size*)
             (await-result)
             (check "The worker cannot stamp a replacement with stale metadata"
               (and (null (q::%drain-async-snapshot)) (= 147 (q::captured provider))
                    (q::read-snapshot) (= 148 (q::captured provider)))))
        (write-text path saved)
        (q:refresh-quota)))))

(defun polling-test (path)
  (let* ((fp (fp:make-front-panel-state)) (q::*next-check* 0)
         (start (get-internal-real-time)) (now (q::unix-now)) (source (uiop:read-file-string path)))
    (q::poll-quota fp start)
    (let ((p (first (q:quota-providers))))
      (unwind-protect
           (progn
             (write-text path (snapshot (- now 20000) (1- now)))
             (q::poll-quota fp (+ start (* 4 internal-time-units-per-second)))
             (check "Changed snapshot waits for the 5-second poll deadline" (= 38 (q:remaining-percent p)))
             (q::poll-quota fp (+ start (* 5 internal-time-units-per-second)))
             (check "Due poll rereads the file and advances the reset cue" (eq :stale-reset (q:quota-state p))))
        (write-text path source) (q:refresh-quota)))))

(defun inspector-rows-present-p (object)
  (let ((body (make-instance 'generix.apps::item-list)))
    (inspect-object object body)
    (and (ui-children body) (every (lambda (row) (typep row 'ui-node)) (ui-children body)))))

(defparameter *fixtures*
  '((:hosts . "{\"revision\":7,\"hosts\":[{\"id\":\"studio\",\"name\":\"Studio\",\"kind\":\"workstation\",\"verification\":{\"state\":\"verified\"}},{\"id\":\"render\",\"name\":\"Render node\",\"kind\":\"server\"}]}")
    (:fleet . "{\"hosts\":[{\"id\":\"studio\",\"name\":\"Studio\",\"hostname\":\"studio.local\",\"observation\":{\"freshness\":\"fresh\"}},{\"id\":\"render\",\"name\":\"Render node\",\"hostname\":\"render.local\",\"observation\":{\"freshness\":\"stale\"}}]}")
    (:android . "{\"devices\":[{\"device_id\":\"handheld\",\"name\":\"Handheld\",\"model\":\"Pocket\",\"online\":true,\"transport_kind\":\"usb\"}]}")
    (:leases . "{\"ledgers\":[{\"device\":\"STUDIO\",\"state\":\"held\",\"current\":{\"lease_id\":\"lease-1\",\"owner\":\"builder\",\"scope\":\"Lisp build\"}},{\"device\":\"RENDER\",\"state\":\"free\",\"current\":null},{\"device\":\"POCKET\",\"state\":\"free\",\"blocked\":{\"reason\":\"Maintenance\"}}]}")
    (:compute . "{\"configured\":true,\"hosts\":[{\"host_id\":\"render\",\"hostname\":\"render.local\",\"eligible_now\":true,\"logical_cpus\":16,\"usable_ram_mib\":24576}]}")
    (:artifacts . "{\"artifacts\":[{\"id\":\"desk-demo\",\"title\":\"Desktop proof\",\"project\":\"generix\",\"filename\":\"desk.png\",\"size_bytes\":24576}]}")))
(defun pump (s &optional (n 4)) (dotimes (i n) (session-step s :timeout-ms 8)))
(defun until-refresh (s)
  (loop repeat 1200 do (pump s 1)
        unless sy::*job* return t do (sleep .005) finally (error "Switchyard refresh timed out")))

(defun click-node (s win node button &optional (mods 0))
  (pump s)
  (let* ((root (ui-app-root (native-window-app win))) (entry (window-entry win))
         (x (+ (surface-entry-x entry) (generix.ui::root-origin-x root) (ui-x node) 5))
         (y (+ (surface-entry-y entry) (generix.ui::root-origin-y root) (ui-y node) 7))
         (backend (session-backend s)))
    (hal-inject-pointer-motion backend (float x 1f0) (float y 1f0))
    (pump s)
    (hal-inject-pointer-button backend button 1 mods)
    (pump s)
    (hal-inject-pointer-button backend button 0 mods)
    (pump s)))

(defun close-tool (win) (invoke-command 'close-window (window-entry win)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.025))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defun idle-test (s a b)
  (generix.notifications:dismiss-notification :all)
  ;; Let post-GC finalizers from closed fixture streams and windows finish
  ;; while wlroots drains pending input and damage, before sampling idle.
  (sb-ext:gc :full t)
  (pump s 12)
  (dotimes (i 80) (session-step s :timeout-ms 0))
  (let ((pa (ui-paint-count a)) (pb (ui-paint-count b)))
    (let ((start (sb-ext:get-bytes-consed)))
      (dotimes (i 4096) (session-step s :timeout-ms 0))
      (let ((bytes (- (sb-ext:get-bytes-consed) start)))
        (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
        (assert (zerop bytes))))
    (assert (and (= pa (ui-paint-count a)) (= pb (ui-paint-count b))))))

(defun reload-in-fixture (dir)
  ;; The system reload also loads executable user configuration. Point it
  ;; at this standalone test's private configuration location.
  (let* ((symbol 'generix.settings:settings-default-config-path)
         (saved (symbol-function symbol)))
    (unwind-protect
         (progn
           (setf (symbol-function symbol) (lambda () (merge-pathnames "config.lisp" dir)))
           (invoke-command 'reload-generix nil))
      (setf (symbol-function symbol) saved))))

(defun instrument-window (s id)
  (let* ((fp (session-front-panel s)) (inst (fp:find-panel-instrument id)))
    (session-sync-workspace s :force t)
    (check "Instrument rendered and acquired a real Front Panel hit box"
           (find inst (fp:front-panel-hit-boxes fp) :key #'generix.canvas:presentation-box-object))
    (fp:instrument-handle-click inst (session-engine s) fp)))

(defun instrument-paint-test (s)
  ;; Paint each instrument into its own cleared canvas. This exercises paint
  ;; even though the retained panel normally skips idle frames entirely.
  (let ((canvas (generix.canvas:make-rgba-canvas 110 60))
        (theme (generix.theme:active-theme)) (fp (session-front-panel s)) (engine (session-engine s)))
    (unwind-protect
         (dolist (id '(:ai-quota :switchyard-leases))
           (let ((inst (fp:find-panel-instrument id)))
             (generix.canvas:canvas-clear canvas 0)
             (flet ((paint () (fp:instrument-render inst canvas 0 0 (fp:instrument-width inst) 60 engine fp theme)))
               (dotimes (i 10) (paint))
               (check "Instrument draws pixels from cached data"
                      (loop for i below (* 110 60) thereis
                        (plusp (sb-sys:sap-ref-32 (generix.canvas:canvas-sap canvas) (* i 4)))))
               (sb-ext:gc :full t)
               (pump s 12)
               (dotimes (i 64) (paint))
               (let ((before (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096) (paint))
                 (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                   (check (format nil "~A cached paints: ~D B in 4096 calls" id bytes) (zerop bytes)))))))
      (generix.canvas:destroy-rgba-canvas canvas))
    ;; Verify AI Quota renders 3 horizontal circular rings across left/middle/right slots
    ;; at both Front Panel (44px) and compact Top Strip (24px) heights, and 0 B at 2x HiDPI.
    (let* ((inst (fp:find-panel-instrument :ai-quota))
           (iw (fp:instrument-width inst))
           (hi (generix.canvas:make-rgba-canvas iw 44 :scale-fp (* 2 generix.canvas:+canvas-scale-fp-one+)))
           (compact (generix.canvas:make-rgba-canvas iw 24)))
      (unwind-protect
           (progn
             (generix.canvas:canvas-clear compact 0)
             (fp:instrument-render inst compact 0 0 iw 24 engine fp theme)
             (flet ((slot-painted-p (c x0 x1 h)
                      (let ((sap (generix.canvas:canvas-sap c))
                            (pw (generix.canvas:canvas-pixel-width c)))
                        (loop for py below h thereis
                          (loop for px from x0 below x1 thereis
                            (plusp (sb-sys:sap-ref-32 sap (* 4 (+ (* py pw) px)))))))))
               (check "AI Quota draws 3 distinct horizontal gauges at compact 24px height"
                      (and (slot-painted-p compact 0 35 24)
                           (slot-painted-p compact 35 70 24)
                           (slot-painted-p compact 70 iw 24))))
             (generix.canvas:canvas-clear hi 0)
             (dotimes (i 8) (fp:instrument-render inst hi 0 0 iw 44 engine fp theme))
             (sb-ext:gc :full t)
             (let ((before (sb-ext:get-bytes-consed)))
               (dotimes (i 256) (fp:instrument-render inst hi 0 0 iw 44 engine fp theme))
               (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                 (check (format nil "AI Quota 2x HiDPI ring gauges allocate ~D B in 256 calls" bytes)
                        (zerop bytes))))
             ;; Write 2x HiDPI preview of the 3 circular gauges on Chroma Lithograph light paper
             (let ((litho (or (ignore-errors (generix.theme:find-theme :chroma-litho-light)) theme)))
               (generix.canvas:canvas-clear hi (generix.theme:bevel-ramp-base (generix.theme:theme-chrome-ramp litho)))
               (fp:instrument-render inst hi 0 0 iw 44 engine fp litho)
               (let* ((pw (generix.canvas:canvas-pixel-width hi))
                      (ph (generix.canvas:canvas-pixel-height hi))
                      (rgba (make-array (* 4 pw ph) :element-type '(unsigned-byte 8)))
                      (sap (generix.canvas:canvas-sap hi)))
                 (dotimes (i (* pw ph))
                   (let ((px (sb-sys:sap-ref-32 sap (* i 4))) (o (* i 4)))
                     (setf (aref rgba o)       (ldb (byte 8 16) px)
                           (aref rgba (+ o 1)) (ldb (byte 8 8) px)
                           (aref rgba (+ o 2)) (ldb (byte 8 0) px)
                           (aref rgba (+ o 3)) (ldb (byte 8 24) px))))
                 (write-rgba-png "build/ai-quota-rings-2x.png" rgba pw ph))))
        (generix.canvas:destroy-rgba-canvas hi)
        (generix.canvas:destroy-rgba-canvas compact)))))

(defun desktop-tests (s dir gate)
  (let* ((qw (instrument-window s :ai-quota)) (qa (native-window-app qw)))
    (pump s)
    (let ((provider (first (q:quota-providers))))
      (check "Quota inspector exposes typed windows and credit details"
             (and (eq 'q:ai-quota-provider (present-object provider))
                  (eq 'q:ai-quota-bucket (present-object (first (q:provider-buckets provider))))
                  (inspector-rows-present-p provider) (inspector-rows-present-p (first (q:provider-buckets provider))))))
    (check "Quota instrument opens its retained app" (typep qa 'q:ai-quota-app))
    (capture s "build/ai-quota-demo.png")
    (let* ((sw (instrument-window s :switchyard-leases)) (desk (native-window-app sw))
           (tabs (sy::desk-tabs desk)) (tables (sy::desk-tables desk)))
      (pump s 64)
      (check "Desktop runs with a pending background refresh" (and sy::*job* (typep desk 'sy:switchyard-desk-app)))
      (sb-thread:signal-semaphore gate)
      (until-refresh s)
      (check "Ledger badge counts blocked devices" (equal "1 alert" sy::*badge*))
      (loop for class in '(sy:sy-host sy:sy-lease sy:sy-host sy:sy-artifact)
            for table in tables for i from 0 do
              (setf (ui-selected-index tabs) i)
              (pump s)
              (let ((row (first (ui-children table))))
                (check "Tab shows live typed presentations"
                       (and (eq (ui-parent table) (first (ui-active-children tabs)))
                            (typep row 'ui-presentation-chip) (typep (ui-object row) class)
                            (eq class (present-object (ui-object row)))
                            (inspector-rows-present-p (ui-object row))))))
      (setf (ui-selected-index tabs) 0 (ui-value (sy::desk-filter-input desk)) "PoCkEt")
      (check "Fleet filter finds an Android device by model"
             (equal '("Handheld") (mapcar #'second (ui-rows (first tables)))))
      (setf (ui-value (sy::desk-filter-input desk)) "")
      (let ((host (first (first (ui-rows (first tables)))))
            (bucket (first (q:provider-buckets (first (q:quota-providers))))))
        (sy:refresh-switchyard)
        (load "apps/ai-quota/ai-quota.lisp") (load "apps/switchyard/switchyard-app.lisp")
        (check "Open apps reload while a refresh is in flight" (reload-in-fixture dir))
        (until-refresh s)
        (check "Reload and refresh retain widget and presentation identity"
               (and (eq tabs (sy::desk-tabs desk)) (eq host (caar (ui-rows (first tables))))
                    (eq bucket (first (q:provider-buckets (first (q:quota-providers))))))))
      (let ((lease-file (merge-pathnames "leases.json" dir)))
        (write-text lease-file "{}") (sy:refresh-switchyard) (until-refresh s)
        (check "Failed lease feed keeps previous rows and marks the badge offline"
               (and (equal "Offline" sy::*badge*) (= 3 (length (ui-rows (second tables))))))
        (write-text lease-file (cdr (assoc :leases *fixtures*)))
        (sy:refresh-switchyard) (until-refresh s))
      (generix.notifications:dismiss-notification :all)
      (setf (ui-selected-index tabs) 1)
      (let ((table (second tables)))
        (setf (ui-rows table) '((nil "NIL")))
        (click-node s sw (first (ui-children table)) 274)
        (let ((listener (native-window-app (session-listener-win s))))
          (check "Middle-click splices the actual NIL"
                 (multiple-value-bind (value present) (gethash 1 (generix.apps:listener-app-splice-table listener))
                   (and present (null value)))))
        (close-tool (session-listener-win s))
        (click-node s sw (first (ui-children table)) 273 #x40)
        (let ((ins (native-window-app (session-inspector-win s))))
          (check "A presented NIL opens the inspector" (and (null (generix.apps:inspector-app-target ins))
                                                           (generix.apps::inspector-chosen-p ins))))
        (close-tool (session-inspector-win s))
        (sy::update-desk desk))
      (instrument-paint-test s)
      (idle-test s (ui-app-root qa) (ui-app-root desk))
      (close-tool qw)
      (setf (ui-selected-index tabs) 0)
      (capture s "build/switchyard-demo.png")
      (close-tool sw)
      (check "Closing the windows detaches both views" (and (null q::*quota-windows*) (null sy::*desk-windows*))))))

(ensure-directories-exist "build/")
(with-checks ("Wave B desktop apps")
  (with-temp-dir (dir "wave-b-" :in "build/")
    (let* ((q:*ai-quota-state-dir* dir)
           (gate (sb-thread:make-semaphore))
           (first-fetch t)
           (main-thread sb-thread:*current-thread*)
           (sy:*switchyard-source*
             (lambda (topic)
               (assert (not (eq main-thread sb-thread:*current-thread*)))
               (when first-fetch
                 (setf first-fetch nil)
                 (unless (sb-thread:wait-on-semaphore gate :timeout 10) (error "Refresh blocked compositor")))
               (uiop:read-file-string (merge-pathnames (format nil "~(~A~).json" topic) dir)))))
      (dolist (fixture *fixtures*)
        (write-text (merge-pathnames (format nil "~(~A~).json" (car fixture)) dir) (cdr fixture)))
      (quota-tests (merge-pathnames "status.json" dir))
      (async-quota-test (merge-pathnames "status.json" dir))
      (polling-test (merge-pathnames "status.json" dir))
      (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
        (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
      (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                       :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect (desktop-tests s dir gate) (destroy-desktop-session s))))))
(format t "~&Wave B desktop app checks passed.~%")
