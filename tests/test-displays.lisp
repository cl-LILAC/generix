;;;; Standalone Display Arranger checks: profiles, the KEEP / REVERT timer and
;;;; the retained arranger driven by real pointer events on headless wlroots.
;;;;
;;;;   HOME=/tmp/generix-test-displays sbcl --noinform --non-interactive \
;;;;     --load tests/test-displays.lisp
(require :sb-posix)
;; Hermetic by construction: nothing below can read or write the real home.
(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 (concatenate 'string (string-right-trim "/" caller) "/")
                 "/tmp/generix-test-displays/")))
  (ensure-directories-exist home)
  (sb-posix:setenv "HOME" home 1)
  (sb-posix:setenv "XDG_CONFIG_HOME" (concatenate 'string home ".config") 1))
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(unless (find-package :generix.displays) (load "apps/displays/displays.lisp"))

(defpackage #:generix.displays-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal)
  (:local-nicknames (#:d #:generix.displays)))
(in-package #:generix.displays-tests)

(defun check (label ok)
  (assert ok () "Failed: ~A" label)
  (format t "~&[PASS] ~A~%" label))

(defmacro signals-p (condition &body body)
  `(handler-case (progn ,@body nil) (,condition () t)))

(defvar *now* 1000000 "The test clock, in milliseconds.")
(defvar *pwned* nil)

;;; Fixtures: what a compositor reports for freshly connected monitors.

(defun dp (&optional (name "DP-1"))
  (make-instance 'd:display-output
    :name name :make "Dell Inc." :model "U2723QE" :serial "7HX0001"
    :available-modes (list (d:make-display-mode 2560 1440 143998 t)
                           (d:make-display-mode 2560 1440 59951)
                           (d:make-display-mode 1920 1080 60000))))
(defun hdmi ()
  (make-instance 'd:display-output
    :name "HDMI-A-1" :make "LG Electronics" :model "24MP400" :serial "301NTAB"
    :available-modes (list (d:make-display-mode 1920 1080 60000 t)
                           (d:make-display-mode 1280 720 60000))))
(defun laptop ()
  (make-instance 'd:display-output
    :name "eDP-1" :make "BOE" :model "NE135A1M" :serial ""
    :available-modes (list (d:make-display-mode 2880 1920 120000 t)
                           (d:make-display-mode 2880 1920 60000))))

(defun named (outputs name) (find name outputs :key #'d:output-name :test #'equal))

(defun laptop-profile ()
  (let ((panel (laptop)))
    (setf (d:output-scale panel) 2.0)
    (d:make-display-profile (list panel) :name "Laptop")))

(defun desk-profile ()
  (let ((left (dp)) (right (hdmi)))
    (setf (d:output-primary-p left) t (d:output-x right) 2560)
    (d:make-display-profile (list left right) :name "Desk"
                            :front-panel-output (d:output-edid-fingerprint left))))

(defun file-text (path) (uiop:read-file-string path :external-format :utf-8))
(defun write-text (path text)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))

;;; ---------------------------------------------------------------------------
;;; Model
;;; ---------------------------------------------------------------------------

(defun fingerprint-tests ()
  (let ((monitor (dp)))
    (check "Fingerprint is FNV-1a of the normalised make, model and serial"
           (equal "edid-f35aebb32d68284b" (d:output-edid-fingerprint monitor)))
    (check "Fingerprint ignores case, padding and the connector name"
           (equal (d:output-edid-fingerprint monitor)
                  (d:output-edid-fingerprint
                   (make-instance 'd:display-output :name "DP-7" :make " dell inc. "
                     :model "u2723qe" :serial "7hx0001" :width 800 :height 600))))
    (check "A different serial is a different monitor"
           (not (equal (d:output-edid-fingerprint monitor)
                       (d:compute-edid-fingerprint :make "Dell Inc." :model "U2723QE"
                                                   :serial "7HX0002"))))
    (check "Field boundaries are part of the identity"
           (not (equal (d:compute-edid-fingerprint :make "AB" :model "C")
                       (d:compute-edid-fingerprint :make "A" :model "BC"))))
    (check "A raw EDID string identifies a monitor without make, model or serial"
           (and (equal "edid-e0a9b12b761c6894"
                       (d:compute-edid-fingerprint :edid "00 ff ff ff ff ff ff 00 10 ac"))
                (equal "edid-e0a9b12b761c6894"
                       (d:output-edid-fingerprint
                        (make-instance 'd:display-output :name "DP-2" :width 800 :height 600
                                                         :edid "00FFFFFFFFFFFF0010AC")))))
    (check "A display without EDID falls back to its connector"
           (equal "port-06666104d1926ad6" (d:compute-edid-fingerprint :name "Virtual-1")))
    (check "The fingerprint set is sorted and independent of connection order"
           (let ((a (d:fingerprint-set (list (dp) (hdmi)))) (b (d:fingerprint-set (list (hdmi) (dp)))))
             (and (equal a b) (equal a (sort (copy-list a) #'string<)))))))

(defun label-tests ()
  (let ((left (dp)) (right (hdmi)))
    (setf (d:output-primary-p left) t)
    (check "Primary label reads DP-1 2560x1440@144Hz [PRIMARY]"
           (equal "DP-1 2560x1440@144Hz [PRIMARY]" (d:output-label left)))
    (check "Secondary label reads HDMI-A-1 1920x1080@60Hz"
           (equal "HDMI-A-1 1920x1080@60Hz" (d:output-label right)))
    (setf (d:output-enabled-p right) nil)
    (check "A disabled output is labelled [OFF]"
           (equal "HDMI-A-1 1920x1080@60Hz [OFF]" (d:output-label right)))
    (check "Outputs and profiles are live presentations"
           (and (eq 'd:display-output (present-object left))
                (eq 'd:display-profile (present-object (desk-profile)))
                (presentation-subtypep 'd:display-output 'desktop-output)))))

(defun geometry-tests ()
  (let ((left (dp)) (right (hdmi)))
    (check "Within the threshold a dragged edge snaps flush to its neighbour"
           (equal '(2560 0) (multiple-value-list (d:snap-position right (list left) 2597 -31 40))))
    (check "Outside the threshold the drag position is left alone"
           (equal '(2700 300) (multiple-value-list (d:snap-position right (list left) 2700 300 40))))
    (check "Bottom corners snap together"
           (equal '(2560 360) (multiple-value-list (d:snap-position right (list left) 2550 340 40))))
    (check "A drop on top of another monitor lands on its nearest free edge"
           (equal '(600 1440) (multiple-value-list (d:place-output right (list left) 600 900))))
    (check "A drop far away is pulled back until the monitors share an edge"
           (multiple-value-bind (x y) (d:place-output right (list left) 9000 5000)
             (setf (d:output-x right) x (d:output-y right) y)
             (and (d:layout-gap-free-p (list left right))
                  (>= (d:shared-edge left right) 64))))
    (setf (d:output-x right) 2560 (d:output-y right) 0
          (d:output-scale left) 1.25 (d:output-transform left) :rotate-90)
    (check "Logical size follows scale, then rotation"
           (equal '(1152 2048) (multiple-value-list (d:output-logical-size left))))
    (check "A smaller neighbour opens a gap that tidying closes"
           (and (not (d:layout-gap-free-p (list left right)))
                (d:layout-gap-free-p (d:tidy-layout (list left right) :anchor left))
                (= 1152 (d:output-x right)))))
  ;; Three monitors in a row; the middle one is the only bridge.
  (let* ((a (laptop)) (b (dp)) (c (hdmi)) (row (list a b c)))
    (setf (d:output-x b) 2880 (d:output-x c) 5440 (d:output-primary-p a) t)
    (check "Three monitors in a row are gap-free" (d:layout-gap-free-p row))
    (setf (d:output-x b) 3100 (d:output-y b) 2500 (d:output-x c) 5000)
    (check "A scattered layout is detected" (not (d:layout-gap-free-p row)))
    (d:tidy-layout row)
    (check "Tidying leaves no gap and no overlap between three monitors"
           (and (d:layout-gap-free-p row) (null (d:layout-overlaps row))
                (zerop (reduce #'min row :key #'d:output-x))
                (zerop (reduce #'min row :key #'d:output-y))))
    (setf (d:output-enabled-p b) nil)
    (d:tidy-layout row)
    (check "Disabling the bridge closes up the rest and parks it below"
           (and (d:layout-gap-free-p row)
                (> (d:output-y b) (+ (d:output-y a) 1920))))))

(defun persistence-tests (path)
  (check "The default profile path is inside the hermetic HOME"
         (equal (namestring (merge-pathnames ".config/generix/displays.sexp" (user-homedir-pathname)))
                (namestring (let ((d:*displays-config-path* nil)) (d:displays-config-path)))))
  (check "A missing file means no profiles" (null (d:load-display-profiles path)))
  (let ((saved (list (laptop-profile) (desk-profile))))
    (d:save-display-profiles saved path)
    (let ((text (file-text path)))
      (check "The file is a versioned lower-case plist without reader dispatch"
             (and (search "(:schema :lilac-display-profiles" text) (search ":version 1" text)
                  (search ":transform :normal" text) (search ":enabled t :primary t" text)
                  (search ":mode (:width 2560 :height 1440 :refresh-mhz 143998)" text)
                  (not (find #\# text)))))
    (let ((loaded (let ((*read-eval* t)) (d:load-display-profiles path))))
      (check "Save and load round-trip every profile field"
             (and (= 2 (length loaded))
                  (every (lambda (a b)
                           (and (equal (d:profile-name a) (d:profile-name b))
                                (equal (d:profile-fingerprint-set a) (d:profile-fingerprint-set b))
                                (equal (d:profile-front-panel-output a)
                                       (d:profile-front-panel-output b))
                                (d:layout= (d:profile-outputs a) (d:profile-outputs b))
                                (every (lambda (x y)
                                         (and (equal (d:output-make x) (d:output-make y))
                                              (equal (d:output-model x) (d:output-model y))
                                              (equal (d:output-serial x) (d:output-serial y))
                                              (typep (d:output-scale y) 'single-float)))
                                       (d:profile-outputs a) (d:profile-outputs b))))
                         saved loaded)))
      (check "The Front Panel output of a loaded profile resolves to its monitor"
             (equal "DP-1" (d:output-name (d:profile-front-panel-display (second loaded)))))
      (d:save-display-profiles loaded path)
      (let ((first-text (file-text path)))
        (d:save-display-profiles (d:load-display-profiles path) path)
        (check "Rewriting a loaded file is byte-identical" (equal first-text (file-text path))))))
  ;; A hand-written file, with fields from a newer writer.
  (let ((fingerprint (d:output-edid-fingerprint (hdmi))))
    (write-text path (format nil ";; hand edited~%(:schema :lilac-display-profiles :version 1 :profiles
 ((:name \"Hand\" :fingerprint-set (~S) :seat \"seat0\"
   :outputs ((:name \"HDMI-A-1\" :edid-fingerprint ~S :mode (:width 1920 :height 1080)
              :scale 1.5 :transform :rotate-270 :vrr :adaptive :max-bpc 10)))))"
                             fingerprint fingerprint))
    (let* ((profile (first (d:load-display-profiles path)))
           (output (first (d:profile-outputs profile))))
      (check "A hand-written file loads with defaults for the fields it omits"
             (and (equal "Hand" (d:profile-name profile)) (d:output-primary-p output)
                  (d:output-enabled-p output) (= 60000 (d:output-refresh-mhz output))
                  (= 1.5 (d:output-scale output)) (eq :rotate-270 (d:output-transform output))
                  (equal '(720 1280) (multiple-value-list (d:output-logical-size output)))))
      (d:save-display-profiles (list profile) path)
      (let ((again (first (d:load-display-profiles path))))
        (check "Fields this version does not know survive a rewrite"
               (and (equal '(:seat "seat0") (d:profile-extra again))
                    (equal '(:vrr :adaptive :max-bpc 10)
                           (d:output-extra (first (d:profile-outputs again)))))))))
  (let ((good (file-text path)))
    (flet ((rejected-p (text)
             (write-text path text)
             (signals-p d:display-config-error (let ((*read-eval* t)) (d:load-display-profiles path))))
           (edited (old new) (let ((at (search old good)))
                               (assert at)
                               (concatenate 'string (subseq good 0 at) new
                                            (subseq good (+ at (length old)))))))
      (check "Read-time evaluation is refused and never runs"
             (and (rejected-p (edited ":version 1"
                                      ":version #.(setf generix.displays-tests::*pwned* 1)"))
                  (null *pwned*)))
      (check "Quote, backquote and bar syntax are refused"
             (and (rejected-p (edited ":version 1" ":version '1"))
                  (rejected-p (edited ":version 1" ":version `1"))
                  (rejected-p (edited "\"Hand\"" "|Hand|"))))
      (check "An unsupported schema version is refused"
             (rejected-p (edited ":version 1" ":version 2")))
      (check "Another schema is refused"
             (rejected-p (edited ":lilac-display-profiles" ":lilac-services")))
      (check "Trailing data is refused" (rejected-p (concatenate 'string good " (:more t)")))
      (check "A fingerprint set that does not match its outputs is refused"
             (rejected-p (edited ":fingerprint-set (" ":fingerprint-set (\"edid-0\" ")))
      (check "A profile that enables no output is refused"
             (rejected-p (edited ":enabled t" ":enabled nil")))
      (check "An unknown transform and an executable-looking field are refused"
             (and (rejected-p (edited ":rotate-270" ":sideways"))
                  (rejected-p (edited ":vrr :adaptive" ":vrr (run . program)"))))
      (check "An empty or truncated file is refused"
             (and (rejected-p "") (rejected-p (subseq good 0 (floor (length good) 2)))))))
  (delete-file path))

;;; ---------------------------------------------------------------------------
;;; Profile matching and the confirmation timer
;;; ---------------------------------------------------------------------------

(defun new-manager () (make-instance 'd:display-manager))
(defun live (manager) (d:profile-outputs (d:manager-layout manager)))
(defun copies (outputs) (mapcar #'d:copy-display-output outputs))
(defun logged (n key) (getf (nth n d:*display-apply-log*) key))

(defun matching-tests (path)
  (d:save-display-profiles (list (laptop-profile) (desk-profile)) path)
  (let ((m (new-manager)))
    (setf d:*display-apply-log* nil)
    (let ((d:*display-apply-fn* (lambda (&rest args) (declare (ignore args)) (error "Unsupported mode"))))
      (check "A rejected saved profile leaves the reported outputs usable"
             (and (null (d:update-connected-displays (list (laptop)) :manager m))
                  (null (d:manager-active-profile m)) (eq :failed (d:manager-last-event m))
                  (= 1 (length (live m))))))
    (let ((profile (d:update-connected-displays (list (laptop)) :manager m)))
      (check "The laptop panel alone selects the Laptop profile"
             (and profile (equal "Laptop" (d:profile-name profile))
                  (eq profile (d:manager-active-profile m))
                  (= 2.0 (d:output-scale (first (live m))))
                  (eq :profile (logged 0 :reason)))))
    ;; The dock reports its outputs in another order, on another connector and
    ;; with the compositor's default left-to-right placement.
    (let* ((first-reported (hdmi)) (second-reported (dp "DP-3")))
      (setf (d:output-x second-reported) 1920 (d:output-primary-p first-reported) t)
      (let ((profile (d:update-connected-displays (list first-reported second-reported) :manager m)))
        (check "Docking selects the Desk profile by EDID, whatever the connector is called"
               (and profile (equal "Desk" (d:profile-name profile))
                    (eq :idle (d:manager-state m))))
        (let ((left (named (live m) "DP-3")) (right (named (live m) "HDMI-A-1")))
          (check "The saved arrangement is applied to the connected monitors"
                 (and (zerop (d:output-x left)) (d:output-primary-p left)
                      (= 2560 (d:output-x right)) (not (d:output-primary-p right))
                      (eq left (d:profile-front-panel-display (d:manager-layout m)))
                      (d:layout-gap-free-p (live m))
                      (d:layout= (live m) (logged 0 :outputs)))))))
    (let ((profile (d:update-connected-displays (list (laptop)) :manager m)))
      (check "Undocking returns to the Laptop profile"
             (and profile (equal "Laptop" (d:profile-name profile)) (= 1 (length (live m))))))
    (check "An unknown set of monitors matches no profile and is adopted as reported"
           (and (null (d:update-connected-displays (list (laptop) (dp) (hdmi)) :manager m))
                (null (d:manager-active-profile m)) (= 3 (length (live m)))
                (= 1 (count-if #'d:output-primary-p (live m)))))
    ;; A monitor that lost the saved mode keeps a mode it does offer.
    (let ((old (dp)))
      (setf (d:output-available-modes old) (list (d:make-display-mode 1920 1080 60000 t))
            (d:output-width old) 1920 (d:output-height old) 1080 (d:output-refresh-mhz old) 60000)
      (d:update-connected-displays (list old (hdmi)) :manager m)
      (check "A saved mode the monitor no longer offers is not applied, and no gap is left"
             (and (= 1920 (d:output-width (named (live m) "DP-1")))
                  (= 1920 (d:output-x (named (live m) "HDMI-A-1")))
                  (d:layout-gap-free-p (live m)))))))

(defun rearranged (manager)
  "The live layout with the HDMI monitor moved to the left at 1.5x."
  (let* ((outputs (copies (live manager))) (right (named outputs "HDMI-A-1")))
    (setf (d:output-scale right) 1.5 (d:output-x right) 0
          (d:output-x (named outputs "DP-1")) 1280)
    outputs))

(defun timer-tests (path)
  (d:save-display-profiles (list (laptop-profile) (desk-profile)) path)
  (let* ((m (new-manager)) (file-before (file-text path)))
    (d:update-connected-displays (list (dp) (hdmi)) :manager m)
    (setf d:*display-apply-log* nil)
    (let ((before (copies (live m))) (wanted (rearranged m)))
      (check "Applying enters :pending-confirm with a 10 s deadline"
             (and (eq :pending-confirm (d:apply-display-layout wanted :manager m :now-ms 5000))
                  (eq :pending-confirm (d:manager-state m))
                  (= 15000 (d:manager-deadline-ms m))
                  (d:layout= wanted (live m))
                  (d:layout= before (d:profile-outputs (d:manager-snapshot m)))
                  (eq :apply (logged 0 :reason))))
      (check "The countdown reports the time left"
             (and (= 10000 (d:tick-display-confirm 5000 :manager m))
                  (= 1 (d:tick-display-confirm 14999 :manager m))
                  (eq :pending-confirm (d:manager-state m))))
      (check "At 10 s the tick restores the exact previous layout"
             (and (eq :expired (d:tick-display-confirm 15000 :manager m))
                  (eq :idle (d:manager-state m)) (null (d:manager-snapshot m))
                  (d:layout= before (live m))
                  (eq :revert (logged 0 :reason)) (d:layout= before (logged 0 :outputs))
                  (eq :expired (d:manager-last-event m))))
      (check "An expired layout is not saved and later ticks do nothing"
             (and (equal file-before (file-text path))
                  (null (d:tick-display-confirm 99000 :manager m))))
      ;; KEEP
      (d:apply-display-layout wanted :manager m :now-ms 20000)
      (d:tick-display-confirm 24000 :manager m)
      (let ((profile (d:keep-display-changes :manager m)))
        (check "KEEP commits the layout and ends the countdown"
               (and profile (eq :idle (d:manager-state m)) (d:layout= wanted (live m))
                    (null (d:tick-display-confirm 99000 :manager m))
                    (d:layout= wanted (live m))))
        (let ((saved (d:find-matching-profile (live m) (d:load-display-profiles path))))
          (check "KEEP writes the layout to displays.sexp under the profile's name"
                 (and saved (equal "Desk" (d:profile-name saved))
                      (d:layout= wanted (d:profile-outputs saved))
                      (= 2 (length (d:load-display-profiles path)))))))
      (check "KEEP and REVERT do nothing when no confirmation is pending"
             (and (null (d:keep-display-changes :manager m))
                  (null (d:revert-display-changes :manager m))))
      ;; Manual REVERT
      (d:apply-display-layout before :manager m :now-ms 30000)
      (let ((kept-file (file-text path)))
        (check "REVERT restores the kept layout at once and saves nothing"
               (and (eq :reverted (d:revert-display-changes :manager m))
                    (eq :idle (d:manager-state m)) (d:layout= wanted (live m))
                    (equal kept-file (file-text path)))))
      ;; A second apply during the countdown.
      (let ((third (copies before)))
        (setf (d:output-y (named third "HDMI-A-1")) 360)
        (d:apply-display-layout before :manager m :now-ms 40000)
        (d:apply-display-layout third :manager m :now-ms 44000)
        (check "Applying again restarts the countdown but keeps the confirmed layout to return to"
               (and (= 54000 (d:manager-deadline-ms m)) (d:layout= third (live m))
                    (= 4000 (d:tick-display-confirm 50000 :manager m))
                    (eq :expired (d:tick-display-confirm 54000 :manager m))
                    (d:layout= wanted (live m)))))
      ;; A backend that refuses the layout.
      (let* ((calls nil)
             (d:*display-apply-fn* (lambda (layout reason)
                                     (declare (ignore layout))
                                     (push reason calls)
                                     (when (eq reason :apply) (error "Mode rejected")))))
        (check "A refused layout is rolled back and reported"
               (and (signals-p d:display-apply-error
                      (d:apply-display-layout before :manager m :now-ms 60000))
                    (equal '(:revert :apply) calls) (eq :idle (d:manager-state m))
                    (d:layout= wanted (live m)))))
      (let ((d:*display-manager* m) (d:*display-clock-fn* (constantly 10000))
            (d:*display-probe-fn* (constantly nil)))
        (d:apply-display-layout before :manager m :now-ms 0)
        (let ((d:*display-apply-fn* (lambda (&rest args) (declare (ignore args)) (error "Rollback rejected"))))
          (d::poll-displays)
          (check "A rejected timed revert stays inside the poller and ends the countdown"
                 (and (eq :idle (d:manager-state m)) (eq :failed (d:manager-last-event m))))))
      (check "A layout with every output disabled is refused"
             (signals-p error
               (d:apply-display-layout
                (mapcar (lambda (o) (setf (d:output-enabled-p o) nil) o) (copies before))
                :manager m :now-ms 70000)))))
  ;; A file that cannot be read is set aside, not overwritten.
  (write-text path "(:schema :lilac-display-profiles :version 9 :profiles ())")
  (let ((m (new-manager)))
    (d:update-connected-displays (list (dp) (hdmi)) :manager m)
    (check "An unreadable profile file is reported and matches nothing"
           (and (d:manager-config-problem m) (null (d:manager-active-profile m))))
    (d:apply-display-layout (live m) :manager m :now-ms 0)
    (d:keep-display-changes :manager m)
    (check "KEEP sets the unreadable file aside before saving"
           (and (search ":version 9" (file-text (make-pathname :type "invalid" :defaults path)))
                (= 1 (length (d:load-display-profiles path)))))))

;;; ---------------------------------------------------------------------------
;;; The arranger on a headless wlroots session
;;; ---------------------------------------------------------------------------

(defun pump (s &optional (n 4)) (dotimes (i n) (session-step s :timeout-ms 8)))

(defun point-at (s win node local-x local-y)
  "Move the pointer to a point given relative to NODE."
  (let ((root (ui-app-root (native-window-app win))) (entry (window-entry win)))
    (hal-inject-pointer-motion
     (session-backend s)
     (float (+ (surface-entry-x entry) (generix.ui::root-origin-x root) (ui-x node) local-x) 1f0)
     (float (+ (surface-entry-y entry) (generix.ui::root-origin-y root) (ui-y node) local-y) 1f0))
    (pump s 2)))

(defun button (s state &optional (code 272))
  (hal-inject-pointer-button (session-backend s) code state 0)
  (pump s 2))

(defun click (s win app id)
  (let ((node (d:arranger-widget app id)))
    (assert (and node (ui-enabled-p node)) () "Widget ~S cannot be clicked" id)
    (pump s)
    (point-at s win node 6 8)
    (button s 1)
    (button s 0)
    (pump s)))

(defun output-centre (canvas output)
  (multiple-value-bind (left top right bottom) (d::canvas-output-box canvas output)
    (values (floor (+ left right) 2) (floor (+ top bottom) 2))))

(defun click-output (s win app output)
  (let ((canvas (d:arranger-widget app :canvas)))
    (pump s)
    (multiple-value-bind (x y) (output-centre canvas output)
      (point-at s win canvas x y)
      (button s 1)
      (button s 0)
      (pump s))))

(defun drag-output (s win app output dx dy &key during (grab 1/2))
  "Drag OUTPUT by DX, DY layout pixels with the real pointer, in eight steps.
GRAB is how far across the monitor the pointer takes hold of it."
  (let ((canvas (d:arranger-widget app :canvas)))
    (pump s)
    (multiple-value-bind (left top right bottom) (d::canvas-output-box canvas output)
      (let* ((x (+ left (round (* grab (- right left))))) (y (floor (+ top bottom) 2))
             (ex (+ x (round (* (d::view-scale canvas) dx))))
             (ey (+ y (round (* (d::view-scale canvas) dy)))))
        (point-at s win canvas x y)
        (button s 1)
        (loop for i from 1 to 8
              do (point-at s win canvas (+ x (round (* i (- ex x)) 8)) (+ y (round (* i (- ey y)) 8))))
        (when during (funcall during))
        (button s 0)
        (pump s)))))

(defun text-of (app id) (ui-label-text (d:arranger-widget app id)))
(defun enabled-p (app id) (ui-enabled-p (d:arranger-widget app id)))
(defun latched-p (app id) (slot-value (d:arranger-widget app id) 'generix.ui::latched))
(defun banner-shown-p (app) (ui-visible-p (d:arranger-widget app :confirm-banner)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.025))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    ;; Python only encodes the RGBA readback from wlroots as a PNG.
    (uiop:with-temporary-file (:pathname raw :stream out :directory (truename "build/")
                               :element-type '(unsigned-byte 8))
      (write-sequence rgba out) (finish-output out)
      (uiop:run-program
       (list "python3" "-c"
             "import sys,struct,zlib
from pathlib import Path
w,h=map(int,sys.argv[1:3])
raw=Path(sys.argv[3]).read_bytes()
def chunk(tag,data):
 return struct.pack('>I',len(data))+tag+data+struct.pack('>I',zlib.crc32(tag+data))
rows=b''.join(bytes(1)+raw[i:i+4*w] for i in range(0,len(raw),4*w))
Path(sys.argv[4]).write_bytes(bytes.fromhex('89504e470d0a1a0a')+chunk(b'IHDR',struct.pack('>IIBBBBB',w,h,8,6,0,0,0))+chunk(b'IDAT',zlib.compress(rows))+chunk(b'IEND',b''))"
             (write-to-string w) (write-to-string h) (namestring raw) path))
      (let ((colours (make-hash-table)))
        (loop for i from 0 below (* w h) by 53
              do (setf (gethash (logior (ash (aref rgba (* 4 i)) 16) (ash (aref rgba (+ 1 (* 4 i))) 8)
                                        (aref rgba (+ 2 (* 4 i))))
                                colours)
                       t))
        (check (format nil "Captured ~A (~D sampled colours)" path (hash-table-count colours))
               (and (probe-file path) (> (hash-table-count colours) 12)))))))

(defun arrange-tests (s win app m)
  (let* ((canvas (d:arranger-widget app :canvas))
         (left (named (d:arranger-draft app) "DP-1"))
         (right (named (d:arranger-draft app) "HDMI-A-1")))
    (check "The arranger opens on the live layout with the primary selected"
           (and (typep canvas 'd:ui-display-canvas) (eq left (d:arranger-selected app))
                (not (d:arranger-dirty-p app)) (not (banner-shown-p app))
                (equal "DP-1 2560x1440@144Hz [PRIMARY]" (text-of app :selected))
                (equal "Profile Desk" (text-of app :status))))
    (check "Touching monitors are drawn sharing one pixel column"
           (= (nth-value 2 (d::canvas-output-box canvas left))
              (nth-value 0 (d::canvas-output-box canvas right))))
    (click-output s win app right)
    (check "A click selects the monitor under the pointer without moving it"
           (and (eq right (d:arranger-selected app)) (not (d:arranger-dirty-p app))
                (equal "HDMI-A-1 1920x1080@60Hz" (text-of app :selected))
                (equal (d:output-edid-fingerprint right) (text-of app :fingerprint))))
    ;; Right of DP-1 to its left, released 40 px short and 150 px low.
    (drag-output s win app right (+ -4480 40) 150
                 :grab 4/5
                 :during (lambda ()
                           (check "The drag owns the pointer through real capture"
                                  (and (eq canvas (generix.session::capture-target s))
                                       (eq right (d::canvas-drag canvas))))
                           (check "During the drag the edge is already snapped flush"
                                  (= (+ (d:output-x right) 1920) (d:output-x left)))))
    (check "Released near the left edge, the monitor snaps flush with no gap or overlap"
           (and (null (generix.session::capture-target s))
                (zerop (d:output-x right)) (= 1920 (d:output-x left))
                (< 100 (d:output-y right) 200) (zerop (d:output-y left))
                (d:layout-gap-free-p (d:arranger-draft app)) (null (d:layout-overlaps (d:arranger-draft app)))
                (= 1080 (d:shared-edge left right))))
    (check "The edit stays in the draft until APPLY"
           (and (d:arranger-dirty-p app) (equal "Unapplied changes" (text-of app :status))
                (= 2560 (d:output-x (named (live m) "HDMI-A-1")))))
    (drag-output s win app right 0 (- 20 (d:output-y right)))
    (check "Released 20 px from level, the top corners snap together"
           (and (zerop (d:output-y right)) (zerop (d:output-y left))
                (zerop (d:output-x right)) (= 1920 (d:output-x left))
                (d:layout-gap-free-p (d:arranger-draft app))))
    (drag-output s win app right 2100 200)
    (check "Dropped on top of the other monitor, it lands on a free edge"
           (and (null (d:layout-overlaps (d:arranger-draft app)))
                (d:layout-gap-free-p (d:arranger-draft app))
                (= 1440 (d:output-y right))))
    (drag-output s win app right 3000 900)
    (check "Dropped far away, it is pulled back to share an edge"
           (and (d:layout-gap-free-p (d:arranger-draft app))
                (>= (d:shared-edge left right) 64)))
    (drag-output s win app left 5 4)
    (check "A press that barely moves is a click, not a drag"
           (and (eq left (d:arranger-selected app)) (zerop (d:output-x left))
                (zerop (d:output-y left))))
    (click s win app :reset)
    (check "RESET discards the draft"
           (and (not (d:arranger-dirty-p app))
                (= 2560 (d:output-x (named (d:arranger-draft app) "HDMI-A-1")))))))

(defun inspector-tests (s win app m)
  (let ((left (named (d:arranger-draft app) "DP-1"))
        (right (named (d:arranger-draft app) "HDMI-A-1")))
    (click-output s win app left)
    (click s win app :mode)
    (check "Resolution cycles to the next mode and the neighbour closes up"
           (and (equal "DP-1 1920x1080@60Hz [PRIMARY]" (text-of app :selected))
                (equal "Resolution   1920x1080" (text-of app :mode))
                (= 1920 (d:output-x right)) (d:layout-gap-free-p (d:arranger-draft app))
                (= 2560 (d:output-width (named (live m) "DP-1")))))
    (check "A resolution with one refresh rate has nothing to cycle" (not (enabled-p app :refresh)))
    (click s win app :mode)
    (check "Resolution cycles back to the preferred 144 Hz mode"
           (and (equal "DP-1 2560x1440@144Hz [PRIMARY]" (text-of app :selected))
                (= 2560 (d:output-x right))))
    (click s win app :refresh)
    (check "Refresh cycles 144 Hz to 60 Hz at the same resolution"
           (and (equal "DP-1 2560x1440@60Hz [PRIMARY]" (text-of app :selected))
                (equal "Refresh   60 Hz" (text-of app :refresh))
                (= 59951 (d:output-refresh-mhz left))))
    (click s win app :refresh)
    (check "Refresh cycles back to 144 Hz" (= 143998 (d:output-refresh-mhz left)))
    (check "Scale offers 1.0, 1.25, 1.5 and 2.0 with the current one latched"
           (and (equal '("1.0" "1.25" "1.5" "2.0")
                       (loop for scale in '(1.0 1.25 1.5 2.0) collect (text-of app (list :scale scale))))
                (latched-p app '(:scale 1.0)) (not (latched-p app '(:scale 1.25)))))
    (click s win app '(:scale 1.25))
    (check "Scale 1.25 shrinks the logical size and keeps the layout gap-free"
           (and (= 1.25 (d:output-scale left)) (latched-p app '(:scale 1.25))
                (not (latched-p app '(:scale 1.0)))
                (equal '(2048 1152) (multiple-value-list (d:output-logical-size left)))
                (= 2048 (d:output-x right)) (d:layout-gap-free-p (d:arranger-draft app))))
    (click s win app '(:scale 2.0))
    (click s win app '(:scale 1.5))
    (click s win app '(:scale 1.0))
    (check "Every scale button applies its value"
           (and (= 1.0 (d:output-scale left)) (= 2560 (d:output-x right))))
    (click s win app '(:transform :rotate-90))
    (check "Transform 90 turns the monitor to portrait"
           (and (eq :rotate-90 (d:output-transform left)) (latched-p app '(:transform :rotate-90))
                (equal '(1440 2560) (multiple-value-list (d:output-logical-size left)))
                (= 1440 (d:output-x right)) (d:layout-gap-free-p (d:arranger-draft app))))
    (click s win app '(:transform :rotate-180))
    (click s win app '(:transform :rotate-270))
    (check "Transform 180 and 270 apply"
           (and (eq :rotate-270 (d:output-transform left)) (= 1440 (d:output-x right))))
    (click s win app '(:transform :normal))
    (check "Transform Normal restores landscape"
           (and (eq :normal (d:output-transform left)) (= 2560 (d:output-x right))
                (not (d:arranger-dirty-p app))))
    ;; Front Panel, primary and enable
    (check "The primary monitor already has SET PRIMARY and FRONT PANEL HERE greyed out"
           (and (not (enabled-p app :primary)) (not (enabled-p app :front-panel))))
    (click-output s win app right)
    (click s win app :front-panel)
    (check "FRONT PANEL HERE moves the panel to the selected monitor"
           (and (equal (d:output-edid-fingerprint right) (d:arranger-front-panel app))
                (eq right (d::front-panel-host app)) (not (enabled-p app :front-panel))
                (d:output-primary-p left)))
    (click s win app :primary)
    (check "SET PRIMARY moves the primary flag"
           (and (d:output-primary-p right) (not (d:output-primary-p left))
                (equal "HDMI-A-1 1920x1080@60Hz [PRIMARY]" (text-of app :selected))
                (not (enabled-p app :primary))))
    (click-output s win app left)
    (check "The other monitor offers DISABLE" (equal "DISABLE" (text-of app :enable)))
    (click s win app :enable)
    (check "DISABLE turns the monitor off and parks it out of the layout"
           (and (not (d:output-enabled-p left)) (equal "ENABLE" (text-of app :enable))
                (equal "DP-1 2560x1440@144Hz [OFF]" (text-of app :selected))
                (zerop (d:output-x right)) (> (d:output-y left) 1080)
                (not (enabled-p app :mode)) (not (enabled-p app :primary))))
    (click-output s win app right)
    (check "The last enabled monitor cannot be disabled" (not (enabled-p app :enable)))
    (click-output s win app left)
    (click s win app :enable)
    (check "ENABLE brings the monitor back beside the other with no gap"
           (and (d:output-enabled-p left) (equal "DISABLE" (text-of app :enable))
                (d:layout-gap-free-p (d:arranger-draft app)) (d:output-primary-p right)))
    (click s win app :reset)
    (check "RESET returns the primary and the Front Panel to the live layout"
           (and (not (d:arranger-dirty-p app))
                (d:output-primary-p (named (d:arranger-draft app) "DP-1"))))))

(defun confirm-tests (s win app m path)
  (let* ((before (copies (live m))) (file-before (file-text path))
         (right (named (d:arranger-draft app) "HDMI-A-1")))
    (setf d:*display-apply-log* nil)
    (click-output s win app right)
    (click s win app '(:scale 1.5))
    (drag-output s win app right (+ -3840 30) 10 :grab 4/5)
    (let ((wanted (copies (d:arranger-draft app))))
      (check "The draft now differs from the live layout"
             (and (d:arranger-dirty-p app) (zerop (d:output-x right))
                  (= 1280 (d:output-x (named (d:arranger-draft app) "DP-1")))))
      (click s win app :apply)
      (check "APPLY applies the draft and shows the confirmation banner"
             (and (eq :pending-confirm (d:manager-state m)) (d:layout= wanted (live m))
                  (banner-shown-p app) (eq :apply (logged 0 :reason))
                  (= (+ *now* 10000) (d:manager-deadline-ms m))
                  (search "Reverting in 10 s" (text-of app :countdown))
                  (not (enabled-p app :apply)) (not (enabled-p app :save))
                  (enabled-p app :keep) (enabled-p app :revert)))
      (incf *now* 3200)
      (pump s)
      (check "The banner counts down live from the session loop"
             (and (search "Reverting in 7 s" (text-of app :countdown))
                  (eq :pending-confirm (d:manager-state m))))
      (incf *now* 6799)
      (pump s)
      (check "One millisecond before the deadline the layout is still applied"
             (and (eq :pending-confirm (d:manager-state m)) (d:layout= wanted (live m))
                  (search "Reverting in 1 s" (text-of app :countdown))))
      (incf *now* 1)
      (pump s)
      (check "When 10 s expire the session reverts to the exact previous layout by itself"
             (and (eq :idle (d:manager-state m)) (d:layout= before (live m))
                  (eq :revert (logged 0 :reason)) (d:layout= before (logged 0 :outputs))
                  (not (banner-shown-p app)) (not (d:arranger-dirty-p app))
                  (d:layout= before (d:arranger-draft app))
                  (search "previous layout is back" (text-of app :status))
                  (enabled-p app :apply) (equal file-before (file-text path))))
      ;; KEEP
      (let ((right (named (d:arranger-draft app) "HDMI-A-1")))
        (click-output s win app right)
        (click s win app '(:scale 1.5))
        (drag-output s win app right (+ -3840 30) 10 :grab 4/5)
        (click s win app :front-panel))
      (let ((wanted (copies (d:arranger-draft app))) (panel (d:arranger-front-panel app)))
        (click s win app :apply)
        (incf *now* 4000)
        (pump s)
        (click s win app :keep)
        (check "KEEP CHANGES commits the layout and hides the banner"
               (and (eq :idle (d:manager-state m)) (d:layout= wanted (live m))
                    (not (banner-shown-p app)) (not (d:arranger-dirty-p app))
                    (equal "Layout kept and saved as Desk" (text-of app :status))))
        (incf *now* 60000)
        (pump s)
        (check "A kept layout survives the old deadline" (d:layout= wanted (live m)))
        (let ((saved (d:find-matching-profile (live m) (d:load-display-profiles path))))
          (check "KEEP CHANGES persists the layout and the Front Panel output to displays.sexp"
                 (and saved (equal "Desk" (d:profile-name saved))
                      (d:layout= wanted (d:profile-outputs saved))
                      (equal panel (d:profile-front-panel-output saved))
                      (equal "HDMI-A-1" (d:output-name (d:profile-front-panel-display saved)))
                      (not (equal file-before (file-text path))))))
        ;; REVERT NOW
        (let ((kept-file (file-text path)))
          (click-output s win app (named (d:arranger-draft app) "DP-1"))
          (click s win app '(:transform :rotate-90))
          (click s win app :apply)
          (check "A second apply is pending" (and (banner-shown-p app)
                                                  (not (d:layout= wanted (live m)))))
          (click s win app :revert)
          (check "REVERT NOW restores the kept layout immediately"
                 (and (eq :idle (d:manager-state m)) (d:layout= wanted (live m))
                      (not (banner-shown-p app)) (d:layout= wanted (d:arranger-draft app))
                      (equal "Reverted to the previous layout" (text-of app :status))
                      (equal kept-file (file-text path))))
          ;; SAVE PROFILE
          (click-output s win app (named (d:arranger-draft app) "DP-1"))
          (click s win app '(:scale 1.25))
          (click s win app :save)
          (check "SAVE PROFILE stores the draft without applying it"
                 (and (d:layout= wanted (live m)) (d:arranger-dirty-p app)
                      (search "not applied yet" (text-of app :status))
                      (= 1.25 (d:output-scale
                               (named (d:profile-outputs
                                       (d:find-matching-profile (live m)
                                         (d:load-display-profiles (d::display-drafts-path))))
                                      "DP-1")))))
          (let ((other (new-manager)))
            (d:update-connected-displays (list (dp) (hdmi)) :manager other)
            (check "Reconnect only restores the last confirmed layout"
                   (and (equal kept-file (file-text path)) (d:layout= wanted (live other)))))
          (click s win app :reset))))))

(defun idle-test (s root)
  (generix.notifications:dismiss-notification :all)
  ;; The quota poller rereads its snapshot every 5 s; keep it out of the sample.
  (setf generix.ai-quota::*next-check* most-positive-fixnum)
  (sb-ext:gc :full t)
  (pump s 12)
  (dotimes (i 80) (session-step s :timeout-ms 0))
  (let ((paints (ui-paint-count root)) (layouts (ui-layout-count root))
        (start (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((bytes (- (sb-ext:get-bytes-consed) start)))
      (check (format nil "4096 idle frames with the arranger open allocated ~D B" bytes)
             (zerop bytes)))
    (check "Idle frames neither repaint nor lay out the arranger"
           (and (= paints (ui-paint-count root)) (= layouts (ui-layout-count root))))))

(defun demo-capture (s win app m)
  ;; Hot-plug the laptop panel while the arranger is open, then show a pending layout.
  (let ((main (dp)) (side (hdmi)) (panel (laptop)))
    (setf (d:output-primary-p main) t (d:output-x side) 2560
          (d:output-scale panel) 2.0 (d:output-x panel) 560 (d:output-y panel) 1440)
    (d:update-connected-displays (list main side panel) :manager m))
  (pump s)
  (check "A hot-plugged monitor appears in the open arranger"
         (and (= 3 (length (d:arranger-draft app))) (null (d:manager-active-profile m))
              (equal "No saved profile for these monitors" (text-of app :status))))
  (let ((draft (d:arranger-draft app)))
    (d:arranger-select app "HDMI-A-1")
    (d:set-output-transform app :rotate-90)
    (click-output s win app (named draft "eDP-1"))
    (click s win app :front-panel)
    (drag-output s win app (named draft "eDP-1") -400 30)
    (click-output s win app (named draft "DP-1"))
    (click s win app :apply)
    (incf *now* 2400)
    (pump s)
    (check "The demo layout of three monitors is gap-free and awaiting confirmation"
           (and (d:layout-gap-free-p draft) (eq :pending-confirm (d:manager-state m))
                (= 1440 (d:output-y (named draft "eDP-1")))
                (search "Reverting in 8 s" (text-of app :countdown))))
    (capture s "build/display-arranger-demo.png")
    (click s win app :revert)
    (check "The demo layout is reverted" (eq :idle (d:manager-state m)))))

(defun rearranged-three (manager)
  (let ((outputs (copies (live manager))))
    (setf (d:output-scale (named outputs "DP-1")) 1.5)
    (d:tidy-layout outputs)))

(defun desktop-tests (s path)
  (d:save-display-profiles (list (laptop-profile) (desk-profile)) path)
  (setf d:*display-manager* (new-manager)
        d:*display-apply-fn* 'd:apply-layout-in-memory
        d:*display-probe-fn* (constantly nil)
        d:*display-clock-fn* (lambda () *now*))
  (d:update-connected-displays (list (dp) (hdmi)))
  (let* ((m d:*display-manager*)
         (win (invoke-command 'd:open-display-arranger nil))
         (app (native-window-app win)))
    (pump s 8)
    (check "open-display-arranger opens the retained arranger"
           (and (typep app 'd:display-arranger-app) (eq m (d:arranger-manager app))
                (find-application 'd:display-arranger)))
    (arrange-tests s win app m)
    (inspector-tests s win app m)
    (confirm-tests s win app m path)
    (idle-test s (ui-app-root app))
    (demo-capture s win app m)
    (invoke-command 'close-window (window-entry win))
    (pump s)
    (check "Closing the window detaches the arranger" (null d::*arranger-windows*))
    ;; The countdown does not need the window.
    (d:apply-display-layout (rearranged-three m))
    (incf *now* 10000)
    (pump s)
    (check "With the arranger closed, an unconfirmed layout still reverts after 10 s"
           (and (eq :idle (d:manager-state m)) (eq :expired (d:manager-last-event m))))))

(ensure-directories-exist "build/")
(let* ((dir (uiop:ensure-directory-pathname
             (sb-posix:mkdtemp (namestring (merge-pathnames "run-XXXXXX" (user-homedir-pathname))))))
       (path (merge-pathnames "displays.sexp" dir))
       (d:*displays-config-path* path))
  (unwind-protect
       (progn
         (fingerprint-tests)
         (label-tests)
         (geometry-tests)
         (persistence-tests path)
         (matching-tests path)
         (timer-tests path)
         (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
           (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
         (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil
                                          :headless-p t :width 1400 :height 800
                                          :launch-listener-p nil :launch-inspector-p nil)))
           (unwind-protect (desktop-tests s path) (destroy-desktop-session s))))
    (uiop:delete-directory-tree dir :validate t)))
(format t "~&Display Arranger checks passed.~%")
