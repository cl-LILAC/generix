(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/garden")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.garden-tests
  (:use #:cl #:generix.test-helpers #:generix.ui #:generix.theme #:generix.windows
        #:generix.protocol #:generix.session #:generix.tier1 #:generix.games)
  (:local-nicknames (#:g #:generix.garden)))
(in-package #:generix.garden-tests)

(defun pump (s &optional (n 6)) (dotimes (i n) (session-step s :timeout-ms 0)))
(defun idle (s root)
  (generix.notifications:dismiss-notification :all)
  (pump s 64)
  (sb-ext:gc :full t)
  (pump s 4096)
  (let* ((frame (engine-frame-count (session-engine s))) (before (settled-heap-bytes)))
    (pump s 4096)
    (let ((bytes (- (settled-heap-bytes) before)))
      (run-check (format nil "4096 idle steps, ~D B" bytes)
        (and (zerop bytes) (= frame (engine-frame-count (session-engine s)))))))
  (let ((c (generix.canvas:make-rgba-canvas (ui-w root) (ui-h root))))
    (unwind-protect
         (progn
           (dotimes (i 8) (ui-render root c (active-theme) root))
           (let ((before (settled-heap-bytes)))
             (dotimes (i 48) (ui-render root c (active-theme) root))
             (let ((bytes (- (settled-heap-bytes) before)))
               (run-check (format nil "48 renders, ~D B" bytes) (zerop bytes)))))
      (generix.canvas:destroy-rgba-canvas c))))

(defun click (root text)
  (labels ((find-button (node)
             (cond ((typep node 'ui-button) (and (equal (ui-label-text node) text) node))
                   ((typep node 'ui-container)
                    (some #'find-button (ui-children node))))))
    (let* ((btn (find-button root))
           (x (+ (ui-x btn) (floor (ui-w btn) 2)))
           (y (+ (ui-y btn) (floor (ui-h btn) 2))))
      (assert (eq btn (ui-hit-test root x y)))
      (ui-handle-pointer btn :press x y 272 0)
      (ui-handle-pointer btn :release x y 272 0))))

(defun test-growth ()
  (let* ((s (g:sapling 0)) (uncut (g:grow-to s 86400))
         (cut (g:prune s 10)) (later (g:grow-to cut 86400)))
    (run-check "Self-check passes" (getf (g:garden-package-self-check) :ok))
    (run-check "Each proposed cut removes exactly one subtree"
      (loop for branch in (remove-if-not #'g::prunable-p (g::shoots (g:maple-root s)))
            always (= 19 (+ (length (g::shoots branch))
                            (length (g::shoots (g:maple-root (g:prune s (g::shoot-id branch)))))))))
    (run-check "The stock cannot be cut"
      (handler-case (not (g:prune s 2)) (error () t)))
    (run-check "The upper shoot casts real shade. Cutting it releases the lower bud."
      (flet ((lower (tree) (g::find-shoot (g:maple-root tree) 16)))
        (and (not (g::sunlit-p (lower s) (g::shoots (g:maple-root s))))
             (g::sunlit-p (lower cut) (g::shoots (g:maple-root cut)))
             (> (length (g::shoots (lower later))) (length (g::shoots (lower uncut)))))))
    (run-check "A day in one visit matches a sequence of visits"
      (equalp later (loop with a = cut for now from 600 to 86400 by 600
                          do (setf a (g:grow-to a now)) finally (return a))))
    (run-check "Clock rollback does not grow a second tree" (eq later (g:grow-to later 1)))
    (run-check "Winter dormancy"
      (equalp (g:maple-root later) (g:maple-root (g:grow-to cut 64800))))
    (let ((old (g:grow-to s (* 365 86400))))
      (run-check "A year away needs no missed frames and has bounded wood"
        (and (= 8760 (g::tree-hour old))
             (<= (length (g::shoots (g:maple-root old))) g::+capacity+))))
    (run-check "Snip and wind are distinct, bounded stereo gestures"
      (let ((cut (g::rustle t 1 nil)) (wind (g::rustle nil 1 nil)))
        (and (< (length cut) (length wind))
             (some #'plusp cut) (some #'plusp wind)
             (not (equalp (g::rustle nil 1 nil t) wind))
             (loop for i from 0 below (length wind) by 4 thereis (/= (aref wind i) (aref wind (+ i 2)))))))))

(defun test-life (dir)
  (let* ((s (g:sapling 0)) (path (merge-pathnames "old.bin" dir))
         (adult (g:grow-to s (* 11 3600))) (old (g:grow-to s (* 20 86400)))
         (root (g:maple-root old)) (fit (g::fit-tree root)) (tips (g::shoots root)))
    (run-check "New wood grows up and out, including beyond the original print"
      (let ((up t))
        (g::walk-tree root
          (lambda (limb parent)
            (when (and (> (g::shoot-id limb) 100)
                       (>= (g::shoot-y limb) (g::shoot-y parent)))
              (setf up nil))))
        (and up (some #'minusp (mapcar #'g::shoot-y tips))
             (some (lambda (s) (not (<= 0 (g::shoot-x s) 1000))) tips)
             (> (count-if-not #'g::shoot-children tips) 30))))
    (run-check "Fitted view includes the whole crown and the pot"
      (loop for s in (cons nil tips) for p = (g::project fit (g::point s))
            always (and (< 0 (realpart p) 1000) (< 0 (imagpart p) 1000)
                        (< (abs (- (g::unproject fit p) (g::point s))) .001))))
    (run-check "A silk moth leaves evidence on its original branch"
      (equal '(:eggs :caterpillar :cocoon :moth :empty-cocoon)
             (loop for hour in '(1 4 8 11 16) for tree = (g:grow-to s (* 3600 hour))
                   for limb = (g::find-shoot (g:maple-root tree) 16)
                   collect (second (second (third (g:branch-life tree limb)))))))
    (run-check "Cutting the host relocates the moth without resetting its life"
      (let ((cut (g:prune adult 15)))
        (and (g::host-shoot cut) (/= 16 (g::tree-host cut)) (= 16 (g::tree-host adult))
             (eq :moth (g::moth-stage cut)))))
    (run-check "Moss spreads after showers. Rain leaves dew and the web holds it."
      (let ((rain (g:grow-to s (* 16 3600))))
        (and (g::shower-p rain 16) (< .7 (g::humidity rain 17) 1.0)
             (find :web (g::residents rain) :key #'third)
             (< 0 (g::tree-moss rain) (g::tree-moss old) 101))))
    (run-check "Skipping successive springs preserves both the habitat and growth"
      (equalp (g:grow-to s (* 83 3600))
              (loop with now = s for h from 1 to 83
                    do (setf now (g:grow-to now (* 3600 h))) finally (return now))))
    (g::save-maple path old 3 t nil '(.4 .3 .2 .1))
    (run-check "Signed coordinates, host, moss and settings survive a save"
      (equalp (list old 3 t nil '(.4 .3 .2 .1)) (multiple-value-list (g::read-maple path))))
    ;; A V1 maple pruned back to its stock, with no branch 16 left.
    (with-open-file (stream path :element-type '(unsigned-byte 8) :direction :output
                                 :if-exists :supersede)
      (write-sequence #(65 82 67 1  0 0 0 0 0 0 0 0  0 0 0 0  4 0 0 0  1 3
                         1 0 0 0 115 1 30 2 101 12 1
                         2 0 0 0 186 1 192 1 137 8 0) stream))
    (multiple-value-bind (tree paint sound motion) (g::read-maple path)
      (run-check "Original saves keep their branches and get a valid resident"
        (and (g::host-shoot tree) (= 4 (g::tree-cuts tree)) sound motion (= paint 1)
             (= #c(371 542) (g::point (g:maple-root tree))) (= (g::tree-moss tree) 0))))))

(defun point-at (v phase button)
  (ui-handle-pointer v phase (+ (ui-x v) (g::inset-x v) (round (* .51 (g::side v))))
                     (+ (ui-y v) (g::inset-y v) (round (* .435 (g::side v)))) button 0))

(defun contents (path)
  (with-open-file (f path :element-type '(unsigned-byte 8))
    (let ((bytes (g::octets (file-length f))))
      (read-sequence bytes f) bytes)))

(defun test-camera (win engine v original path bytes)
  (let* ((r (g::studio v)) (x (+ (ui-x v) (g::inset-x v)))
         (y (+ (ui-y v) (g::inset-y v)))
         (px (+ x (round (* .51 (g::side v))))) (py (+ y (round (* .435 (g::side v))))))
    (point-at v :motion 0)
    (ui-handle-scroll v 0 -1 -1)
    (run-check "Wheel zoom keeps the branch under the pointer"
      (and (> (g::lens-scale (g::camera r)) 1) (eql 10 (g::pick v px py))))
    (point-at v :press 272)
    (ui-handle-pointer v :motion (+ px 75) (+ py 54) 272 0)
    (ui-handle-pointer v :release (+ px 75) (+ py 54) 272 0)
    (run-check "Dragging moves hit testing and releases the tentative selection"
      (and (null (g::selected v)) (eql 10 (g::pick v (+ px 75) (+ py 54)))))
    (window-handle-key win engine 33 #x66 0 1)
    (run-check "F returns to the fitted view" (null (g::studio-camera r)))
    (ui-handle-scroll v 0 1 1)
    (let ((pot-x (+ x (round (* .5 (g::side v))))) (pot-y (+ y (round (* .807 (g::side v))))))
      (dotimes (i 2)
        (ui-handle-pointer v :press pot-x pot-y 272 0)
        (ui-handle-pointer v :release pot-x pot-y 272 0)))
    (run-check "Double-clicking the pot fits the tree" (null (g::studio-camera r)))
    (point-at v :motion 0)
    (window-handle-key win engine 105 #xff51 0 1)
    (run-check "Left from today shows the last hour in a quiet preview"
      (and (not (g::animating v)) (= 23 (g::tree-hour (g::forecast-tree (g::future v))))))
    (run-check "Resting the pointer on a creature never implies pruning in the hour preview"
      (and (g::hover v) (null (g::forecast-id (g::future v)))))
    (window-handle-key win engine 106 #xff53 0 1)
    (run-check "The hour preview shares the growth model"
      (equalp (g:grow-to original (+ (g::tree-planted original) 86400))
              (g::forecast-tree (g::future v))))
    (window-handle-key win engine 1 #xff1b 0 1)
    (ui-handle-pointer v :motion (+ x 10) (+ y 10) 0 0)
    (run-check "Exploration leaves the living maple and its file untouched"
      (and (null (g::future v)) (eq original (g::living v)) (equalp bytes (contents path))))))

(defun desktop (dir)
  (let* ((generix.front-panel:*front-panel-async-probes-p* nil)
         (g::*save-directory* dir)
         (time 4000000000) (g::*clock* (lambda () time))
         (s (make-workspace-session :headless-p t :nested-p nil :width 924 :height 866
                                    :launch-inspector-p nil :launch-listener-p nil)))
    (unwind-protect
         (let* ((win (invoke-command 'g:open-garden nil))
                (app (native-window-app win)) (root (ui-app-root app)) (v (g::view app))
                (original (g::living v)) (path (g::save-path v))
                (bytes (contents path))
                (engine (session-engine s))
                (expected nil))
           (switch-theme :litho-stone)
           (pump s)
           (run-check "Single living window" (eq win (invoke-command 'g:open-garden nil)))
           (run-check "All three GLisp passes drew the sapling"
             (or (not (glisp.egl:egl-gles3-p)) (not (g::studio-issue (g::studio v)))))
           (capture-session-png s "build/garden.png")
           (g::quiet v)
           (idle s root)
           (test-camera win engine v original path bytes)
           (window-handle-key win engine 57 32 0 1)
           (let ((f (g::future v)))
             (g::forecast-frame v (+ (g::forecast-start f) (* 6 internal-time-units-per-second)))
             (run-check "Space in clear sky previews the uncut tree"
               (equalp (g::forecast-tree f) (g:grow-to original (+ time 86400)))))
           (window-handle-key win engine 57 32 0 0)
           (point-at v :motion 0)
           (run-check "Hover locates the upper fork" (eql 10 (g::hover v)))
           (window-handle-key win engine 57 32 0 1)
           (let ((f (g::future v)))
             (loop for i from 1 to 12 do
               (g::forecast-frame v (+ (g::forecast-start f)
                                       (round (* i internal-time-units-per-second) 4))))
             (setf (g::next-frame v) most-positive-fixnum)
             (pump s) (capture-session-png s "build/garden-autumn.png")
             (g::forecast-frame v (+ (g::forecast-start f) (* 5 internal-time-units-per-second)))
             (pump s) (capture-session-png s "build/garden-winter.png")
             (g::forecast-frame v (+ (g::forecast-start f) (* 6 internal-time-units-per-second)))
             (setf expected (g::forecast-tree f))
             (g::make-cut v)
             (run-check "The proposed cut affects just the future"
               (and (null (g::find-shoot (g:maple-root expected) 10))
                    (eq original (g::living v)) (not (ui-enabled-p (g::cut-button v))))))
           (window-handle-key win engine 57 32 0 0)
           (run-check "Release restores the original, including the save and the clock"
             (and (eq original (g::living v)) (not (g::future v))
                  (equalp bytes (contents path))))
           (point-at v :press 273) (pump s)
           (capture-session-png s "build/garden-fork.png")
           (click root "Close")
           (point-at v :press 272) (point-at v :press 272)
           (pump s)
           (run-check "Selection alone never prunes" (and (= 10 (g::selected v)) (eq original (g::living v))))
           (capture-session-png s "build/garden-select.png")
           (click root "Prune") (pump s)
           (run-check "Explicit cut saves immediately"
             (and (equalp (g:prune original 10) (g::read-maple path))
                  (ui-enabled-p (g::sound-button v))))
           (when (not (g::studio-issue (g::studio v)))
             (g::tick v (+ (g::gust v) internal-time-units-per-second))
             (pump s)
             (capture-session-png s "build/garden-fall.png")
             (run-check "The gust ends and releases the high-rate hook"
               (progn (g::tick v (+ (g::gust v) (* 11 internal-time-units-per-second)))
                      (not (g::active-garden s)))))
           (click root "Light") (pump s) (click root "Moon gate") (pump s)
           (capture-session-png s "build/garden-night.png")
           (click root "Light") (pump s) (click root "Mix") (pump s)
           (let ((slider (ui-widget app :moon)))
             (ui-handle-key slider 0 #xff51 0 1)
             (pump s)
             (run-check "Moonlight can be mixed independently of the paint preset"
               (= .99 (third (g::studio-mix (g::studio v)))))
             (capture-session-png s "build/garden-mix.png"))
           (click root "GLisp source") (pump s)
           (run-check "GLisp opens at the live shader source"
             (let* ((editor (native-window-app (session-editor-win s)))
                    (buffer (generix.editor:editor-current-buffer editor)))
               (equal "light.lisp" (file-namestring (generix.editor:buffer-pathname buffer)))))
           (invoke-command 'close-window (window-entry (session-editor-win s))) (pump s)
           (click root "Close") (pump s)
           (click root "Light") (pump s) (click root "Still print") (pump s)
           (window-handle-key win engine 57 32 0 1)
           (run-check "Still mode goes directly to the far side of the year"
             (and (not (g::active-garden s)) (= g::+year+ (g::forecast-day (g::future v)))))
           (window-handle-key win engine 57 32 0 0)
           (invoke-command 'close-window (window-entry win)) (pump s)
           (run-check "Close releases the print and the GPU objects"
             (and (not (g::studio-canvas (g::studio v))) (not (g::studio-targets (g::studio v)))))
           (incf time 86400)
           (let* ((new (invoke-command 'g:open-garden nil))
                  (v2 (g::view (native-window-app new))))
             (pump s)
             (run-check "After a full day away the living maple matches the preview"
               (and (equalp expected (g::living v2)) (= (g::palette v2) 2)
                    (= .99 (third (g::studio-mix (g::studio v2))))))
             (engine-set-floating engine (surface-entry-id (window-entry new)) t
                                  :x 30 :y 50 :width 390 :height 460)
             (pump s) (capture-session-png s "build/garden-small.png")
             (run-check "New growth is selectable in the small window"
               (and (<= (ui-w v2) 390) (g::marks v2)))
             (invoke-command 'close-window (window-entry new)) (pump s))
           (with-open-file (out path :direction :output :if-exists :supersede
                                     :element-type '(unsigned-byte 8))
             (write-byte 42 out))
           (let* ((other (invoke-command 'g:open-garden nil)) (bad (g::view (native-window-app other))))
             (run-check "Damaged save is left in place"
               (and (g::problem bad) (not (g::save-path bad))
                    (equalp #(42) (contents path))))))
      (destroy-desktop-session s))))

(with-checks ("The Garden")
  (test-growth)
  (with-temp-dir (dir "garden-" :in "build/") (test-life dir) (desktop dir)))
