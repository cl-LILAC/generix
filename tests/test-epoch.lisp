;;;; Offline inventory. No host or registry access.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/epoch")
(load "tests/test-helpers.lisp")
(in-package #:generix.epoch)

(defun fixture-inventory ()
  (let ((sha "98e34ff18c71100d20caeb2d01d52fea568b27c778bde71e346eb8e492f436a1"))
    (list :provider :world
          :status '(:running "gen-007" :active "gen-007" :known-good "gen-007" :os-snapshot "os-world-007")
          :desktops
          (list
           (list :id "gen-007" :running-p t :scope :personal :known-good-p t :active-p t
                 :description "Generix desktop with Save World"
                 :metadata (list :storage :btrfs :origin :user-verified :bundle-sha256 sha :tree-sha256 sha
                                 :sbcl-version "2.6.11" :registry "herbarium" :channel "desktop/x86_64"))
           (list :id "local-008" :scope :personal :description "Workbench command palette"
                 :metadata (list :storage :btrfs :origin :local :bundle-sha256 sha :tree-sha256 sha
                                 :parent "gen-007" :parent-sha256 sha :sbcl-version "2.6.11"
                                 :os-snapshot "os-world-007" :os-restore-id "0154209d41b3431c")))
          :forks '((:id "gen-007" :path "/home/simon/.local/state/lilac/worlds/gen-007"))
          :snapshots '((:id "os-world-007" :subvol "@snapshots/os-world-007" :active-p t
                        :known-good-p t :boot-mode :writable :restore-mode :read-only :created-at 4006475400
                        :metadata (:restore-id "0154209d41b3431c" :restore-subvol "@restore/os-world-007"))
                       (:id "os-001" :subvol "@root" :boot-mode :writable :restore-mode :read-only
                        :metadata (:restore-id "c415896acde8449b" :restore-subvol "@restore/os-001")))
          :volumes '((:mount "/home" :subvol "@home" :type "btrfs")
                     (:mount "/var/lib/lilac" :subvol "@lilac-generations" :type "btrfs")
                     (:mount "/boot" :type "vfat"))
          :approval '(:available t)
          :replication '(:available t :peers ("z13") :home t))))

(defun epoch-capture (app name &optional (w 1152) (h 716))
  (let* ((root (ui-app-root app)) (canvas (make-rgba-canvas w h)))
    (unwind-protect
         (progn
           (generix.ui::ensure-layout root w h)
           (canvas-fill-rect canvas 0 0 w h (theme-chrome-base (active-theme)))
           (ui-render root canvas (active-theme) root)
           (let ((bytes (make-array (* w h 4) :element-type '(unsigned-byte 8)))
                 (src (canvas-sap canvas)))
             (loop for i from 0 below (length bytes) by 4
                   do (setf (aref bytes i) (sb-sys:sap-ref-8 src (+ i 2))
                            (aref bytes (+ i 1)) (sb-sys:sap-ref-8 src (+ i 1))
                            (aref bytes (+ i 2)) (sb-sys:sap-ref-8 src i)
                            (aref bytes (+ i 3)) 255))
             (generix.test-helpers:write-rgba-png (format nil "build/epoch-~A.png" name) bytes w h))
           (dotimes (i 3) (ui-render root canvas (active-theme) root))
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 185) (ui-render root canvas (active-theme) root))
             (let ((n (- (sb-ext:get-bytes-consed) before)))
               (format t "~&~A render bytes ~D~%" name n)
               (assert (zerop n)))))
      (destroy-rgba-canvas canvas))))

(defun exercise-epoch ()
  (ensure-fonts-loaded)
  (set-active-theme :motif-crimson)
  (let ((missing (generix.workbench:audit-exported-docstrings '(:generix.epoch))))
    (assert (null missing) () "Missing Epoch docstrings ~S" missing))
  (dolist (sample (list "Example" "café" "tree 🌸 λ" (coerce "base" 'simple-base-string)
                        (make-array 4 :element-type 'character :displaced-to "0123456789" :displaced-index-offset 4)))
    (loop for end from 0 to (length sample)
          do (assert (= (measure-text sample :end end :font :ui)
                        (generix.canvas::%ft-measure (generix.canvas::%resolve-font 1 :ui) (subseq sample 0 end))))))
  (let* ((app (make-instance 'epoch-app :snapshot (fixture-inventory) :auto-load nil))
         (root (ui-app-root app))
         (world::*history* '((4006475400 "Verify gen-007" :ok) (4006475395 "Verify gen-007" :started))))
    (setf (registries app) '((:name "herbarium" :kind :herbarium))
          (registry-status app) "Signed index  ·  Online"
          (releases app) (list (list :id "gen-008" :description "Generix desktop" :latest-p t
                               :created-at 4006475400 :abi-compatible-p t :size-bytes 144000000
                               :sha256 (metadata (desktop app) :bundle-sha256))))
    (unwind-protect
         (labels ((node (key) (or (ui-find-node root key) (error "Missing ~A" key)))
                  (click (key) (funcall (generix.ui::button-on-click (node key)))
                         (when (problem-p app) (error "~A" (message app)))))
           (epoch-capture app "map")
           (epoch-capture app "compact" 612 604)
           (dolist (page (rest +pages+))
             (click (car page))
             (assert (eq (epoch-view app) (car page)))
             (epoch-capture app (string-downcase (car page))))
           (show-page app :transfer)
           (setf (transfer-kind app) :replica)
           (rebuild app)
           (epoch-capture app "replica")
           (show-page app :local :desktop "local-008")
           (click :world-trial)
           (epoch-capture app "trial")
           (click :cancel)
           (assert (null (pending-plan app)))
           (poll-epoch nil)
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 100000) (poll-epoch nil))
             (let ((n (- (sb-ext:get-bytes-consed) before)))
               (format t "~&Idle poller allocated ~D bytes.~%" n)
               (assert (zerop n)))))
      (win:app-window-closing app nil))))

(exercise-epoch)
