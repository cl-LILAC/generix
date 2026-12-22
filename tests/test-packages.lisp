;;;; Tier 2 Live Generix Packages test suite (Slice 2: worker precompile,
;;;; generation-keyed FASL cache, live hot-load, :base rollback, startup fail-safe,
;;;; docstring audit, and 0 B steady-state render after hot-load)

(require :asdf)
(asdf:load-asd (merge-pathnames "../generix.asd" *load-truename*))
(asdf:load-system "generix/base")
(asdf:load-system "generix/workbench")
(asdf:load-system "generix/calendar")

(defpackage #:generix.packages.tests
  (:use #:cl #:generix.packages))

(in-package #:generix.packages.tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label cond)
  (if cond
      (progn (incf *pass*) (format t "  [PASS] ~A~%" label))
      (progn (incf *fail*) (format t "  [FAIL] ~A~%" label))))

(defun %write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  path)

(defun %read-text (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let ((s (make-string-output-stream)))
      (loop for line = (read-line in nil nil)
            while line do (write-string line s) (write-char #\Newline s))
      (get-output-stream-string s))))

(defun %rm-rf (path)
  (ignore-errors
    (sb-ext:run-program "/usr/bin/chmod" (list "-R" "u+w" path) :output nil :error nil :wait t)
    (sb-ext:run-program "/usr/bin/rm" (list "-rf" path) :output nil :error nil :wait t)))

(defun run-tests ()
  (format t "~&Running Generix Tier 2 live packages test suite...~%")

  ;; 1. Exported docstring audit
  (let ((missing (generix.workbench:audit-exported-docstrings '(:generix.packages))))
    (check "all exported symbols in generix.packages have docstrings"
           (null missing)))

  ;; 2. Generation-keyed FASL cache path isolation
  (let* ((tmp (format nil "/tmp/generix-pkg-test-~D" (sb-posix:getpid)))
         (*package-fasl-cache-root* (format nil "~A/fasl-cache/" tmp))
         (*package-worker-preload-system* "generix/base")
         (cal-src (merge-pathnames "apps/calendar/" (asdf:system-source-directory :generix)))
         (base-ver (generix.calendar:calendar-package-version))
         (vtest-ver "9.9.9-test")
         (v011-dir (format nil "~A/sealed/calendar/~A/" tmp vtest-ver))
         (bad-dir (format nil "~A/sealed/broken/0.0.1/" tmp))
         (ledger-dir (format nil "~A/gens/pkg/~~users/~D/" tmp (sb-posix:getuid)))
         (ledger-path (format nil "~Astate.sexp" ledger-dir)))
    (unwind-protect
         (progn
           (let ((p1 (package-fasl-directory "calendar" "0.1.1" :gen-key "gen-012" :sbcl-version "2.6.11"))
                 (p2 (package-fasl-directory "calendar" "0.1.1" :gen-key "gen-013" :sbcl-version "2.6.11"))
                 (p3 (package-fasl-directory "calendar" "0.1.1" :gen-key "gen-012" :sbcl-version "2.6.4.debian")))
             (check "FASL cache partitions by generation key and SBCL version"
                    (and (not (equal p1 p2))
                         (not (equal p1 p3))
                         (search "gen-012" (namestring p1))
                         (search "sbcl-2.6.4.debian" (namestring p3)))))

           ;; Prepare a real sealed Calendar v0.1.1 overlay directory (with a new feature!)
           (ensure-directories-exist v011-dir)
           (let* ((cal-text (%read-text (merge-pathnames "calendar.lisp" cal-src)))
                  (asd-text (%read-text (merge-pathnames "generix-pkg-calendar.asd" cal-src)))
                  (pos (search "(defun calendar-package-version ()" cal-text))
                  (cal-v011
                    (concatenate
                     'string
                     (subseq cal-text 0 pos)
                     (format nil "(defun calendar-package-version () \"Return version.\" ~S)
(defun calendar-iso-week-marker () \"ISO week pilot marker.\" :iso-week-vtest)
(defun calendar-package-self-check ()
  \"Self-check for ~A.\"
  (let ((app (make-instance 'calendar-app)))
    (list :ok (typep app 'calendar-app)
          :app :calendar
          :version (calendar-package-version)
          :feature (calendar-iso-week-marker))))
" vtest-ver vtest-ver))))
             (dolist (src (uiop:directory-files cal-src "*.lisp"))
               (unless (string-equal "calendar.lisp" (file-namestring src))
                 (%write-text (format nil "~A~A" v011-dir (file-namestring src)) (%read-text src))))
             (%write-text (format nil "~Agenerix-pkg-calendar.asd" v011-dir) asd-text)
             (%write-text (format nil "~Acalendar.lisp" v011-dir) cal-v011)
             (%write-text (format nil "~Apackage.sexp" v011-dir)
                          (format nil "(:format 1 :slot :pkg :id \"calendar\" :version ~S :arch :any :generix-api 1 :systems (\"generix-pkg-calendar\") :entry-asd \"generix-pkg-calendar.asd\" :reload-mode :hot :check-fn \"generix.calendar:calendar-package-self-check\" :files ())" vtest-ver)))

           ;; Make v011-dir read-only to prove FASLs never touch the sealed subvolume!
           (sb-ext:run-program "/usr/bin/chmod" (list "-R" "a-w" v011-dir) :wait t)

           ;; Prepare a broken package whose :check-fn fails
           (ensure-directories-exist bad-dir)
           (%write-text (format nil "~Agenerix-pkg-broken.asd" bad-dir)
                        "(asdf:defsystem \"generix-pkg-broken\" :serial t :components ((:file \"broken\")))")
           (%write-text (format nil "~Abroken.lisp" bad-dir)
                        "(defpackage #:generix.broken.test (:use #:cl) (:export #:check))
(in-package #:generix.broken.test)
(defun check () (error \"intentional self-check failure\"))
")
           (%write-text (format nil "~Apackage.sexp" bad-dir)
                        "(:format 1 :slot :pkg :id \"broken\" :version \"0.0.1\" :arch :any :generix-api 1 :systems (\"generix-pkg-broken\") :entry-asd \"generix-pkg-broken.asd\" :reload-mode :hot :check-fn \"generix.broken.test:check\" :files ())")

           ;; 3. Baseline Calendar reports a valid version string
           (check (format nil "baseline generix/calendar reports version ~A" base-ver)
                  (and (stringp base-ver) (plusp (length base-ver))))

           ;; 4. Worker failure aborts cleanly without touching live image
           (multiple-value-bind (ok detail)
               (hot-load-live-package bad-dir :notify-p nil)
             (check "broken package fails in isolated worker and does not pollute live image"
                    (and (null ok)
                         (stringp detail)
                         (null (find-package :generix.broken.test))
                         (string= (generix.calendar:calendar-package-version) base-ver))))

           ;; 5. Live hot-load upgrade from read-only sealed directory while a
           ;;    concurrent compositor-style poller hammers WORKER-POLL-RESULT!
           ;;    Proves %POLL-WORKERS can never steal a sync precompile completion.
           (let* ((stop-poller nil)
                  (stolen 0)
                  (poller (sb-thread:make-thread
                           (lambda ()
                             (loop until stop-poller do
                               (dolist (wk (generix.worker:list-workers))
                                 (when (generix.worker:worker-poll-result wk)
                                   (incf stolen)))
                               (sleep 0.0005)))
                           :name "test-poll-workers-race")))
             (unwind-protect
                  (multiple-value-bind (ok st)
                      (hot-load-live-package v011-dir :notify-p nil)
                    (check (format nil "hot-load-live-package precompiles in worker and upgrades Calendar live to ~A (under concurrent poller)" vtest-ver)
                           (and ok
                                (zerop stolen)
                                (typep st 'live-package-state)
                                (eq (live-package-status st) :loaded)
                                (string= (live-package-version st) vtest-ver)
                                (string= (generix.calendar:calendar-package-version) vtest-ver)
                                (let ((sym (find-symbol "CALENDAR-ISO-WEEK-MARKER" :generix.calendar)))
                                  (and sym (fboundp sym) (eq (funcall sym) :iso-week-vtest)))))
                    (check "FASLs written to generation-keyed cache, zero FASLs in read-only sealed dir"
                           (and (plusp (length (uiop:directory-files (live-package-fasl-dir st) "*.fasl")))
                                (null (uiop:directory-files v011-dir "*.fasl")))))
               (setf stop-poller t)
               (ignore-errors (sb-thread:join-thread poller))))

           ;; 6. Zero steady-state allocation after live hot-load (185 frames)
           (let* ((app (make-instance 'generix.calendar:calendar-app))
                  (root (generix.ui:ui-app-root app))
                  (canvas (generix.canvas:make-rgba-canvas 960 640)))
             (unwind-protect
                  (progn
                    (generix.ui::ensure-layout root 960 640)
                    (dotimes (i 3)
                      (generix.ui:ui-render root canvas (generix.theme:active-theme) root))
                    (let ((before (sb-ext:get-bytes-consed)))
                      (dotimes (i 185)
                        (generix.ui:ui-render root canvas (generix.theme:active-theme) root))
                      (let ((delta (- (sb-ext:get-bytes-consed) before)))
                        (check (format nil "0 B steady-state render across 185 frames after hot-load (got ~D B)" delta)
                               (zerop delta)))))
               (generix.canvas:destroy-rgba-canvas canvas)))

           ;; 7. Live rollback to :base restores built-in baseline immediately
           (multiple-value-bind (ok st)
               (rollback-live-package "calendar" :target-dir :base :notify-p nil)
             (check (format nil "rollback-live-package :base restores built-in Calendar ~A live" base-ver)
                    (and ok
                         (eq (live-package-status st) :base)
                         (string= (generix.calendar:calendar-package-version) base-ver))))

           ;; 8. Startup fail-safe loader: good package loads, broken package caught cleanly
           (%write-text ledger-path
                        (format nil "(:format 1 :packages ((:id \"broken\" :active \"0.0.1\" :installed ((:version \"0.0.1\" :path ~S))) (:id \"calendar\" :active ~S :installed ((:version ~S :path ~S)))))~%"
                                bad-dir vtest-ver vtest-ver v011-dir))
           (let* ((failed-ids nil)
                  (results (load-active-live-packages
                            :ledger-path ledger-path
                            :on-failure (lambda (id ver err)
                                          (declare (ignore ver err))
                                          (push id failed-ids)))))
             (check "load-active-live-packages loads healthy overlay and isolates broken overlay without crashing"
                    (and (= (length results) 2)
                         (member "broken" failed-ids :test #'string=)
                         (eq (live-package-status (find-live-package "broken")) :failed)
                         (eq (live-package-status (find-live-package "calendar")) :loaded)
                         (string= (generix.calendar:calendar-package-version) vtest-ver))))

           ;; 9. Nested :module subdirectory FASL routing (e.g. smallweb/hn/*) even when
           ;;    uiop:*user-cache* is poisoned with a non-writable build-container path.
           (let* ((nested-dir (format nil "~A/sealed/nestedpkg/0.1.0/" tmp))
                  (saved-cache uiop:*user-cache*))
             (%write-text (format nil "~Agenerix-pkg-nestedpkg.asd" nested-dir)
                          "(asdf:defsystem \"generix-pkg-nestedpkg\"
  :serial t
  :components ((:file \"top\")
               (:module \"sub\" :serial t
                 :components ((:file \"leaf\")))))")
             (%write-text (format nil "~Atop.lisp" nested-dir)
                          "(defpackage #:generix.nestedpkg.test (:use #:cl) (:export #:check))")
             (%write-text (format nil "~Asub/leaf.lisp" nested-dir)
                          "(in-package #:generix.nestedpkg.test)
(defun check () (list :ok t :nested :sub-leaf))")
             (%write-text (format nil "~Apackage.sexp" nested-dir)
                          "(:format 1 :slot :pkg :id \"nestedpkg\" :version \"0.1.0\" :arch :any :generix-api 1 :systems (\"generix-pkg-nestedpkg\") :entry-asd \"generix-pkg-nestedpkg.asd\" :reload-mode :hot :check-fn \"generix.nestedpkg.test:check\" :files ())")
             (sb-ext:run-program "/usr/bin/chmod" (list "-R" "a-w" nested-dir) :wait t)
             (unwind-protect
                  (progn
                    ;; Poison fallback cache with an uncreatable root path like a stale container /work
                    (setf uiop:*user-cache* #P"/nonexistent-build-root/cache/")
                    (multiple-value-bind (ok st)
                        (hot-load-live-package nested-dir :notify-p nil)
                      (let* ((fdir (and (typep st 'live-package-state) (live-package-fasl-dir st)))
                             (sub-fasl (and fdir (merge-pathnames "sub/leaf.fasl" fdir))))
                        (check "nested :module package precompiles and hot-loads into generation-keyed cache without touching :user-cache"
                               (and ok
                                    (typep st 'live-package-state)
                                    (eq (live-package-status st) :loaded)
                                    sub-fasl (probe-file sub-fasl)
                                    (null (uiop:directory-files (merge-pathnames "sub/" nested-dir) "*.fasl"))
                                    (equal (funcall (find-symbol "CHECK" :generix.nestedpkg.test))
                                           '(:ok t :nested :sub-leaf)))))))
               (setf uiop:*user-cache* saved-cache))))
      (%rm-rf tmp)))

  (format t "~&Generix live packages tests complete: ~D passed, ~D failed.~%" *pass* *fail*)
  (sb-ext:exit :code (if (zerop *fail*) 0 1)))

(run-tests)
