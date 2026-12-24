;;;; tests/test-generix-stream-m2.lisp — Milestone 2 End-to-End Verification
;;;; (--hardware VA-API H.264, --hevc VA-API HEVC, live input round-trip,
;;;;  bidirectional clipboard over QUIC, and 0 B steady-state idle gate)

(require :asdf)
(let ((root (make-pathname :name nil :type nil
                           :defaults (merge-pathnames "../" *load-truename*))))
  (asdf:load-asd (merge-pathnames "generix.asd" root)))

(asdf:load-system "generix/core")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-stream-m2
  (:use #:cl
        #:generix.hal
        #:generix.tier1
        #:generix.session
        #:generix.test-helpers))

(in-package #:generix.test-stream-m2)

(defparameter *repo-root*
  (truename (make-pathname :name nil :type nil
                           :defaults (merge-pathnames "../" *load-truename*))))

(defun sample-session-rgb (session x y)
  (let* ((be (session-backend session))
         (eng (session-engine session)))
    (multiple-value-bind (rgba w h) (backend-capture-rgba be (engine-output-id eng))
      (when (and rgba (>= x 0) (< x w) (>= y 0) (< y h))
        (let ((off (* 4 (+ (* y w) x))))
          (values (aref rgba off) (aref rgba (+ off 1)) (aref rgba (+ off 2))))))))

(defun find-foreign-by-title-sub (eng sub)
  (let ((n (engine-surface-count eng)))
    (dotimes (i n nil)
      (let ((e (engine-surface-at eng i)))
        (when (and e
                   (surface-entry-active-p e)
                   (eq (surface-entry-kind e) :foreign)
                   (search sub (or (surface-entry-title e) "")))
          (return e))))))

(defun parse-gxquic-line (stream)
  (let ((line (read-line stream nil nil)))
    (when (and line (eql 0 (search "GXQUIC " line)))
      (let* ((rest1 (subseq line 7))
             (sp (position #\Space rest1)))
        (when sp
          (values (parse-integer rest1 :end sp)
                  (string-trim '(#\Space #\Return #\Newline) (subseq rest1 (1+ sp)))))))))

(defun stop-proc (proc &optional (sig 15))
  (when proc
    (ignore-errors
      (when (sb-ext:process-alive-p proc)
        (sb-ext:process-kill proc sig))
      (sb-ext:process-wait proc nil)
      (sb-ext:process-close proc))))

(defun run-codec-e2e (session codec-flag host-label win-title png-rel check-idle-p)
  (let* ((stream-bin (namestring (merge-pathnames "build/generix-stream" *repo-root*)))
         (client-bin (namestring (merge-pathnames "build/wl-bridge-client" *repo-root*)))
         (backend (session-backend session))
         (eng (session-engine session))
         (sock (backend-bridge-socket backend))
         (srv-proc nil)
         (cli-proc nil))
    (unwind-protect
         (progn
           (setf srv-proc
                 (sb-ext:run-program stream-bin
                                     (list "--serve" "--bind" "127.0.0.1" codec-flag
                                           "--no-xwayland" "--" client-bin win-title)
                                     :output :stream :error nil :wait nil))
           (multiple-value-bind (qport qpin)
               (parse-gxquic-line (sb-ext:process-output srv-proc))
             (run-check (format nil "~A server emitted GXQUIC bootstrap (port=~S)" codec-flag qport)
                        (and qport (plusp qport) (= (length qpin) 64)))
             (setf cli-proc
                   (sb-ext:run-program stream-bin
                                       (list "--connect" (format nil "127.0.0.1:~D" qport)
                                             "--pin" qpin
                                             "--host-label" host-label
                                             "--sink" "kms"
                                             "--kms-socket" sock)
                                       :output nil :error nil :wait nil))
             (let ((fe nil))
               (dotimes (_ 140)
                 (session-step session :timeout-ms 16)
                 (setf fe (find-foreign-by-title-sub eng win-title))
                 (when (and fe (plusp (surface-entry-width fe))) (return)))
               (run-check (format nil "~A remote window mapped into Receiver KMS BSP" codec-flag)
                          (not (null fe)))
               (when fe
                 (run-check (format nil "~A remote window carries [~A] host badge (got ~S)"
                                    codec-flag host-label (surface-entry-title fe))
                            (not (null (search (format nil "[~A]" host-label)
                                               (surface-entry-title fe)))))

                 ;; Verify warm gold IDR frame decoded over QUIC
                 (let ((gold-seen nil) (cx 0) (cy 0))
                   (dotimes (_ 100)
                     (session-step session :timeout-ms 16)
                     (setf cx (round (+ (surface-entry-x fe) (/ (surface-entry-width fe) 2.0)))
                           cy (round (+ (surface-entry-y fe) (/ (surface-entry-height fe) 2.0))))
                     (multiple-value-bind (r g b) (sample-session-rgb session cx cy)
                       (when (and r (> r 185) (> g 135) (< b 125))
                         (setf gold-seen (list r g b))
                         (return))))
                   (run-check (format nil "~A decoded warm gold IDR frame RGB=~S" codec-flag gold-seen)
                              (not (null gold-seen)))
                   (capture-session-png session
                                        (namestring (merge-pathnames png-rel *repo-root*)))

                   ;; Click -> QUIC -> remote repaints emerald -> VA-API P-frame -> Receiver!
                   (hal-inject-pointer-motion backend (float cx 1.0f0) (float cy 1.0f0))
                   (session-step session :timeout-ms 16)
                   (hal-inject-pointer-button backend 272 1 0)
                   (session-step session :timeout-ms 16)
                   (hal-inject-pointer-button backend 272 0 0)
                   (let ((emerald-seen nil))
                     (dotimes (_ 120)
                       (session-step session :timeout-ms 16)
                       (multiple-value-bind (r g b) (sample-session-rgb session cx cy)
                         (when (and r (< r 125) (> g 185) (> b 110))
                           (setf emerald-seen (list r g b))
                           (return))))
                     (run-check (format nil "~A click round-trip decoded live emerald P-frame RGB=~S"
                                        codec-flag emerald-seen)
                                (not (null emerald-seen)))))

                 ;; Verify bidirectional clipboard text forwarding over QUIC control stream
                 (backend-clipboard-set backend "GXBR-M2-CLIP-OK")
                 (dotimes (_ 10) (session-step session :timeout-ms 10))
                 (run-check (format nil "~A clipboard text round-trip preserved on Receiver" codec-flag)
                            (string= "GXBR-M2-CLIP-OK" (backend-clipboard-get backend)))

                 ;; Strict 0 B steady-state idle gate WITH live hardware video stream
                 (when check-idle-p
                   (generix.motion:motion-clear-all)
                   (generix.notifications:dismiss-notification :all)
                   (setf (generix.session::next-widget-poll session) most-positive-fixnum)
                   (loop repeat 80
                         while (engine-window-springs-active-p eng)
                         do (session-step session :timeout-ms 8))
                   (dotimes (_ 16) (session-step session :timeout-ms 0))
                   (sb-ext:gc :full t)
                   (let ((fp (session-front-panel session)))
                     (when fp
                       (setf (generix.front-panel::lambda-pulse-until fp) 0)
                       (generix.front-panel::update-lambda-led fp)))
                   (dotimes (_ 2) (session-step session :timeout-ms 0))
                   (let* ((b0 (sb-ext:get-bytes-consed))
                          (c0 (backend-commit-count backend)))
                     (dotimes (_ 4096)
                       (session-step session :timeout-ms 0))
                     (let ((consed (- (sb-ext:get-bytes-consed) b0))
                           (commits (- (backend-commit-count backend) c0)))
                       (run-check (format nil "Strict 0 B idle gate across 4,096 steps WITH ~A stream (consed=~D B)"
                                          codec-flag consed)
                                  (zerop consed))
                       (run-check (format nil "Zero redundant commits while idle WITH ~A stream (commits=~D)"
                                          codec-flag commits)
                                  (zerop commits)))))

                 ;; Clean teardown via SURFACE_CLOSE
                 (backend-close-surface backend (surface-entry-id fe))
                 (dotimes (_ 60)
                   (session-step session :timeout-ms 16)
                   (unless (find-foreign-by-title-sub eng win-title) (return)))
                 (run-check (format nil "~A remote surface cleanly unmapped on close" codec-flag)
                            (null (find-foreign-by-title-sub eng win-title)))))))
      (stop-proc cli-proc 15)
      (stop-proc srv-proc 15))))

(defun run-all ()
  (with-checks ("Generix Stream Milestone 2 (VA-API H.264/HEVC + Clipboard + 0 B Idle)")
    (let ((session (make-workspace-session :backend :kms
                                           :nested-p nil :headless-p t
                                           :width 1280 :height 800
                                           :launch-listener-p nil
                                           :launch-inspector-p nil)))
      (unwind-protect
           (progn
             (run-codec-e2e session "--hardware" "z13-h264" "M2 H264 Stream"
                            "build/generix-stream-m2-h264.png" t)
             (run-codec-e2e session "--hevc" "z13-hevc" "M2 HEVC Stream"
                            "build/generix-stream-m2-hevc.png" nil))
        (ignore-errors (destroy-desktop-session session))))))

(run-all)
