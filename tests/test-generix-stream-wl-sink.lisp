;;;; tests/test-generix-stream-wl-sink.lisp — Dedicated verification of
;;;; generix-stream's Wayland xdg-shell fallback receiver (--sink wayland)
;;;; running against a clean headless libhal_wlroots.so Generix desktop.

(require :asdf)
(let ((root (make-pathname :name nil :type nil
                           :defaults (merge-pathnames "../" *load-truename*))))
  (asdf:load-asd (merge-pathnames "generix.asd" root)))

(asdf:load-system "generix/core")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-stream-wl-sink
  (:use #:cl
        #:generix.hal
        #:generix.tier1
        #:generix.session
        #:generix.test-helpers))

(in-package #:generix.test-stream-wl-sink)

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

(defun run-all ()
  (with-checks ("Generix Stream Wayland Fallback Sink (libhal_wlroots.so)")
    (macrolet ((check (form fmt &rest args)
                 `(run-check (format nil ,fmt ,@args) ,form)))
      (let* ((stream-bin (namestring (merge-pathnames "build/generix-stream" *repo-root*)))
             (client-bin (namestring (merge-pathnames "build/wl-bridge-client" *repo-root*)))
             (wl-session (make-workspace-session :backend :wlroots
                                                 :nested-p nil :headless-p t
                                                 :width 1280 :height 800
                                                 :launch-listener-p nil
                                                 :launch-inspector-p nil))
             (wl-backend (session-backend wl-session))
             (eng (session-engine wl-session))
             (srv-proc nil)
             (cli-proc nil))
        (unwind-protect
             (let ((wdisp (backend-display-name wl-backend)))
               (check (and (stringp wdisp) (>= (length wdisp) 8)
                           (string= "wayland-" wdisp :end2 8))
                      "Headless libhal_wlroots.so listening on real Wayland socket (~S)" wdisp)
               (setf srv-proc
                     (sb-ext:run-program stream-bin
                                         (list "--serve" "--bind" "127.0.0.1" "--lz4" "--no-xwayland"
                                               "--" client-bin "Phase C Bridged Wayland Client")
                                         :output :stream :error nil :wait nil))
               (multiple-value-bind (qport qpin)
                   (parse-gxquic-line (sb-ext:process-output srv-proc))
                 (check (and qport (plusp qport) (= (length qpin) 64))
                        "QUIC server emitted GXQUIC bootstrap (port=~S)" qport)
                 (setf cli-proc
                       (sb-ext:run-program "/usr/bin/env"
                                           (list (format nil "WAYLAND_DISPLAY=~A" wdisp)
                                                 stream-bin
                                                 "--connect" (format nil "127.0.0.1:~D" qport)
                                                 "--pin" qpin
                                                 "--host-label" "z13-wl"
                                                 "--sink" "wayland")
                                           :output nil :error nil :wait nil))
                 (let ((wl-entry nil))
                   (dotimes (_ 120)
                     (session-step wl-session :timeout-ms 16)
                     (setf wl-entry (find-foreign-by-title-sub eng "[z13-wl]"))
                     (when (and wl-entry (plusp (surface-entry-width wl-entry)))
                       (return)))
                   (check (not (null wl-entry))
                          "Wayland fallback receiver (--sink wayland) mapped natively on libhal_wlroots.so")
                   (when wl-entry
                     (let ((gold-seen nil) (cx 0) (cy 0))
                       (dotimes (_ 80)
                         (session-step wl-session :timeout-ms 16)
                         (setf cx (round (+ (surface-entry-x wl-entry)
                                            (/ (surface-entry-width wl-entry) 2.0)))
                               cy (round (+ (surface-entry-y wl-entry)
                                            (/ (surface-entry-height wl-entry) 2.0))))
                         (multiple-value-bind (r g b) (sample-session-rgb wl-session cx cy)
                           (when (and r (> r 190) (> g 140) (< b 120))
                             (setf gold-seen (list r g b))
                             (return))))
                       (check (not (null gold-seen))
                              "Wayland fallback receiver rendered remote gold badge RGB=~S" gold-seen)
                       (capture-session-png
                        wl-session
                        (namestring (merge-pathnames "build/generix-stream-wl-sink-e2e.png"
                                                     *repo-root*)))

                       ;; Close via wlroots compositor -> xdg_toplevel.close -> QUIC -> remote exits!
                       (backend-close-surface wl-backend (surface-entry-id wl-entry))
                       (dotimes (_ 80)
                         (session-step wl-session :timeout-ms 16)
                         (unless (find-foreign-by-title-sub eng "[z13-wl]")
                           (return)))
                       (check (null (find-foreign-by-title-sub eng "[z13-wl]"))
                              "xdg_toplevel.close on Wayland fallback receiver cleanly closed remote stream"))))))
          (stop-proc cli-proc 15)
          (stop-proc srv-proc 15)
          (ignore-errors (destroy-desktop-session wl-session)))))))

(run-all)
