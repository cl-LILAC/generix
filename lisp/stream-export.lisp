;;;; lisp/stream-export.lisp — Native Generix / GLisp Window Stream Exporter (GXBR v2)
;;;;
;;;; Streams any native-lisp-window (launched on demand or attached from a live
;;;; Generix desktop) directly over a GXBR v2 Unix SEQPACKET socket to
;;;; generix-stream, keeping the window parked offscreen in Shadow Realm on the
;;;; sender host so the sender's visible layout is never disturbed.
;;;;
;;;; Preserves Generix's strict 0 B steady-state idle allocation gate via a
;;;; preallocated C event struct and zero-alloc dirty/event checks.

(defpackage #:generix.stream
  (:nicknames #:gx.stream)
  (:use #:cl
        #:generix.protocol
        #:generix.hal
        #:generix.tier1
        #:generix.canvas
        #:generix.theme
        #:generix.windows
        #:generix.session)
  (:export #:generix-quic-available-p
           #:remote-stream-surface-p
           #:start-native-window-stream
           #:stop-native-window-stream
           #:active-native-streams
           #:send-window-to-host
           #:pull-window-from-host
           #:stream-remote-app
           #:list-active-streams
           #:stop-all-streams
           #:*stream-remote-launcher*))

(in-package #:generix.stream)

;;; ---------------------------------------------------------------------------
;;; SBCL Alien Bindings to build/libgenerix_gxbr_client.so & libgenerix_quic.so
;;; ---------------------------------------------------------------------------

(defvar *gxbr-client-loaded-p* nil)
(defvar *quic-loaded-p* nil)

(defun %resolve-shim-path (filename)
  (let* ((candidates
           (list (merge-pathnames (format nil "build/~A" filename)
                                  (or (ignore-errors (asdf:system-source-directory "generix/base"))
                                      *default-pathname-defaults*))
                 (pathname (format nil "build/~A" filename))
                 (pathname (format nil "/usr/local/lib/generix/~A" filename)))))
    (find-if #'probe-file candidates)))

(defun %ensure-gxbr-client-loaded ()
  (unless *gxbr-client-loaded-p*
    (let ((path (%resolve-shim-path "libgenerix_gxbr_client.so")))
      (unless path
        (error "libgenerix_gxbr_client.so not found (run `make gxbr-client`)."))
      (sb-alien:load-shared-object (namestring (truename path)))
      (setf *gxbr-client-loaded-p* t)))
  t)

(defun generix-quic-available-p ()
  "Return T when build/libgenerix_quic.so can be loaded and matches GX_QUIC_ABI_VERSION."
  (handler-case
      (progn
        (unless *quic-loaded-p*
          (let ((path (%resolve-shim-path "libgenerix_quic.so")))
            (unless path (return-from generix-quic-available-p nil))
            (sb-alien:load-shared-object (namestring (truename path)))
            (setf *quic-loaded-p* t)))
        (= 1 (sb-alien:alien-funcall
              (sb-alien:extern-alien "gx_quic_abi_version"
                                     (function sb-alien:unsigned-int)))))
    (error () nil)))

(sb-alien:define-alien-type gxbr-client-event
    (sb-alien:struct gxbr-client-event
      (kind      sb-alien:unsigned-int)
      (bridge-id sb-alien:unsigned-int)
      (u0        sb-alien:unsigned-int)
      (u1        sb-alien:unsigned-int)
      (u2        sb-alien:unsigned-int)
      (u3        sb-alien:unsigned-int)
      (f0        sb-alien:single-float)
      (f1        sb-alien:single-float)))

(sb-alien:define-alien-routine ("gxbr_client_connect" %gxbr-connect)
    sb-sys:system-area-pointer
  (sock-path sb-alien:c-string)
  (host-label sb-alien:c-string))

(sb-alien:define-alien-routine ("gxbr_client_destroy" %gxbr-destroy)
    sb-alien:void
  (client sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gxbr_client_is_alive" %gxbr-is-alive)
    sb-alien:int
  (client sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gxbr_client_surface_map" %gxbr-surface-map)
    sb-alien:int
  (client sb-sys:system-area-pointer)
  (bridge-id sb-alien:unsigned-int)
  (app-id sb-alien:c-string)
  (title sb-alien:c-string)
  (init-w sb-alien:unsigned-int)
  (init-h sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("gxbr_client_surface_unmap" %gxbr-surface-unmap)
    sb-alien:int
  (client sb-sys:system-area-pointer)
  (bridge-id sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("gxbr_client_commit_bgra" %gxbr-commit-bgra)
    sb-alien:int
  (client sb-sys:system-area-pointer)
  (bridge-id sb-alien:unsigned-int)
  (width sb-alien:unsigned-int)
  (height sb-alien:unsigned-int)
  (src-stride sb-alien:unsigned-int)
  (dmg-x sb-alien:int)
  (dmg-y sb-alien:int)
  (dmg-w sb-alien:unsigned-int)
  (dmg-h sb-alien:unsigned-int)
  (src-pixels sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gxbr_client_poll_event" %gxbr-poll-event)
    sb-alien:int
  (client sb-sys:system-area-pointer)
  (out-ev (* gxbr-client-event)))

;;; Wire constants matching c/hal_kms_bridge_proto.h
(defconstant +k2b-configure+      101)
(defconstant +k2b-focus+          102)
(defconstant +k2b-close+          103)
(defconstant +k2b-input-key+      105)
(defconstant +k2b-pointer-motion+ 106)
(defconstant +k2b-pointer-button+ 107)
(defconstant +k2b-pointer-axis+   108)

;;; ---------------------------------------------------------------------------
;;; Active Native Window Streams Registry (0 B Idle Poller)
;;; ---------------------------------------------------------------------------

(defstruct native-window-stream
  (id 0 :type fixnum)
  (bridge-id 1 :type (unsigned-byte 32))
  (win nil)
  (engine nil)
  (client-sap (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
  (ev-alien nil)
  (canvas nil)
  (width 860 :type fixnum)
  (height 560 :type fixnum)
  (chrome-x 0 :type fixnum)
  (chrome-y 0 :type fixnum)
  (ptr-x 0.0f0 :type single-float)
  (ptr-y 0.0f0 :type single-float)
  (owned-p t :type boolean)
  (initial-sent-p nil :type boolean)
  (prev-activity nil))

(defvar *native-streams* nil)
(defvar *next-stream-id* 0)

(defun active-native-streams (&key session)
  "Return a list of active NATIVE-WINDOW-STREAM descriptors (optionally filtered to SESSION)."
  (declare (ignore session))
  (copy-list *native-streams*))

(defun %find-open-native-window (engine target)
  (let ((needle (string-downcase (princ-to-string target)))
        (n (engine-surface-count engine)))
    (dotimes (i n nil)
      (let ((e (engine-surface-at engine i)))
        (when (and e
                   (surface-entry-active-p e)
                   (eq (surface-entry-kind e) :native)
                   (typep (surface-entry-peer e) 'native-lisp-window))
          (let ((title (string-downcase (or (surface-entry-title e) "")))
                (aid (string-downcase (or (surface-entry-app-id e) ""))))
            (when (or (search needle title) (search needle aid))
              (return (surface-entry-peer e)))))))))

(defun %collect-live-native-windows (engine)
  (let ((acc nil)
        (n (engine-surface-count engine)))
    (dotimes (i n acc)
      (let ((e (engine-surface-at engine i)))
        (when (and e
                   (surface-entry-active-p e)
                   (eq (surface-entry-kind e) :native)
                   (typep (surface-entry-peer e) 'native-lisp-window))
          (push (surface-entry-peer e) acc))))))

(defun %launch-target-native-window (engine target)
  (let* ((before (%collect-live-native-windows engine))
         (name-up (string-upcase (string-trim '(#\Space #\Tab) (princ-to-string target))))
         (open-sym (concatenate 'string "OPEN-" name-up))
         (launched-win nil))
    ;; 1. Check registered DEFINE-APPLICATION table
    (dolist (desc (generix.protocol:list-applications))
      (let ((app-key (generix.protocol:application-name desc)))
        (when (and (null launched-win)
                   (string= (string-upcase (symbol-name app-key)) name-up))
          (setf launched-win (launch-application app-key engine)))))
    ;; 2. Check registered DEFINE-COMMAND table (e.g. OPEN-DEFMECH, OPEN-LISTENER, OPEN-WORKBENCH)
    (unless launched-win
      (dolist (desc (generix.protocol:list-commands))
        (let ((cmd-key (generix.protocol:command-name desc)))
          (when (and (null launched-win)
                     (or (string= (string-upcase (symbol-name cmd-key)) name-up)
                         (string= (string-upcase (symbol-name cmd-key)) open-sym)))
            (generix.protocol:invoke-command cmd-key nil)
            (let ((after (%collect-live-native-windows engine)))
              (setf launched-win (find-if-not (lambda (w) (member w before :test #'eq)) after)))))))
    ;; 3. Fallback: if command reopened an existing window (e.g. Workbench), find it by name
    (or launched-win
        (%find-open-native-window engine target)
        (error "Could not launch or locate native Generix app ~S." target))))

(defun %render-and-push-stream-frame (st)
  (let* ((win (native-window-stream-win st))
         (eng (native-window-stream-engine st))
         (entry (window-entry win))
         (w (max 64 (native-window-stream-width st)))
         (h (max 64 (native-window-stream-height st))))
    ;; Compute local chrome insets so we crop the inner content region cleanly
    ;; and let the receiver's Motif SSD frame draw the single [host] titlebar.
    (multiple-value-bind (cx cy cw ch) (frame-content-geometry (active-theme) 800 600)
      (let* ((pad-w (max 0 (- 800 cw)))
             (pad-h (max 0 (- 600 ch)))
             (full-w (+ w pad-w))
             (full-h (+ h pad-h))
             (canvas (native-window-stream-canvas st)))
        (setf (native-window-stream-chrome-x st) cx
              (native-window-stream-chrome-y st) cy)
        (unless (and canvas (= (canvas-width canvas) full-w) (= (canvas-height canvas) full-h))
          (when canvas (destroy-rgba-canvas canvas))
          (setf canvas (make-rgba-canvas full-w full-h)
                (native-window-stream-canvas st) canvas))
        (setf (surface-entry-width entry) full-w
              (surface-entry-height entry) full-h)
        (let ((orig-canvas (native-window-canvas win))
              (orig-gpu-mode (generix.windows::%native-window-gpu-mode win))
              (damage (generix.windows::window-damage win)))
          (setf (native-window-dirty-p win) nil
                (native-window-canvas win) canvas
                (generix.windows::%native-window-gpu-mode win) nil)
          (unwind-protect
               (let* ((app (native-window-app win))
                      (pane (generix.windows::pane-begin win eng :clear-p t)))
                 (app-render app pane)
                 (generix.windows::pane-end pane))
            (setf (native-window-canvas win) orig-canvas
                  (generix.windows::%native-window-gpu-mode win) orig-gpu-mode))
          (let ((dx 0) (dy 0) (dw w) (dh h)
                (stride (canvas-stride canvas)))
            (when (and damage (native-window-stream-initial-sent-p st))
              (destructuring-bind (left top right bottom) damage
                (let ((x0 (max 0 left))
                      (y0 (max 0 top))
                      (x1 (min w right))
                      (y1 (min h bottom)))
                  (when (and (< x0 x1) (< y0 y1))
                    (setf dx x0 dy y0 dw (- x1 x0) dh (- y1 y0))))))
            (%gxbr-commit-bgra (native-window-stream-client-sap st)
                               (native-window-stream-bridge-id st)
                               w h stride
                               dx dy dw dh
                               (sb-sys:sap+ (canvas-sap canvas)
                                            (+ (* cy stride) (* 4 cx))))
            (setf (native-window-stream-initial-sent-p st) t)))))))

(defun %teardown-native-stream (st &key (restore-if-unowned t))
  (let ((sap (native-window-stream-client-sap st))
        (win (native-window-stream-win st))
        (eng (native-window-stream-engine st)))
    (unless (sb-sys:sap= sap (sb-sys:int-sap 0))
      (ignore-errors (%gxbr-surface-unmap sap (native-window-stream-bridge-id st)))
      (ignore-errors (%gxbr-destroy sap))
      (setf (native-window-stream-client-sap st) (sb-sys:int-sap 0)))
    (when (native-window-stream-ev-alien st)
      (sb-alien:free-alien (native-window-stream-ev-alien st))
      (setf (native-window-stream-ev-alien st) nil))
    (when (native-window-stream-canvas st)
      (destroy-rgba-canvas (native-window-stream-canvas st))
      (setf (native-window-stream-canvas st) nil))
    (when (and win eng (native-window-live-p win))
      (let ((entry (window-entry win)))
        (cond
          ((native-window-stream-owned-p st)
           (ignore-errors (close-window-without-parking entry)))
          (restore-if-unowned
           (ignore-errors
             (engine-unpark-window eng (surface-entry-id entry)
                                   :activity (or (native-window-stream-prev-activity st)
                                                 (engine-active-activity eng))))))))
    (setf *native-streams* (delete st *native-streams* :test #'eq))
    (when (null *native-streams*)
      (unregister-session-poller :generix-stream))))

(defun %poll-single-stream (st)
  (let ((win (native-window-stream-win st))
        (eng (native-window-stream-engine st))
        (sap (native-window-stream-client-sap st))
        (ev (native-window-stream-ev-alien st)))
    (unless (and (native-window-live-p win)
                 (not (sb-sys:sap= sap (sb-sys:int-sap 0)))
                 (= 1 (%gxbr-is-alive sap)))
      (return-from %poll-single-stream :close))
    ;; Drain incoming GXBR K2B events (0 B allocation in steady state)
    (loop
      (let ((rc (%gxbr-poll-event sap ev)))
        (cond
          ((= rc 0) (return))
          ((< rc 0) (return-from %poll-single-stream :close))
          (t
           (let ((kind (sb-alien:slot ev 'kind)))
             (cond
               ((= kind +k2b-configure+)
                (let ((nw (max 64 (sb-alien:slot ev 'u0)))
                      (nh (max 64 (sb-alien:slot ev 'u1))))
                  (when (or (/= nw (native-window-stream-width st))
                            (/= nh (native-window-stream-height st)))
                    (setf (native-window-stream-width st) nw
                          (native-window-stream-height st) nh
                          (native-window-stream-initial-sent-p st) nil
                          (native-window-dirty-p win) t))))
               ((= kind +k2b-close+)
                (return-from %poll-single-stream :close))
               ((= kind +k2b-input-key+)
                (window-handle-key win eng
                                   (sb-alien:slot ev 'u0)
                                   (sb-alien:slot ev 'u1)
                                   (sb-alien:slot ev 'u2)
                                   (sb-alien:slot ev 'u3)))
               ((= kind +k2b-pointer-motion+)
                (let ((sx (+ (sb-alien:slot ev 'f0) (float (native-window-stream-chrome-x st) 1.0f0)))
                      (sy (+ (sb-alien:slot ev 'f1) (float (native-window-stream-chrome-y st) 1.0f0))))
                  (setf (native-window-stream-ptr-x st) sx
                        (native-window-stream-ptr-y st) sy)
                  (window-handle-pointer-motion win eng sx sy)))
               ((= kind +k2b-pointer-button+)
                (window-handle-pointer-button win eng
                                              (native-window-stream-ptr-x st)
                                              (native-window-stream-ptr-y st)
                                              (sb-alien:slot ev 'u0)
                                              (sb-alien:slot ev 'u1)
                                              (sb-alien:slot ev 'u2)))
               ((= kind +k2b-pointer-axis+)
                (let* ((u1 (sb-alien:slot ev 'u1))
                       (disc (if (>= u1 #x80000000) (- u1 #x100000000) u1)))
                  (window-handle-scroll win eng
                                        (sb-alien:slot ev 'f0)
                                        (sb-alien:slot ev 'f1)
                                        disc)))))))))
    ;; Push pixels ONLY when dirty or initial frame pending (0 B idle!)
    (when (or (not (native-window-stream-initial-sent-p st))
              (native-window-dirty-p win))
      (%render-and-push-stream-frame st))
    :ok))

(defun %poll-all-native-streams (session)
  (declare (ignore session))
  (let ((to-close nil))
    (dolist (st *native-streams*)
      (when (eq (%poll-single-stream st) :close)
        (push st to-close)))
    (when to-close
      (dolist (st to-close)
        (%teardown-native-stream st)))))

(defun start-native-window-stream (target sock-path &key attach-p (session *active-session*)
                                                        (host-label ""))
  "Stream native Generix/GLisp app TARGET over the GXBR v2 Unix socket SOCK-PATH.
When ATTACH-P is NIL, launches TARGET (by application or command name) and marks it
owned so closing on the receiver closes the window. When ATTACH-P is T, attaches an
already-open window matching TARGET and restores it on disconnect. Parks the window
offscreen in Shadow Realm while streaming so the sender desktop layout stays intact."
  (%ensure-gxbr-client-loaded)
  (unless session
    (error "No active Generix session available for START-NATIVE-WINDOW-STREAM."))
  (let* ((eng (session-engine session))
         (win (if attach-p
                  (or (%find-open-native-window eng target)
                      (error "No open native Generix window matching ~S." target))
                  (%launch-target-native-window eng target)))
         (entry (window-entry win))
         (prev-act (surface-entry-activity entry))
         (init-w (max 320 (if (plusp (surface-entry-width entry)) (surface-entry-width entry) 860)))
         (init-h (max 240 (if (plusp (surface-entry-height entry)) (surface-entry-height entry) 560)))
         (sap (%gxbr-connect sock-path (or host-label ""))))
    (when (sb-sys:sap= sap (sb-sys:int-sap 0))
      (error "Failed to connect GXBR stream socket ~A." sock-path))
    ;; Park offscreen in Shadow Realm so sender's visible tiling stays undisturbed
    (engine-park-window eng (surface-entry-id entry))
    (let* ((sid (incf *next-stream-id*))
           (st (make-native-window-stream
                :id sid
                :bridge-id 1
                :win win
                :engine eng
                :client-sap sap
                :ev-alien (sb-alien:make-alien gxbr-client-event)
                :width init-w
                :height init-h
                :owned-p (not attach-p)
                :prev-activity prev-act)))
      (%gxbr-surface-map sap 1
                         (or (surface-entry-app-id entry) "generix.native")
                         (or (surface-entry-title entry) (princ-to-string target))
                         init-w init-h)
      (push st *native-streams*)
      (register-session-poller :generix-stream #'%poll-all-native-streams)
      ;; Push first frame right away
      (%render-and-push-stream-frame st)
      sid)))

(defun stop-native-window-stream (&optional (stream-id :all))
  "Stop one active native window stream by numeric STREAM-ID, or :ALL active streams."
  (let ((targets (if (eq stream-id :all)
                     (copy-list *native-streams*)
                     (remove-if-not (lambda (s) (eql (native-window-stream-id s) stream-id))
                                    *native-streams*))))
    (dolist (st targets)
      (%teardown-native-stream st))
    (length targets)))

;;; ---------------------------------------------------------------------------
;;; Milestone 3: Live Window Handoff & Meta-Run Remote Streaming Commands
;;; ---------------------------------------------------------------------------

(defvar *managed-stream-procs* nil
  "List of managed generix-stream child processes started by Meta-Run commands.")

(defvar *stream-remote-launcher* nil
  "Optional test/override hook (FUNCTION (KIND ARGS)) replacing SSH/generix-stream
process launches in SEND-WINDOW-TO-HOST, PULL-WINDOW-FROM-HOST, and STREAM-REMOTE-APP.")

(defun remote-stream-surface-p (entry)
  "Return (VALUES HOST-LABEL BASE-TITLE) if SURFACE-ENTRY ENTRY represents a remote
streamed window carrying a [host] title prefix, or (VALUES NIL NIL) otherwise."
  (when (and (typep entry 'surface-entry)
             (surface-entry-active-p entry)
             (eq (surface-entry-kind entry) :foreign))
    (let ((title (surface-entry-title entry)))
      (when (and (stringp title)
                 (>= (length title) 4)
                 (char= (char title 0) #\[))
        (let ((close-idx (position #\] title :start 1)))
          (when (and close-idx (> close-idx 1) (< (1+ close-idx) (length title))
                     (char= (char title (1+ close-idx)) #\Space))
            (return-from remote-stream-surface-p
              (values (subseq title 1 close-idx)
                      (subseq title (+ close-idx 2)))))))))
  (values nil nil))

(defun %resolve-stream-binary ()
  (let* ((base (or (ignore-errors (asdf:system-source-directory "generix/base"))
                   *default-pathname-defaults*))
         (candidates
           (list (merge-pathnames "bin/generix-stream" base)
                 (merge-pathnames "build/generix-stream" base)
                 #p"bin/generix-stream"
                 #p"build/generix-stream"
                 #p"/usr/local/bin/generix-stream")))
    (let ((found (find-if #'probe-file candidates)))
      (if found (namestring (truename found)) "generix-stream"))))

(defun %codec-cli-flag (codec)
  (ecase codec
    ((:lz4 nil) "--lz4")
    (:raw       "--raw")
    ((:hardware :h264) "--hardware")
    ((:hevc :h265)     "--hevc")
    (:auto      "--auto")))

(defun %local-hostname-short ()
  (let ((h (or (ignore-errors (uiop:hostname)) "generix")))
    (let ((dot (position #\. h)))
      (if dot (subseq h 0 dot) h))))

(defun %parse-gxquic-bootstrap (stream)
  (let ((line (read-line stream nil nil)))
    (when (and line (eql 0 (search "GXQUIC " line)))
      (let* ((rest1 (subseq line 7))
             (sp (position #\Space rest1)))
        (when sp
          (values (parse-integer rest1 :end sp)
                  (string-trim '(#\Space #\Return #\Newline) (subseq rest1 (1+ sp)))))))))

(defun %cleanup-dead-stream-procs ()
  (setf *managed-stream-procs*
        (remove-if-not (lambda (p) (and p (ignore-errors (sb-ext:process-alive-p p))))
                       *managed-stream-procs*)))

(defun send-window-to-host (host &key target (codec :lz4) audio-p (session *active-session*))
  "Hand off the focused (or TARGET) native Generix window to HOST over QUIC.
Parks the window in Shadow Realm locally while streaming its live pixels and
accepting remote input; restores the window locally if HOST disconnects."
  (unless (and (stringp host) (plusp (length host)))
    (error "SEND-WINDOW-TO-HOST requires a non-empty target HOST."))
  (unless session
    (error "No active Generix session for SEND-WINDOW-TO-HOST."))
  (let* ((eng (session-engine session))
         (win (cond
                ((typep target 'native-lisp-window) target)
                (target (or (%find-open-native-window eng target)
                            (error "No open native Generix window matching ~S." target)))
                (t
                 (let* ((fid (engine-focused-surface-id eng))
                        (fe (and (/= fid +hal-handle-null+)
                                 (loop for i below (engine-surface-count eng)
                                       for e = (engine-surface-at eng i)
                                       when (and e (surface-entry-active-p e)
                                                 (= (surface-entry-id e) fid))
                                         return e))))
                   (or (and fe (eq (surface-entry-kind fe) :native)
                            (typep (surface-entry-peer fe) 'native-lisp-window)
                            (surface-entry-peer fe))
                       (first (%collect-live-native-windows eng))
                       (error "No open native Generix window available to hand off."))))))
         (title (or (surface-entry-title (window-entry win)) "Generix"))
         (stream-bin (%resolve-stream-binary))
         (srv-args (append (list "--serve" "--bind" "0.0.0.0" (%codec-cli-flag codec) "--generix")
                           (when audio-p (list "--audio"))))
         (srv-proc (sb-ext:run-program stream-bin srv-args
                                       :output :stream :error nil :wait nil)))
    (push srv-proc *managed-stream-procs*)
    (multiple-value-bind (qport qpin)
        (%parse-gxquic-bootstrap (sb-ext:process-output srv-proc))
      (unless (and qport (plusp qport) (= (length (or qpin "")) 64))
        (ignore-errors (sb-ext:process-kill srv-proc 15))
        (error "Failed to bootstrap local generix-stream server for handoff."))
      (let* ((rt (or (sb-ext:posix-getenv "XDG_RUNTIME_DIR") "/tmp"))
             (srv-sock (format nil "~A/gx-stream-srv-~D.sock" rt (sb-ext:process-pid srv-proc)))
             (my-host (%local-hostname-short)))
        (dotimes (_ 40)
          (when (probe-file srv-sock) (return))
          (sleep 0.02))
        (let ((sid (start-native-window-stream title srv-sock
                                               :attach-p t
                                               :session session
                                               :host-label my-host))
              (remote-cmd (format nil "generix-stream --connect ~A:~D --pin ~A --host-label ~A~A"
                                  my-host qport qpin my-host
                                  (if audio-p " --audio" ""))))
          (if *stream-remote-launcher*
              (funcall *stream-remote-launcher* :send
                       (list :host host :port qport :pin qpin :stream-id sid
                             :srv-sock srv-sock :remote-cmd remote-cmd))
              (let ((ssh-proc (sb-ext:run-program
                               "ssh"
                               (list "-o" "BatchMode=yes" "-o" "ConnectTimeout=10" host remote-cmd)
                               :output nil :error nil :wait nil)))
                (push ssh-proc *managed-stream-procs*)))
          (list :host host :port qport :pin qpin :stream-id sid :title title))))))

(defun pull-window-from-host (host target &key (codec :lz4) audio-p (generix-p t) (attach-p t)
                                               (session *active-session*))
  "Pull a running or launchable window TARGET from remote HOST into this Generix desktop."
  (unless (and (stringp host) (plusp (length host)))
    (error "PULL-WINDOW-FROM-HOST requires a non-empty remote HOST."))
  (unless (and target (plusp (length (princ-to-string target))))
    (error "PULL-WINDOW-FROM-HOST requires a window or app TARGET."))
  (let* ((stream-bin (%resolve-stream-binary))
         (be (and session (session-backend session)))
         (kms-sock (and be (ignore-errors (backend-bridge-socket be))))
         (use-kms (and (stringp kms-sock) (plusp (length kms-sock))))
         (args (append (list host (%codec-cli-flag codec))
                       (when generix-p (list "--generix"))
                       (when attach-p (list "--attach"))
                       (when audio-p (list "--audio"))
                       (if use-kms
                           (list "--sink" "kms" "--kms-socket" kms-sock)
                           (list "--sink" "wayland"))
                       (list "--" (princ-to-string target)))))
    (if *stream-remote-launcher*
        (funcall *stream-remote-launcher* :pull
                 (list :host host :target (princ-to-string target) :args args))
        (let ((proc (sb-ext:run-program stream-bin args :output nil :error nil :wait nil)))
          (push proc *managed-stream-procs*)
          proc))))

(defun stream-remote-app (host command &key (codec :lz4) audio-p gamepad-p
                                            (session *active-session*))
  "Launch foreign Linux app COMMAND on remote HOST and display its windows locally over QUIC."
  (unless (and (stringp host) (plusp (length host)))
    (error "STREAM-REMOTE-APP requires a non-empty remote HOST."))
  (unless (and command (plusp (length (princ-to-string command))))
    (error "STREAM-REMOTE-APP requires a remote COMMAND."))
  (let* ((stream-bin (%resolve-stream-binary))
         (be (and session (session-backend session)))
         (kms-sock (and be (ignore-errors (backend-bridge-socket be))))
         (use-kms (and (stringp kms-sock) (plusp (length kms-sock))))
         (args (append (list host (%codec-cli-flag codec))
                       (when audio-p (list "--audio"))
                       (when gamepad-p (list "--gamepad"))
                       (if use-kms
                           (list "--sink" "kms" "--kms-socket" kms-sock)
                           (list "--sink" "wayland"))
                       (list "--" (princ-to-string command)))))
    (if *stream-remote-launcher*
        (funcall *stream-remote-launcher* :run
                 (list :host host :command (princ-to-string command) :args args))
        (let ((proc (sb-ext:run-program stream-bin args :output nil :error nil :wait nil)))
          (push proc *managed-stream-procs*)
          proc))))

(defun list-active-streams (&key (session *active-session*))
  "Return a plist summarizing :OUTBOUND native streams and :INBOUND remote surfaces."
  (%cleanup-dead-stream-procs)
  (let ((outbound (mapcar (lambda (st)
                            (let ((w (native-window-stream-win st)))
                              (list :id (native-window-stream-id st)
                                    :title (and (native-window-live-p w)
                                                (surface-entry-title (window-entry w)))
                                    :owned-p (native-window-stream-owned-p st)
                                    :width (native-window-stream-width st)
                                    :height (native-window-stream-height st))))
                          *native-streams*))
        (inbound nil))
    (when session
      (let ((eng (session-engine session)))
        (dotimes (i (engine-surface-count eng))
          (let ((e (engine-surface-at eng i)))
            (multiple-value-bind (host base-title) (remote-stream-surface-p e)
              (when host
                (push (list :surface-id (surface-entry-id e)
                            :host host
                            :title base-title
                            :width (surface-entry-width e)
                            :height (surface-entry-height e))
                      inbound)))))))
    (list :outbound outbound
          :inbound (nreverse inbound)
          :managed-procs (length *managed-stream-procs*))))

(defun stop-all-streams ()
  "Stop all active outbound native window streams and managed generix-stream child processes."
  (let ((stopped (stop-native-window-stream :all))
        (killed 0))
    (dolist (p *managed-stream-procs*)
      (when (and p (ignore-errors (sb-ext:process-alive-p p)))
        (ignore-errors (sb-ext:process-kill p 15))
        (ignore-errors (sb-ext:process-wait p nil))
        (incf killed)))
    (setf *managed-stream-procs* nil)
    (values stopped killed)))

;;; Register Meta-Run commands so users can invoke stream handoff directly
(define-command send-window-to-host-cmd ((host string))
    (:keybinding nil)
  "Hand off the focused native Generix window to a remote host over QUIC."
  (send-window-to-host host))

(define-command stop-all-streams-cmd ((ignored presentation-object))
    (:keybinding nil)
  "Stop all active generix-stream native exports and managed remote stream processes."
  (declare (ignore ignored))
  (stop-all-streams))
