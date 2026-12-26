(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/core)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

;;; Remote-session awareness of the native terminal: an interactive ssh, mosh or
;;; telnet client in the PTY's foreground job, or a non-local OSC 7 host, marks
;;; the terminal as remote, and the Workbench glish tab shows it: a frame in the
;;; host's color, "@host" and a stripe on the tab, a REMOTE badge in the status
;;; bar. No network is used: the "ssh" here is a copy of /bin/sh that blocks
;;; reading the terminal.
;;;
;;; GENERIX_REMOTE_CAPTURE=1 also writes build/remote-shell-<theme>.png for
;;; every bundled theme.

(defpackage #:generix.terminal-remote-tests
  (:use #:cl #:generix.ui #:generix.canvas #:generix.theme
        #:generix.terminal #:generix.test-helpers)
  (:local-nicknames (#:term #:generix.terminal)
                    (#:wb #:generix.workbench)))
(in-package #:generix.terminal-remote-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun await-host (view want &key (timeout-sec 4.0))
  "Poll VIEW until its remote host is WANT (a string, or NIL for local)."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-sec internal-time-units-per-second)))))
    (loop
      (terminal-poll view)
      (when (equal want (terminal-remote-host view)) (return t))
      (when (>= (get-internal-real-time) deadline) (return nil))
      (sleep 0.02))))

(defun settle (view seconds)
  "Poll VIEW for SECONDS, long enough for at least one foreground probe."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* seconds internal-time-units-per-second)))))
    (loop
      (terminal-poll view)
      (when (>= (get-internal-real-time) deadline) (return))
      (sleep 0.02))))

(defun osc7 (view url)
  (terminal-feed view (format nil "~C]7;~A~C\\" #\Escape url #\Escape)))

(defun polls-allocate-nothing-p (view)
  "True when polling VIEW across several 250 ms foreground probes conses 0 bytes."
  (let ((total 0))
    (dotimes (i 5)
      (sleep 0.27)
      (let ((before (settled-heap-bytes)))
        (dotimes (j 512) (terminal-poll view))
        (incf total (- (settled-heap-bytes) before))))
    (zerop total)))

(defun renders-allocate-nothing-p (node root canvas)
  "True when repainting NODE 64 times after a warm-up conses 0 bytes."
  (let ((theme (active-theme)))
    (dotimes (i 3) (ui-render node canvas theme root))
    (sb-ext:gc :full t)
    (let ((before (settled-heap-bytes)))
      (dotimes (i 64) (ui-render node canvas theme root))
      (zerop (- (settled-heap-bytes) before)))))

(defun rgb (rgba)
  (logand (ash rgba -8) #xFFFFFF))

(defun pixel-rgb (canvas px py)
  (let* ((sap (canvas-sap canvas))
         (off (+ (* py (canvas-stride canvas)) (* px 4))))
    (logior (ash (sb-sys:sap-ref-8 sap (+ off 2)) 16)
            (ash (sb-sys:sap-ref-8 sap (+ off 1)) 8)
            (sb-sys:sap-ref-8 sap off))))

(defun near-rgb-p (a b &optional (tolerance 28))
  "True when 24-bit colors A and B differ by at most TOLERANCE per channel (bevel shading)."
  (loop for shift in '(16 8 0)
        always (<= (abs (- (ldb (byte 8 shift) a) (ldb (byte 8 shift) b))) tolerance)))

(defun write-canvas-png (canvas path)
  (let* ((w (canvas-pixel-width canvas))
         (h (canvas-pixel-height canvas))
         (stride (canvas-stride canvas))
         (sap (canvas-sap canvas))
         (out (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (dotimes (y h)
      (dotimes (x w)
        (let ((src (+ (* y stride) (* x 4)))
              (dst (* 4 (+ (* y w) x))))
          (setf (aref out dst) (sb-sys:sap-ref-8 sap (+ src 2))
                (aref out (+ dst 1)) (sb-sys:sap-ref-8 sap (+ src 1))
                (aref out (+ dst 2)) (sb-sys:sap-ref-8 sap src)
                (aref out (+ dst 3)) 255))))
    (write-rgba-png path out w h)))

(defun await-workbench-host (app view want &key (timeout-sec 4.0))
  "Run the Workbench's own glish poll until VIEW's remote host is WANT."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-sec internal-time-units-per-second)))))
    (loop
      (wb::poll-terminal-host app :lisp-shell)
      (when (equal want (terminal-remote-host view)) (return t))
      (when (>= (get-internal-real-time) deadline) (return nil))
      (sleep 0.02))))

(defun local-hostname ()
  (string-trim '(#\Newline #\Space) (uiop:read-file-string "/proc/sys/kernel/hostname")))

(with-checks ("Terminal remote-session awareness")
  (unless (terminal-library-available-p)
    (error "build/libgenerix_term.so not available"))
  (ensure-fonts-loaded)

  (check "Every exported remote-session symbol carries a docstring"
    (every (lambda (sym)
             (let ((doc (documentation sym 'function)))
               (and (stringp doc) (plusp (length doc)))))
           '(terminal-remote-host terminal-probe-remote terminal-remote-host-from-argv
             terminal-remote-accent terminal-host-accent ui-badge-tint)))

  ;; 1. Which command lines open a remote shell, and on which host.
  (flet ((host (program &rest args) (terminal-remote-host-from-argv program (cons program args))))
    (check "ssh host, user@host, options with values and a remote command name the host"
      (and (equal "buildbox" (host "ssh" "buildbox"))
           (equal "db.example.org" (host "ssh" "-p" "2222" "-i" "/k" "user@db.example.org" "ls"))
           (equal "final" (host "ssh" "-J" "jump" "--" "final"))
           (equal "rtr" (host "slogin" "-l" "root" "rtr"))))
    (check "Clustered options, ssh:// URLs and IPv6 literals parse to the host alone"
      (and (equal "fe80::1%eth0" (host "ssh" "-vvAp22" "-oProxyCommand=nc -N %h" "me@[fe80::1%eth0]"))
           (equal "box" (host "ssh" "ssh://me@box:2200"))
           (equal "::1" (host "ssh" "::1"))))
    (check "Tunnels, control commands and hostless invocations are not remote shells"
      (and (null (host "ssh" "-N" "-L" "8080:localhost:80" "box"))
           (null (host "ssh" "-fNT" "box"))
           (null (host "ssh" "-W" "h:22" "jump"))
           (null (host "ssh" "-O" "exit" "box"))
           (null (host "ssh" "-V"))))
    (check "dbclient, telnet and mosh-client destinations are recognised"
      (and (equal "openwrt" (host "dbclient" "-p" "22" "root@openwrt/2222"))
           (equal "switch" (host "telnet" "-l" "me" "switch" "23"))
           (equal "z13" (host "mosh-client" "-# user@z13 |" "100.1.2.3" "60001"))
           (equal "far" (host "mosh-client" "-# --ssh=ssh -p 2222 -p 60000 -- me@far tmux a |"
                              "10.0.0.9" "60001"))
           (equal "10.0.0.9" (host "mosh-client" "10.0.0.9" "60001"))))
    (check "Other programs are never remote, and control bytes cannot reach a label"
      (and (null (host "git" "push"))
           (null (host "sh" "-c" "ssh box"))
           (equal "bad?]0;x?host"
                  (host "ssh" (format nil "bad~C]0;x~Chost" #\Escape (code-char 7)))))))

  (with-temp-dir (dir "generix-remote-")
    (let* ((fake (sb-ext:native-namestring (merge-pathnames "ssh" dir)))
           (sh "/bin/sh"))
      (uiop:run-program (list "cp" sh fake))

      ;; 2. A tab whose own program is the client (a pinned `ssh host`).
      (let ((view (make-instance 'ui-terminal-view))
            (meta-hosts '()))
        (unwind-protect
             (progn
               (setf (terminal-on-meta view)
                     (lambda (v) (pushnew (terminal-remote-host v) meta-hosts :test #'equal)))
               (check "A fresh terminal is local" (null (terminal-remote-host view)))
               (terminal-spawn view (list fake "-c" "read x" "user@direct-host") :cwd "/tmp")
               (check "A client run as the tab's own program is detected by polling"
                 (await-host view "direct-host"))
               (check "The metadata callback saw the new host"
                 (member "direct-host" meta-hosts :test #'equal))
               (check "A remote terminal at rest polls without allocating"
                 (polls-allocate-nothing-p view))
               (terminal-write-string view (string #\Newline))
               (check "The terminal is local again once the client exits"
                 (await-host view nil)))
          (terminal-destroy view)))

      ;; 2b. The viewport frame, and one stable color per host.
      (let* ((theme (active-theme))
             (canvas (make-rgba-canvas 660 380))
             (view (make-instance 'ui-terminal-view))
             (root (make-instance 'ui-root :children (list view)))
             (ground (rgb (theme-well-base theme))))
        (unwind-protect
             (progn
               (ui-layout root 0 0 640 360)
               (ui-render root canvas theme root)
               (check "A local terminal has no frame and no accent"
                 (and (null (terminal-remote-accent view theme))
                      (= ground (pixel-rgb canvas 1 1))))
               (terminal-spawn view (list fake "-c" "read x" "ops@frame-host") :cwd "/tmp")
               (await-host view "frame-host")
               (ui-render root canvas theme root)
               (let ((accent (terminal-remote-accent view theme)))
                 (check "A remote terminal is framed in its host's accent on all four edges"
                   (and accent
                        (/= ground (rgb accent))
                        (= (rgb accent) (pixel-rgb canvas 1 1))
                        (= (rgb accent) (pixel-rgb canvas 320 0))
                        (= (rgb accent) (pixel-rgb canvas 638 180))
                        (= (rgb accent) (pixel-rgb canvas 320 359))
                        (= (rgb accent) (pixel-rgb canvas 0 180))))
                 (check "The frame is three pixels wide and leaves the terminal's background alone"
                   (and (= (rgb accent) (pixel-rgb canvas 2 2))
                        (= ground (pixel-rgb canvas 3 3))
                        (= ground (pixel-rgb canvas 320 180))))
                 (check "The view's accent is the color of its host name"
                   (eql accent (terminal-host-accent theme "frame-host"))))
               (check "A framed terminal repaints without allocating"
                 (renders-allocate-nothing-p root root canvas))
               ;; Lithograph themes draw a 2px focus ring, so the band fills the 4px ring.
               ;; Monochrome themes get a double rule: 2px, a gap, then 1px.
               (let ((original (active-theme)))
                 (unwind-protect
                      (progn
                        (set-active-theme :litho-stone)
                        (let* ((litho (active-theme))
                               (band (rgb (terminal-remote-accent view litho))))
                          (ui-render root canvas litho root)
                          (check "On a Lithograph theme the frame fills the whole four-pixel ring"
                            (and (= band (pixel-rgb canvas 0 180))
                                 (= band (pixel-rgb canvas 3 180))
                                 (/= band (pixel-rgb canvas 4 180)))))
                        (set-active-theme :eink-mono)
                        (let* ((mono (active-theme))
                               (ink (rgb (terminal-remote-accent view mono)))
                               (paper (rgb (theme-well-base mono))))
                          (ui-render root canvas mono root)
                          (check "On a monochrome theme the frame is a double rule in the ink color"
                            (and (/= ink paper)
                                 (= ink (pixel-rgb canvas 0 180))
                                 (= ink (pixel-rgb canvas 1 180))
                                 (= paper (pixel-rgb canvas 2 180))
                                 (= ink (pixel-rgb canvas 3 180))
                                 (= paper (pixel-rgb canvas 4 180))))))
                   (set-active-theme original)
                   (ui-render root canvas (active-theme) root)))
               (terminal-write-string view (string #\Newline))
               (await-host view nil)
               (ui-render root canvas theme root)
               (check "The frame goes away with the remote session"
                 (= ground (pixel-rgb canvas 1 1)))
               (let ((colors (remove-duplicates
                              (mapcar (lambda (name) (terminal-host-accent theme name))
                                      '("alpha" "bravo" "charlie" "delta" "echo" "foxtrot"
                                        "golf" "hotel" "india" "juliett" "kilo" "lima")))))
                 (check "Host names spread over several accents, each distinct from the background"
                   (and (<= 4 (length colors) 6)
                        (notany (lambda (c) (= (rgb c) ground)) colors))))
               (check "A host keeps its accent whatever the case of its name"
                 (eql (terminal-host-accent theme "Alpha.Example.Org")
                      (terminal-host-accent theme "alpha.example.org"))))
          (terminal-destroy view)
          (destroy-rgba-canvas canvas)))

      ;; 3. An interactive shell that runs clients as jobs.
      (let ((view (make-instance 'ui-terminal-view)))
        (unwind-protect
             (progn
               (terminal-spawn view (list sh) :cwd "/tmp")
               (settle view 0.4)
               (check "A local shell at its prompt is local" (null (terminal-remote-host view)))
               (check "A local terminal at rest polls without allocating"
                 (polls-allocate-nothing-p view))

               (terminal-write-string view (format nil "~A -c 'read x' admin@job-host~%" fake))
               (check "A client started at the prompt becomes the remote host"
                 (await-host view "job-host"))
               (osc7 view "file://spoofed/home")
               (check "Output cannot rename a client the terminal observed itself"
                 (equal "job-host" (terminal-remote-host view)))
               (osc7 view "file:///home")
               (check "Output cannot clear a client the terminal observed itself"
                 (equal "job-host" (terminal-remote-host view)))
               (osc7 view "file://lingering/home")
               (terminal-write-string view (string #\Newline))
               (check "Leaving the client returns to local and drops the host it reported"
                 (await-host view nil))

               (terminal-write-string view (format nil "sleep 1 | ~A -c 'read x' piped-host~%" fake))
               (settle view 0.6)
               (check "A client with piped input (a transport, not a session) is ignored"
                 (null (terminal-probe-remote view)))
               (settle view 0.8)

               (terminal-write-string
                view (format nil "~A -c '~A -c \"read x\" wrapped-host; true'~%" sh fake))
               (check "A client running under a wrapper is found"
                 (await-host view "wrapped-host"))
               (terminal-write-string view (string #\Newline))
               (check "The wrapper finishing returns to local" (await-host view nil))

               (terminal-write-string view (format nil "~A -c 'sleep 2' bg-host &~%" fake))
               (settle view 0.6)
               (check "A background client does not mark the prompt remote"
                 (null (terminal-probe-remote view)))

               ;; 4. OSC 7 host, used only when no client is observed.
               (osc7 view "file://far-box/home/me")
               (check "A non-local OSC 7 host marks the terminal remote"
                 (equal "far-box" (terminal-remote-host view)))
               (osc7 view "file:///home/me")
               (check "An OSC 7 URL without a host is local" (null (terminal-remote-host view)))
               (let ((local (local-hostname)))
                 (osc7 view "file://other.example.org/x")
                 (osc7 view (format nil "file://~A/x" local))
                 (check "The machine's own hostname is local" (null (terminal-remote-host view)))
                 (osc7 view "file://other.example.org/x")
                 (osc7 view "file://LOCALHOST/x")
                 (check "localhost is local in any case" (null (terminal-remote-host view)))
                 (osc7 view "file://other.example.org/x")
                 (osc7 view (format nil "file://ubuntu.~A/x" local))
                 (check "A container named after this machine is local"
                   (null (terminal-remote-host view))))
               (osc7 view "file://far-box/home/me")
               (terminal-close-pty view)
               (terminal-poll view)
               (check "Closing the PTY forgets the remote host"
                 (null (terminal-remote-host view))))
          (terminal-destroy view)))

      ;; 5. The Workbench glish tab: tab label and stripe, status badge, frame.
      (let* ((term:*glish-executable-override* sh)
             (app (make-instance 'wb:workbench-app))
             (root (ui-app-root app))
             (canvas (make-rgba-canvas 1100 640)))
        (unwind-protect
             (progn
               (ui-layout root 0 0 1100 640)
               (wb:select-mode app :lisp-shell)
               (let* ((host (wb::%get-term-host app :lisp-shell))
                      (tab (first (wb::term-host-tabs host)))
                      (view (wb::term-tab-view tab))
                      (badge (wb::term-host-remote-badge host)))
                 (flet ((tab-button (tab)
                          (ui-find-node root (list :term-tab :lisp-shell (wb::term-tab-id tab))))
                        (paint ()
                          (ui-layout root 0 0 1100 640)
                          (ui-render root canvas (active-theme) root)))
                   (await-workbench-host app view nil :timeout-sec 0.5)
                   (check "A local glish tab shows its own label and no REMOTE badge"
                     (and (equal "glish 1" (ui-label-text (tab-button tab)))
                          (not (ui-visible-p badge))))

                   (terminal-write-string view (format nil "~A -c 'read x' ops@far-host~%" fake))
                   (check "The Workbench poll notices the remote session"
                     (await-workbench-host app view "far-host"))
                   (check "The tab reads @host while its shell is remote"
                     (and (typep (tab-button tab) 'wb::term-tab-button)
                          (equal "@far-host" (ui-label-text (tab-button tab)))))
                   (check "The status bar shows a REMOTE badge naming the host"
                     (and (ui-visible-p badge)
                          (equal "REMOTE far-host" (ui-label-text badge))
                          (search "far-host" (ui-badge-hint badge))))
                   (paint)
                   (let* ((theme (active-theme))
                          (accent (rgb (terminal-remote-accent view theme)))
                          (btn (tab-button tab)))
                     (check "Frame, tab stripe and badge all carry the host's accent"
                       (and (= accent (pixel-rgb canvas (+ (ui-draw-x view root) 1)
                                                 (+ (ui-draw-y view root) 1)))
                            (= accent (pixel-rgb canvas (+ (ui-draw-x btn root) 2)
                                                 (+ (ui-draw-y btn root) (floor (ui-h btn) 2))))
                            ;; The pill is beveled, so its fill is shaded around the accent.
                            (near-rgb-p accent
                                        (pixel-rgb canvas (+ (ui-draw-x badge root) (ui-w badge) -4)
                                                   (+ (ui-draw-y badge root) (floor (ui-h badge) 2)))))))
                   (check "The tab strip and status bar repaint without allocating while remote"
                     (and (renders-allocate-nothing-p (wb::term-host-tab-strip host) root canvas)
                          (renders-allocate-nothing-p (ui-parent badge) root canvas)))

                   (when (equal "1" (sb-ext:posix-getenv "GENERIX_REMOTE_CAPTURE"))
                     (let ((original (active-theme)))
                       (dolist (th (list-themes))
                         (set-active-theme th)
                         (paint)
                         (write-canvas-png canvas (format nil "build/remote-shell-~(~A~).png"
                                                          (theme-name th))))
                       (set-active-theme original)
                       (paint)))

                   ;; A second, local tab: the chrome follows the active tab.
                   (let ((local-tab (wb::add-terminal-tab host)))
                     (await-workbench-host app (wb::term-tab-view local-tab) nil :timeout-sec 0.5)
                     (check "A local tab beside a remote one has no badge; the remote tab keeps @host"
                       (and (not (ui-visible-p badge))
                            (equal "@far-host" (ui-label-text (tab-button tab)))
                            (equal "glish 2" (ui-label-text (tab-button local-tab)))))
                     (wb::select-terminal-tab host 0)
                     (check "Returning to the remote tab brings the badge back"
                       (and (ui-visible-p badge)
                            (equal "REMOTE far-host" (ui-label-text badge)))))

                   ;; The editor bridge says where the line went; the line also ends the client.
                   (check "Send to glish reports a remote recipient"
                     (and (wb:send-to-lisp-shell app "done")
                          (search "remote shell on far-host"
                                  (ui-label-text (ui-find-node root :status)))))
                   (check "Leaving the session restores the tab label and hides the badge"
                     (and (await-workbench-host app view nil)
                          (equal "glish 1" (ui-label-text (tab-button tab)))
                          (not (ui-visible-p badge))))
                   (paint)
                   (check "The viewport frame is gone once the tab is local again"
                     (= (rgb (theme-well-base (active-theme)))
                        (pixel-rgb canvas (+ (ui-draw-x view root) 1)
                                   (+ (ui-draw-y view root) 1)))))))
          (wb::close-all-terminals app)
          (destroy-rgba-canvas canvas))))))
