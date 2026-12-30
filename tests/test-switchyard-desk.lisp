;;;; Standalone Switchyard Desk & Clickable Artifact Links suite.
;;;;
;;;;   sbcl --noinform --non-interactive --load tests/test-switchyard-desk.lisp
;;;;   GENERIX_FLEET_CAPTURE=1 sbcl --noinform --non-interactive --load tests/test-switchyard-desk.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(unless (find-package :generix.switchyard-app)
  (load "apps/switchyard/switchyard-app.lisp"))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.switchyard-desk-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.test-helpers)
  (:local-nicknames (#:sy #:generix.switchyard-app)
                    (#:wb #:generix.workbench)))
(in-package #:generix.switchyard-desk-tests)

(defvar *session* nil)
(defvar *real-output* nil)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun pump (&optional (n 2) (timeout-ms (if *real-output* 16 0)))
  (dotimes (i n) (session-step *session* :timeout-ms timeout-ms)))

(defun until-refresh (&optional (limit 800))
  (loop repeat limit
        do (sy:switchyard-workbench-poll)
           (pump 1 0)
        unless sy::*job* return t
        do (sleep 0.005)
        finally (error "Switchyard refresh timed out")))

(defun find-id (id node)
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container)
           (loop for kid in (ui-children node) thereis (find-id id kid)))))

(defun click-point (win x y &optional (button 272) (mods 0))
  (let* ((root (ui-app-root (native-window-app win)))
         (entry (window-entry win))
         (sx (+ (surface-entry-x entry) (generix.ui::root-origin-x root) x))
         (sy (+ (surface-entry-y entry) (generix.ui::root-origin-y root) y))
         (backend (session-backend *session*)))
    (hal-inject-pointer-motion backend (float sx 1f0) (float sy 1f0))
    (pump 2)
    (hal-inject-pointer-button backend button 1 mods)
    (pump 2)
    (hal-inject-pointer-button backend button 0 mods)
    (pump 2)))

(defun click-node (win node &optional (button 272) (mods 0) (dx nil))
  (let ((x (+ (ui-x node) (or dx (max 5 (floor (ui-w node) 2)))))
        (y (+ (ui-y node) (max 6 (floor (ui-h node) 2)))))
    (click-point win x y button mods)))

(defparameter *rich-fixtures*
  '((:hosts . "{\"hosts\":[{\"id\":\"steam-machine\",\"name\":\"Steam Machine\",\"kind\":\"workstation\",\"verification\":{\"state\":\"verified\"}}]}")
    (:fleet . "{\"hosts\":[{\"id\":\"steam-machine\",\"name\":\"Steam Machine\",\"hostname\":\"steam-machine.lan\",\"kind\":\"workstation\",\"observation\":{\"freshness\":\"fresh\"}}]}")
    (:android . "{\"devices\":[{\"device_id\":\"thor\",\"name\":\"AYN Thor\",\"model\":\"Thor\",\"online\":true,\"transport_kind\":\"usb\"}]}")
    (:leases . "{\"ledgers\":[{\"device\":\"THOR\",\"state\":\"held\",\"current\":{\"lease_id\":\"lease-42\",\"owner\":\"builder\",\"scope\":\"Fleet artifact verification\"}}]}")
    (:compute . "{\"hosts\":[{\"host_id\":\"chungus2\",\"hostname\":\"chungus2.lan\",\"eligible_now\":true,\"logical_cpus\":24,\"usable_ram_mib\":49152}]}")
    (:jobs . "{\"tickets\":[{\"ticket_id\":\"ticket-7\",\"status\":\"queued\",\"owner\":\"builder\",\"scope\":\"Build ROM\"}]}")
    (:artifacts . "{\"artifacts\":[{\"id\":\"art-board\",\"title\":\"Fleet Design Board\",\"project\":\"generix\",\"filename\":\"board.html\",\"size_bytes\":48120,\"content_type\":\"text/html\",\"url\":\"https://switchyard.watson.lan:8712/artifacts/art-board/\",\"download_url\":\"https://switchyard.watson.lan:8712/artifacts/art-board/download\",\"notes\":\"Interactive fleet mockup\"},{\"id\":\"art-minimal\",\"title\":\"Legacy Snapshot\",\"project\":\"generix\",\"filename\":\"legacy.png\",\"size_bytes\":12040},{\"id\":\"art-unsafe\",\"title\":\"Untrusted Entry\",\"project\":\"sandbox\",\"filename\":\"bad.html\",\"size_bytes\":512,\"url\":\"javascript:alert(1)\",\"download_url\":\"file:///etc/passwd\"}]}")
    (:drops . "{\"drop_url\":\"https://switchyard.example.lan:8712/drop\",\"drops\":[{\"id\":\"drop-file01\",\"kind\":\"file\",\"filename\":\"rom.gbc\",\"title\":\"rom.gbc\",\"size_bytes\":32768,\"sha256\":\"abcd1234\",\"note\":\"GBC test build\",\"origin_device\":\"Fold8\",\"source\":\"android\",\"pinned\":false,\"expires_at\":\"2027-01-05T19:00:00+00:00\",\"download_url\":\"https://switchyard.example.lan:8712/api/drop/drop-file01/download\",\"drop_url\":\"https://switchyard.example.lan:8712/drop\"},{\"id\":\"drop-text02\",\"kind\":\"text\",\"filename\":\"snippet.txt\",\"title\":\"https://example.org/notes\",\"size_bytes\":25,\"sha256\":\"ef567890\",\"text_preview\":\"https://example.org/notes\",\"origin_host\":\"workstation\",\"source\":\"cli\",\"pinned\":true,\"expires_at\":null,\"download_url\":\"https://switchyard.example.lan:8712/api/drop/drop-text02/download\",\"drop_url\":\"https://switchyard.example.lan:8712/drop\"}]}")))

(defun fixture-source (topic)
  (or (cdr (assoc topic *rich-fixtures*)) "{}"))

;;; ---------------------------------------------------------------------------
;;; 1. URL Validator, Decode/Publish, Inspector & Opener Unit Tests
;;; ---------------------------------------------------------------------------

(defun url-and-model-tests ()
  (check "%safe-http-url-p accepts valid http:// and https:// URLs"
    (and (sy::%safe-http-url-p "https://switchyard.watson.lan:8712/artifacts/art-board/")
         (sy::%safe-http-url-p "http://127.0.0.1:8712/view?id=1&mode=raw#top")
         (sy::%safe-http-url-p "http://a")))

  (check "%safe-http-url-p rejects unsafe schemes, control chars, whitespace, empty and overlong URLs"
    (not (or (sy::%safe-http-url-p nil)
             (sy::%safe-http-url-p 42)
             (sy::%safe-http-url-p "")
             (sy::%safe-http-url-p "http://")
             (sy::%safe-http-url-p "https://")
             (sy::%safe-http-url-p "javascript:alert(1)")
             (sy::%safe-http-url-p "file:///etc/passwd")
             (sy::%safe-http-url-p "data:text/html,<script>x</script>")
             (sy::%safe-http-url-p "https://example.com/has space")
             (sy::%safe-http-url-p (format nil "https://example.com/a~%b"))
             (sy::%safe-http-url-p (format nil "https://example.com/a~Cb" #\Tab))
             (sy::%safe-http-url-p (format nil "https://example.com/a~Cb" #\Return))
             (sy::%safe-http-url-p (format nil "https://example.com/a~Cb" (code-char 0)))
             (sy::%safe-http-url-p (format nil "https://example.com/a~Cb" (code-char 127)))
             (sy::%safe-http-url-p (concatenate 'string "https://example.com/"
                                                (make-string 2040 :initial-element #\a))))))

  (let* ((parsed (generix.json:parse-json (fixture-source :artifacts)))
         (items (generix.json:json-records parsed "artifacts"))
         (decoded (loop for item across items collect (sy::decode-row :artifacts item)))
         (published (loop for row in decoded collect (sy::publish-row :artifacts row)))
         (rich-row (first published))
         (min-row (second published))
         (unsafe-row (third published))
         (rich-art (first rich-row))
         (min-art (first min-row))
         (unsafe-art (first unsafe-row)))
    (check "decode-row/publish-row populates sy-artifact URL/metadata slots and Link column cell"
      (and (typep rich-art 'sy:sy-artifact)
           (equal "https://switchyard.watson.lan:8712/artifacts/art-board/" (sy:sy-artifact-url rich-art))
           (equal "https://switchyard.watson.lan:8712/artifacts/art-board/download" (sy:sy-artifact-download-url rich-art))
           (equal "text/html" (sy:sy-artifact-content-type rich-art))
           (equal "board.html" (sy:sy-artifact-filename rich-art))
           (equal "Interactive fleet mockup" (sy:sy-artifact-notes rich-art))
           (equal "↗ Open" (sixth rich-row))
           (let ((fields (cdr (assoc :artifacts (sy::details rich-art)))))
             (and (equal "https://switchyard.watson.lan:8712/artifacts/art-board/"
                         (cdr (assoc "URL" fields :test #'string=)))
                  (equal "https://switchyard.watson.lan:8712/artifacts/art-board/download"
                         (cdr (assoc "Download" fields :test #'string=)))))))

    (check "Minimal fixture without URL degrades cleanly with NIL accessors and em-dash Link cell"
      (and (typep min-art 'sy:sy-artifact)
           (null (sy:sy-artifact-url min-art))
           (null (sy:sy-artifact-download-url min-art))
           (null (sy:sy-artifact-content-type min-art))
           (equal "legacy.png" (sy:sy-artifact-filename min-art))
           (null (sy:sy-artifact-notes min-art))
           (equal "—" (sixth min-row))))

    (check "Unsafe URLs in artifact JSON are stripped by validator"
      (and (typep unsafe-art 'sy:sy-artifact)
           (null (sy:sy-artifact-url unsafe-art))
           (null (sy:sy-artifact-download-url unsafe-art))
           (equal "—" (sixth unsafe-row))))

    (check "inspect-object on sy-artifact shows URL, Download and live [OPEN URL] chip"
      (let ((body (make-instance 'generix.apps::item-list)))
        (inspect-object rich-art body)
        (let ((texts (mapcar #'ui-label-text (ui-children body))))
          (and (find "[OPEN URL]" texts :test #'string=)
               (some (lambda (s) (and (search "URL" s) (search "art-board/" s))) texts)
               (some (lambda (s) (and (search "Download" s) (search "art-board/download" s))) texts)))))

    (check "open-switchyard-artifact presentation command is registered for sy-artifact"
      (member 'sy:open-switchyard-artifact
              (mapcar #'command-name (find-commands-for-type 'sy:sy-artifact))))

    (let ((opened nil))
      (let ((sy:*switchyard-open-url-fn* (lambda (u) (push u opened) (values t u))))
        (multiple-value-bind (ok1 u1) (sy:open-artifact-url rich-art)
          (multiple-value-bind (ok2 u2) (sy:open-artifact-url rich-art :download-p t)
            (multiple-value-bind (ok3 u3) (sy:open-artifact-url "https://example.org/spec")
              (multiple-value-bind (ok4 r4) (sy:open-artifact-url min-art)
                (multiple-value-bind (ok5 r5) (sy:open-artifact-url "javascript:alert(1)")
                  (check "open-artifact-url dispatches validated URLs and refuses missing/unsafe ones"
                    (and ok1 (equal u1 (sy:sy-artifact-url rich-art))
                         ok2 (equal u2 (sy:sy-artifact-download-url rich-art))
                         ok3 (equal u3 "https://example.org/spec")
                         (null ok4) (stringp r4)
                         (null ok5) (stringp r5)
                         (= 3 (length opened)))))))))))))

(defun %make-fake-executable (dir name &key (mode #o755))
  (let ((path (namestring (merge-pathnames name dir))))
    (with-open-file (out path :direction :output :if-exists :supersede)
      (format out "#!/bin/sh~%exit 0~%"))
    (sb-posix:chmod path mode)
    path))

(defun browser-launch-and-nyxt-tests (home)
  (let ((url "https://switchyard.watson.lan:8712/artifacts/art-board/"))
    ;; 1. Live Nyxt Unix socket detection even when nyxt-connected-p is NIL
    (let* ((sock-path (format nil "/tmp/gx-sy-nyxt-~D-~D.sock"
                              (sb-posix:getpid) (random 1000000)))
           (listener (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
      (unwind-protect
           (progn
             (ignore-errors (sb-posix:unlink sock-path))
             (sb-bsd-sockets:socket-bind listener sock-path)
             (sb-bsd-sockets:socket-listen listener 2)
             (check "%socket-exists-p detects real Unix domain sockets and rejects directories/missing paths"
               (and (sy::%socket-exists-p sock-path)
                    (not (sy::%socket-exists-p (namestring home)))
                    (not (sy::%socket-exists-p "/tmp/gx-sy-definitely-missing.sock"))))
             (let* ((transport-call nil)
                    (spawned nil)
                    (prev-status generix.nyxt-bridge::*status*)
                    (prev-job generix.nyxt-bridge::*job*)
                    (prev-queue generix.nyxt-bridge::*queue*)
                    (generix.firefox-bridge:*firefox-endpoint* nil)
                    (generix.firefox-bridge:*firefox-socket-path* "/tmp/gx-sy-missing-ff.sock")
                    (generix.firefox-bridge::*status* :offline)
                    (generix.nyxt-bridge:*nyxt-endpoint* nil)
                    (generix.nyxt-bridge:*nyxt-socket-path* sock-path)
                    (generix.nyxt-bridge:*nyxt-transport*
                      (lambda (ep op src)
                        (setf transport-call (list ep op src))
                        "(\"ok\")"))
                    (sy:*switchyard-spawn-fn*
                      (lambda (prog args) (setf spawned (list prog args)) t)))
               (unwind-protect
                    (progn
                      (setf generix.nyxt-bridge::*status* :initial
                            generix.nyxt-bridge::*job* nil
                            generix.nyxt-bridge::*queue* nil)
                      (check "%nyxt-bridge-reachable-p returns T for live Unix socket even when nyxt-connected-p is NIL"
                        (and (not (generix.nyxt-bridge:nyxt-connected-p))
                             (sy::%nyxt-bridge-reachable-p)))
                      (multiple-value-bind (ok out-url via) (sy:default-open-artifact-url url)
                        (loop repeat 200
                              until transport-call
                              do (sleep 0.005))
                        (check "default-open-artifact-url routes via nyxt-open-url when socket exists and returns via=\"Nyxt\""
                          (and ok
                               (equal out-url url)
                               (equal via "Nyxt")
                               (null spawned)
                               (equal sock-path (first transport-call))
                               (eq :open (second transport-call))
                               (search url (third transport-call))))))
                 (setf generix.nyxt-bridge::*status* prev-status
                       generix.nyxt-bridge::*job* prev-job
                       generix.nyxt-bridge::*queue* prev-queue))))
        (ignore-errors (sb-bsd-sockets:socket-close listener))
        (ignore-errors (sb-posix:unlink sock-path))))

    ;; 2. Browser resolution + /usr/bin/env WAYLAND_DISPLAY=... via build-desktop-env-args
    (let* ((bin-all (merge-pathnames "bin-all/" home))
           (bin-xdg (merge-pathnames "bin-xdg/" home))
           (dir-entry (merge-pathnames "dir-not-exec/" bin-all))
           (prev-disp (generix.session::session-display-name *session*)))
      (ensure-directories-exist bin-all)
      (ensure-directories-exist bin-xdg)
      (ensure-directories-exist dir-entry)
      (let ((nyxt-bin (%make-fake-executable bin-all "nyxt"))
            (xdg-bin (%make-fake-executable bin-all "xdg-open"))
            (ff-bin (%make-fake-executable bin-all "firefox"))
            (xdg-only-bin (%make-fake-executable bin-xdg "xdg-open"))
            (noexec-bin (%make-fake-executable bin-all "noexec" :mode #o644)))
        (declare (ignore xdg-bin noexec-bin))
        (unwind-protect
             (progn
               (setf (generix.session::session-display-name *session*) "wayland-test-9")
             (let ((generix.firefox-bridge:*firefox-endpoint* nil)
                   (generix.firefox-bridge:*firefox-socket-path* "/tmp/gx-sy-missing-ff.sock")
                   (generix.firefox-bridge::*status* :offline)
                   (generix.nyxt-bridge:*nyxt-endpoint* nil)
                   (generix.nyxt-bridge:*nyxt-socket-path* "/tmp/gx-sy-missing-nyxt.sock")
                   (generix.nyxt-bridge::*status* :offline))
               (check "%find-executable-on-path rejects directories and non-executable files"
                 (let ((sy::*switchyard-path-env* (namestring bin-all)))
                   (and (equal nyxt-bin (sy::%find-executable-on-path "nyxt"))
                        (null (sy::%find-executable-on-path "dir-not-exec"))
                        (null (sy::%find-executable-on-path "noexec")))))

               ;; Priority: firefox beats nyxt and xdg-open when $BROWSER is unset
               (let* ((spawned nil)
                      (sy::*switchyard-path-env* (namestring bin-all))
                      (sy::*switchyard-browser-env* nil)
                      (sy:*switchyard-browser-command* nil)
                      (sy:*switchyard-spawn-fn* (lambda (p a) (setf spawned (list p a)) t)))
                 (multiple-value-bind (ok out-url via) (sy:default-open-artifact-url url)
                   (check "default-open-artifact-url launches firefox via /usr/bin/env with WAYLAND_DISPLAY"
                     (and ok
                          (equal out-url url)
                          (equal via "firefox")
                          (equal "/usr/bin/env" (first spawned))
                          (member "WAYLAND_DISPLAY=wayland-test-9" (second spawned) :test #'string=)
                          (member "MOZ_ENABLE_WAYLAND=1" (second spawned) :test #'string=)
                          (equal (list ff-bin url) (last (second spawned) 2))))))

               ;; $BROWSER overrides default firefox (splitting first word when flags are present)
               (let* ((spawned nil)
                      (sy::*switchyard-path-env* (namestring bin-all))
                      (sy::*switchyard-browser-env* "nyxt --no-remote")
                      (sy:*switchyard-browser-command* nil)
                      (sy:*switchyard-spawn-fn* (lambda (p a) (setf spawned (list p a)) t)))
                 (multiple-value-bind (ok out-url via) (sy:default-open-artifact-url url)
                   (check "default-open-artifact-url honors $BROWSER ahead of default firefox with desktop Wayland env"
                     (and ok
                          (equal out-url url)
                          (equal via "nyxt")
                          (equal "/usr/bin/env" (first spawned))
                          (member "WAYLAND_DISPLAY=wayland-test-9" (second spawned) :test #'string=)
                          (equal (list nyxt-bin url) (last (second spawned) 2))))))

               ;; Fallback to xdg-open when firefox and $BROWSER are absent
               (let* ((spawned nil)
                      (sy::*switchyard-path-env* (namestring bin-xdg))
                      (sy::*switchyard-browser-env* nil)
                      (sy:*switchyard-browser-command* nil)
                      (sy:*switchyard-spawn-fn* (lambda (p a) (setf spawned (list p a)) t)))
                 (multiple-value-bind (ok out-url via) (sy:default-open-artifact-url url)
                   (check "default-open-artifact-url falls back to xdg-open with WAYLAND_DISPLAY env"
                     (and ok
                          (equal out-url url)
                          (equal via "xdg-open")
                          (equal "/usr/bin/env" (first spawned))
                          (equal (list xdg-only-bin url) (last (second spawned) 2))))))

               ;; Explicit *switchyard-browser-command* override (absolute path)
               (let* ((spawned nil)
                      (sy::*switchyard-path-env* (namestring bin-xdg))
                      (sy::*switchyard-browser-env* nil)
                      (sy:*switchyard-browser-command* ff-bin)
                      (sy:*switchyard-spawn-fn* (lambda (p a) (setf spawned (list p a)) t)))
                 (multiple-value-bind (ok out-url via) (sy:default-open-artifact-url url)
                   (check "default-open-artifact-url honors explicit *switchyard-browser-command* override"
                     (and ok
                          (equal out-url url)
                          (equal via "firefox")
                          (equal (list ff-bin url) (last (second spawned) 2))))))

               ;; Missing-browser actionable error message
               (let* ((spawned nil)
                      (sy::*switchyard-path-env* "")
                      (sy::*switchyard-browser-env* nil)
                      (sy:*switchyard-browser-command* nil)
                      (sy:*switchyard-spawn-fn* (lambda (p a) (setf spawned (list p a)) t)))
                 (multiple-value-bind (ok reason) (sy:default-open-artifact-url url)
                   (check "default-open-artifact-url returns explicit error when no browser binary exists"
                     (and (null ok)
                          (null spawned)
                          (equal "No browser found (install firefox, xdg-open, or set $BROWSER)" reason)))))))
        (setf (generix.session::session-display-name *session*) prev-disp))))))

;;; ---------------------------------------------------------------------------
;;; 2. Standalone Switchyard Desk Interactive Click & Link Bar Tests
;;; ---------------------------------------------------------------------------

(defun standalone-desk-tests ()
  (let* ((opened nil)
         (sy:*switchyard-source* #'fixture-source)
         (sy:*switchyard-open-url-fn* (lambda (u) (push u opened) (values t u)))
         (win (invoke-command 'sy:open-switchyard nil))
         (desk (native-window-app win))
         (tabs (sy::desk-tabs desk))
         (tables (sy::desk-tables desk))
         (art-table (fourth tables))
         (root (ui-app-root desk)))
    (unwind-protect
         (progn
           (session-sync-workspace *session* :force t)
           (until-refresh)
           (pump 4)
           (check "Artifact Link Bar is hidden on Hosts tab and shown on Artifacts tab"
             (let ((bar (find-id :artifact-link-bar root)))
               (and bar (not (ui-visible-p bar))
                    (progn (setf (ui-selected-index tabs) 3) (pump 3) t)
                    (ui-visible-p bar)
                    ;; Preserve Wave B tab-parent invariant
                    (eq (ui-parent art-table) (first (ui-active-children tabs))))))

           (check "Artifacts table carries Link column header and 3 artifact rows"
             (and (equal '("Artifact" "Project" "File" "Bytes" "Link")
                         (table-headers art-table))
                  (= 3 (length (ui-children art-table)))))

           (let ((row0 (first (ui-children art-table)))
                 (row1 (second (ui-children art-table)))
                 (open-btn (find-id :artifact-open-btn root))
                 (dl-btn (find-id :artifact-download-btn root))
                 (copy-btn (find-id :artifact-copy-btn root))
                 (ins-btn (find-id :artifact-inspect-btn root)))
             ;; Single-click column 0 selects row0 and populates Link Bar without opening yet
             (click-node win row0 272 0 12)
             (check "Single-click on artifact row populates Artifact Link Bar without immediately opening"
               (and (null opened)
                    (eq (ui-object row0) (ui-value art-table))
                    (ui-enabled-p open-btn)
                    (ui-button-primary-p open-btn)
                    (search "↗ https://switchyard.watson.lan:8712/artifacts/art-board/"
                            (ui-label-text open-btn))
                    (ui-enabled-p dl-btn)
                    (ui-enabled-p copy-btn)
                    (ui-enabled-p ins-btn)))

             ;; Clicking Open button invokes *switchyard-open-url-fn* with exact URL and updates status
             (click-node win open-btn)
             (check "Clicking Open link button opens exact artifact URL and updates desk status"
               (and (equal "https://switchyard.watson.lan:8712/artifacts/art-board/" (first opened))
                    (equal "Opened Fleet Design Board" (ui-label-text (sy::desk-status desk)))))

             ;; Clicking Download button opens exact download_url
             (click-node win dl-btn)
             (check "Clicking Download button opens exact artifact download_url"
               (equal "https://switchyard.watson.lan:8712/artifacts/art-board/download" (first opened)))

             ;; Clicking Copy URL copies URL and updates status to "Copied URL"
             (setf sy::*last-copied-artifact-url* nil)
             (click-node win copy-btn)
             (check "Clicking Copy URL copies artifact URL and updates desk status"
               (and (equal "https://switchyard.watson.lan:8712/artifacts/art-board/"
                           sy::*last-copied-artifact-url*)
                    (equal "Copied URL" (ui-label-text (sy::desk-status desk)))))

             ;; Clicking directly on the Link column cell opens URL immediately in one click
             (setf (sy::artifact-table-last-click-obj art-table) nil)
             (let* ((before-count (length opened))
                    (link-offset (sy::artifact-link-col-offset art-table (ui-w row0)))
                    (link-dx (+ link-offset (max 4 (floor (- (ui-w row0) link-offset) 2)))))
               (click-node win row0 272 0 link-dx)
               (check "Clicking directly on the Link column opens the artifact URL immediately"
                 (and (= (1+ before-count) (length opened))
                      (equal "https://switchyard.watson.lan:8712/artifacts/art-board/" (first opened)))))

             ;; Ctrl+click on column 0 opens URL immediately
             (setf (sy::artifact-table-last-click-obj art-table) nil)
             (let ((before-count (length opened)))
               (click-node win row0 272 #x04 12)
               (check "Ctrl+click on an artifact row opens the artifact URL immediately"
                 (= (1+ before-count) (length opened))))

             ;; Double-click on column 0 opens URL on second click only
             (setf (sy::artifact-table-last-click-obj art-table) nil)
             (let ((before-count (length opened)))
               (click-node win row0 272 0 12)
               (let ((after-first (length opened)))
                 (click-node win row0 272 0 12)
                 (check "Double-click on an artifact row opens the artifact URL on the second click"
                   (and (= before-count after-first)
                        (= (1+ before-count) (length opened))))))

             ;; Selecting missing-URL artifact disables Open/Download/Copy cleanly
             (click-node win row1 272 0 12)
             (check "Missing-URL artifact disables Open/Download/Copy buttons and shows 'No URL'"
               (and (eq (ui-object row1) (ui-value art-table))
                    (not (ui-enabled-p open-btn))
                    (not (ui-button-primary-p open-btn))
                    (equal "No URL" (ui-label-text open-btn))
                    (not (ui-enabled-p dl-btn))
                    (not (ui-enabled-p copy-btn))
                    (ui-enabled-p ins-btn)))

             ;; Clicking Inspect on row1 opens Inspector without error
             (click-node win ins-btn)
             (let ((ins-win (session-inspector-win *session*)))
               (check "Inspect button inspects the selected artifact"
                 (and ins-win (native-window-live-p ins-win)
                      (eq (ui-object row1) (generix.apps:inspector-app-target (native-window-app ins-win)))))
               (when (and ins-win (native-window-live-p ins-win))
                 (invoke-command 'close-window (window-entry ins-win))))))
      (when (and win (native-window-live-p win))
        (invoke-command 'close-window (window-entry win))
        (pump 3)))))

(defun drop-tab-and-commands-tests (home)
  (let* ((calls nil)
         (sample-file (merge-pathnames "sample-drop.bin" home)))
    (with-open-file (out sample-file :direction :output :if-exists :supersede)
      (write-string "drop-payload" out))
    (check "switchyard-package-self-check succeeds headlessly"
      (let ((res (sy:switchyard-package-self-check)))
        (and (getf res :ok)
             (eq :switchyard (getf res :app))
             (equal (sy:switchyard-package-version) (getf res :version)))))
    (check "%resolve-drop-payload resolves regular files, URLs, and Shelf items"
      (let ((shelf-item (generix.shelf:value-item "TEXT" "URL" "k" "https://example.org/from-shelf")))
        (and (equal (list :file (sb-ext:native-namestring (truename sample-file)))
                    (sy::%resolve-drop-payload sample-file))
             (equal (list :file (sb-ext:native-namestring (truename sample-file)))
                    (sy::%resolve-drop-payload (sb-ext:native-namestring sample-file)))
             (equal '(:text "https://example.org/hello")
                    (sy::%resolve-drop-payload "https://example.org/hello"))
             (equal '(:text "https://example.org/from-shelf")
                    (sy::%resolve-drop-payload shelf-item))
             (null (sy::%resolve-drop-payload home)))))
    (check "Drop presentation commands are registered for sy-drop"
      (let ((cmds (mapcar #'command-name (find-commands-for-type 'sy:sy-drop))))
        (and (member 'sy:save-switchyard-drop cmds)
             (member 'sy:copy-switchyard-drop cmds)
             (member 'sy:delete-switchyard-drop cmds))))
    (flet ((await-drop-op ()
             (loop repeat 400
                   do (sy:switchyard-workbench-poll)
                      (pump 1 0)
                   unless sy::*drop-op* return t
                   do (sleep 0.005)
                   finally (error "Switchyard Drop op timed out"))))
      (let* ((sy:*switchyard-source* #'fixture-source)
             (sy:*switchyard-drop-download-dir* (merge-pathnames "downloads/" home))
             (sy:*switchyard-drop-runner*
               (lambda (argv &key input)
                 (push (list argv input) calls)
                 (if (equal "cat" (second argv))
                     "https://example.org/notes"
                     "{\"ok\":true}")))
             (win (invoke-command 'sy:open-switchyard-drop nil))
             (desk (native-window-app win))
             (tabs (sy::desk-tabs desk))
             (drop-table (fifth (sy::desk-tables desk)))
             (root (ui-app-root desk)))
        (unwind-protect
             (progn
               (session-sync-workspace *session* :force t)
               (until-refresh)
               (pump 4)
               (check "open-switchyard-drop selects Drop tab and shows Drop action/quick bars"
                 (and (= 4 (ui-selected-index tabs))
                      (ui-visible-p (find-id :drop-action-bar root))
                      (ui-visible-p (find-id :drop-quick-bar root))
                      (not (ui-visible-p (find-id :artifact-link-bar root)))
                      (= 2 (length (ui-children drop-table)))))
               (let ((row0 (first (ui-children drop-table)))
                     (row1 (second (ui-children drop-table)))
                     (save-btn (find-id :drop-save-btn root))
                     (copy-btn (find-id :drop-copy-btn root))
                     (pin-btn (find-id :drop-pin-btn root))
                     (del-btn (find-id :drop-delete-btn root))
                     (input (find-id :drop-input root))
                     (send-btn (find-id :drop-send-btn root)))
                 ;; Select file drop row0
                 (click-node win row0 272 0 12)
                 (check "Selecting file Drop enables Save (primary), Copy URL, Pin and Delete"
                   (and (typep (ui-value drop-table) 'sy:sy-drop)
                        (ui-enabled-p save-btn)
                        (ui-button-primary-p save-btn)
                        (equal "Copy URL" (ui-label-text copy-btn))
                        (equal "Pin" (ui-label-text pin-btn))
                        (ui-enabled-p del-btn)))
                 ;; Save invokes switchyard drop pull <id> --out <dir> --force
                 (click-node win save-btn)
                 (await-drop-op)
                 (check "Clicking Save runs switchyard drop pull for selected Drop"
                   (equal (list "drop" "pull" "drop-file01" "--out"
                                (sb-ext:native-namestring (merge-pathnames "downloads/" home)) "--force")
                          (first (first calls))))
                 ;; Select text drop row1
                 (click-node win row1 272 0 12)
                 (check "Selecting pinned text Drop switches labels to Copy Text and Unpin"
                   (and (equal "Copy Text" (ui-label-text copy-btn))
                        (ui-button-primary-p copy-btn)
                        (equal "Unpin" (ui-label-text pin-btn))))
                 ;; Copy runs switchyard drop cat
                 (click-node win copy-btn)
                 (await-drop-op)
                 (check "Clicking Copy Text invokes switchyard drop cat"
                   (equal '("drop" "cat" "drop-text02") (first (first calls))))
                 ;; Quick Drop pushes text via stdin
                 (setf (ui-value input) "hello from desk")
                 (click-node win send-btn)
                 (await-drop-op)
                 (until-refresh)
                 (check "Quick Drop sends text via switchyard drop text - with stdin payload"
                   (and (equal '("drop" "text" "-") (first (first calls)))
                        (equal "hello from desk" (second (first calls)))
                        (equal "" (ui-value input))))
                 ;; send-to-switchyard-drop on a real file path pushes file
                 (invoke-command 'sy:send-to-switchyard-drop sample-file)
                 (await-drop-op)
                 (until-refresh)
                 (check "send-to-switchyard-drop pushes local file via switchyard drop push"
                   (equal (list "drop" "push" (sb-ext:native-namestring (truename sample-file)))
                          (first (first calls))))))
          (generix.notifications:dismiss-notification :all)
          (when (and win (native-window-live-p win))
            (invoke-command 'close-window (window-entry win))
            (pump 3)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Embedded Workbench View + 0 B Idle Allocation Gate
;;; ---------------------------------------------------------------------------

(defun embedded-view-and-idle-tests ()
  (let* ((opened nil)
         (sy:*switchyard-source* #'fixture-source)
         (sy:*switchyard-open-url-fn* (lambda (u) (push u opened) (values t u)))
         (win (invoke-command 'open-workbench nil))
         (root (ui-app-root (native-window-app win)))
         (original (copy-list (ui-children root)))
         (fleet (sy:make-switchyard-workbench-view)))
    (ui-rebuild-children root (list fleet))
    (unwind-protect
         (progn
           (session-sync-workspace *session* :force t)
           (until-refresh)
           (pump 4)
           (let* ((tabs (find-if (lambda (n) (typep n 'ui-tab-view)) (ui-children fleet)))
                  (art-table (and tabs (first (ui-children (fourth (ui-children tabs)))))))
             (setf (ui-selected-index tabs) 3)
             (pump 4)
             (let* ((row0 (first (ui-children art-table)))
                    (link-offset (sy::artifact-link-col-offset art-table (ui-w row0)))
                    (link-dx (+ link-offset (max 4 (floor (- (ui-w row0) link-offset) 2)))))
               (click-node win row0 272 0 link-dx)
               (check "Embedded make-switchyard-workbench-view supports direct clickable artifact links"
                 (and (ui-visible-p (find-id :artifact-link-bar fleet))
                      (equal "https://switchyard.watson.lan:8712/artifacts/art-board/" (first opened))))))
           ;; Strict 0 B idle allocation gate across 4,096 steady steps
           (generix.notifications:dismiss-notification :all)
           (generix.motion:motion-clear-all)
           (setf sy::*next-poll* most-positive-fixnum
                 (generix.session::next-widget-poll *session*) most-positive-fixnum)
           (let ((aq (find-package :generix.ai-quota)))
             (when aq
               (let ((sym (find-symbol "*NEXT-CHECK*" aq)))
                 (when (and sym (boundp sym)) (setf (symbol-value sym) most-positive-fixnum)))))
           (sleep 0.25)
           (pump 16 0)
           (dotimes (i 16)
             (sy:switchyard-workbench-badge)
             (sy:switchyard-workbench-poll)
             (session-step *session* :timeout-ms 0))
           (sb-ext:gc :full t)
           (when (fboundp 'sb-impl::run-pending-finalizers)
             (funcall 'sb-impl::run-pending-finalizers))
           (sb-ext:gc :full t)
           (sleep 0.05)
           (let ((paints (ui-paint-count root))
                 (uploads (ui-upload-count root))
                 (before (sb-ext:get-bytes-consed)))
             (dotimes (i 4096)
               (sy:switchyard-workbench-badge)
               (sy:switchyard-workbench-poll)
               (session-step *session* :timeout-ms 0))
             (let ((bytes (- (sb-ext:get-bytes-consed) before))
                   (dp (- (ui-paint-count root) paints))
                   (du (- (ui-upload-count root) uploads)))
               (check (format nil "Embedded Fleet Artifacts idle (4096 steps): ~D B (paints=+~D uploads=+~D)"
                              bytes dp du)
                 (and (zerop bytes) (zerop dp) (zerop du))))))
      (ui-rebuild-children root original)
      (sy::prune-embedded-desks-for-root root)
      (when (and win (native-window-live-p win))
        (invoke-command 'close-window (window-entry win))
        (pump 3)))))

;;; ---------------------------------------------------------------------------
;;; 4. Optional Headless wlroots Visual Capture (GENERIX_FLEET_CAPTURE=1)
;;; ---------------------------------------------------------------------------

(defun capture-fleet-artifacts-screenshot (capture-dir)
  (let* ((dir (uiop:ensure-directory-pathname capture-dir))
         (sy:*switchyard-source* #'fixture-source)
         (win (invoke-command 'sy:open-switchyard nil))
         (desk (native-window-app win))
         (tabs (sy::desk-tabs desk))
         (art-table (fourth (sy::desk-tables desk))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (session-sync-workspace *session* :force t)
           (until-refresh)
           (setf (ui-selected-index tabs) 3)
           (pump 6)
           (let ((row0 (first (ui-children art-table))))
             (when row0 (click-node win row0 272 0 12)))
           (pump 8)
           (let ((path (namestring (merge-pathnames "fleet-artifacts-links.png" dir))))
             (capture-session-png *session* path)
             (check (format nil "Captured headless wlroots screenshot ~A" path)
               (probe-file path))))
      (when (and win (native-window-live-p win))
        (invoke-command 'close-window (window-entry win))
        (pump 3)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Switchyard Desk & Clickable Artifact Links Suite")
  (with-temp-dir (home "switchyard-desk-home-" :in "build/")
    (let* ((capture-dir-env (sb-ext:posix-getenv "GENERIX_CAPTURE_DIR"))
           (capture-flag (equal "1" (sb-ext:posix-getenv "GENERIX_FLEET_CAPTURE")))
           (capture-dir (cond
                          ((and capture-dir-env (plusp (length capture-dir-env))) capture-dir-env)
                          (capture-flag "build/")
                          (t nil)))
           (capture-p (and capture-dir (probe-file "build/libhal_wlroots.so") t))
           (*real-output* capture-p)
           (wb:*notes-dir* (merge-pathnames "notes/" home))
           (wb:*notes-outbox-dir* (merge-pathnames "outbox/" home))
           (wb::*notes-cache-dir* (merge-pathnames "cache/" home))
           (wb:*workbench-pins-path* (merge-pathnames "pins.sexp" home))
           (wb:*workbench-state-path* (merge-pathnames "state.sexp" home))
           (wb::*workbench-pins-loaded-path* :unloaded)
           (wb:*switchyard-notes-provider* nil)
           (sy::*next-poll* most-positive-fixnum))
      (ensure-directories-exist wb:*notes-dir*)
      (ensure-directories-exist wb:*notes-outbox-dir*)
      (ensure-fonts-loaded)
      (url-and-model-tests)
      (let ((*session* (make-workspace-session
                         :library (if capture-p "build/libhal_wlroots.so" "build/libhal_mock.so")
                         :headless-p t :nested-p nil :width 1280 :height 800
                         :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect
             (progn
               (pump 4)
               (if capture-p
                   (capture-fleet-artifacts-screenshot capture-dir)
                   (progn
                     (browser-launch-and-nyxt-tests home)
                     (standalone-desk-tests)
                     (drop-tab-and-commands-tests home)
                     (embedded-view-and-idle-tests))))
          (ignore-errors (destroy-desktop-session *session*)))))))
