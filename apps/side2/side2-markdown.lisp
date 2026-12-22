;;;; User-initiated remote Markdown previews. Never run SSH while scanning a
;;;; transcript, laying out a card or pointing at a terminal.
(in-package #:generix.side2-ui)

(defconstant +markdown-byte-limit+ 1048576)
(defvar *markdown-ssh* "ssh")
(defvar *markdown-fetches* nil)

(defparameter *markdown-read-command*
  ;; SSH joins its command arguments for the login shell. Keep this command
  ;; constant and send both untrusted strings over stdin, even for spaces,
  ;; quotes, shell metacharacters and leading dashes. Read one byte past the
  ;; cap so a long file can never look like a complete preview.
  (format nil "sh -c '
IFS= read -r file || exit 2
IFS= read -r dir || exit 2
case \"$file\" in
  /*) ;;
  \"~~/\"*) file=\"$HOME/${file#??}\" ;;
  *) file=\"$dir/$file\" ;;
esac
[ -f \"$file\" ] && [ -r \"$file\" ] || exit 3
exec head -c ~D -- \"$file\"
'" (1+ +markdown-byte-limit+)))

(defun %markdown-input (origin path)
  (unless (valid-ssh-host-p (markdown-origin-host origin))
    (error "This SIDE2 peer has no usable SSH destination."))
  (unless (and (<= 1 (length path) 4096) (%markdown-path-p path)
               (not (some #'%link-control-p path)))
    (error "Invalid remote Markdown path."))
  (let ((dir (if (or (uiop:string-prefix-p "/" path) (uiop:string-prefix-p "~/" path))
                 "/" (namestring (or (markdown-origin-directory origin) "")))))
    (unless (and (<= 1 (length dir) 4096) (char= #\/ (char dir 0))
                 (not (some #'%link-control-p dir)))
      (error "A relative link needs the remote terminal's working directory."))
    (format nil "~A~%~A~%" path dir)))

(defun %read-markdown-copy (bytes)
  "Decode a private, anonymous temporary file. The preview never owns a save path."
  (when (find 0 bytes) (error "The remote file contains binary data."))
  (multiple-value-bind (fd name)
      (sb-posix:mkstemp (namestring (merge-pathnames "side2-md-XXXXXX" (uiop:temporary-directory))))
    (with-open-stream (stream (sb-sys:make-fd-stream fd :input t :output t :element-type :default
                                                      :external-format :utf-8 :auto-close t))
      ;; Remove the directory entry before writing any content, including on
      ;; errors, rapid close, or a desktop restart during the preview.
      (sb-posix:unlink name)
      (write-sequence bytes stream)
      (finish-output stream)
      (file-position stream 0)
      (handler-case (uiop:slurp-stream-string stream)
        (sb-int:stream-decoding-error () (error "The remote file is not valid UTF-8."))))))

(defun %fetch-markdown (ssh host input path line col)
  "Worker only. Validate the complete reply before handing an editor buffer to the UI."
  (multiple-value-bind (out err status truncated)
      (generix.async:run-bounded-command
       (list ssh "-T" "-o" "BatchMode=yes" "-o" "ConnectTimeout=5"
             "-o" "StrictHostKeyChecking=yes" "-o" "ClearAllForwardings=yes"
             "-o" "ForwardAgent=no" "-o" "ForwardX11=no" "--" host *markdown-read-command*)
       ;; OpenSSH prepends "exec" to ProxyCommand. The desktop's interactive
       ;; shell need not understand that POSIX shell builtin.
       :extra-env '(("SHELL" . "/bin/sh"))
       :input input :timeout 10 :binary-output t :output-limit +markdown-byte-limit+ :error-limit 2048)
    (declare (ignore err))
    (case status
      (0 nil)
      (3 (error "No readable regular file at that path on ~A." host))
      ((124 137) (error "Timed out reading Markdown from ~A." host))
      (otherwise (error "Could not read Markdown from ~A (SSH exit ~D)." host status)))
    (when truncated (error "Remote Markdown previews are limited to 1 MiB."))
    (let* ((buffer (generix.editor:make-editor-buffer
                    :name path :text (%read-markdown-copy out) :syntax :plain
                    :save-check (lambda (file original)
                                  (declare (ignore file original))
                                  (error "Remote Markdown previews are read-only."))))
           (lines (generix.editor:buffer-lines buffer))
           (row (max 0 (min (1- (or line 1)) (1- (length lines))))))
      (setf (generix.editor:buffer-cursor-line buffer) row
            (generix.editor:buffer-cursor-col buffer)
            (max 0 (min (1- (or col 1)) (length (aref lines row)))))
      buffer)))

(defun %open-remote-markdown (origin path line col)
  "Open immediately, then populate only this preview if it is still alive."
  (when (>= (length *markdown-fetches*) 3)
    (error "Three previews are already loading. Try again in a moment."))
  (let* ((session (or generix.session:*active-session* (error "No active desktop.")))
         (engine (generix.session:session-engine session))
         (input (%markdown-input origin path))
         (host (markdown-origin-host origin))
         (ssh *markdown-ssh*)
         (title (format nil "SIDE2  ~A  ~A  [read-only]" host (display-text path 120)))
         (app (make-instance 'ui-window-app :title title))
         (view (make-instance 'generix.editor:ui-editor-view
                              :buffer (generix.editor:make-editor-buffer
                                       :text "Loading remote Markdown..." :syntax :plain)
                              :read-only-p t))
         (channel (generix.async:make-async-channel)))
    (ui-attach (ui-app-root app) view)
    (ui-focus (ui-app-root app) view)
    (let ((win (make-native-lisp-window engine app :title title :app-id "side2-markdown")))
      (push win (generix.session:session-native-windows session))
      (generix.session::%mark-all-native-dirty session)
      (generix.session:reveal-window win)
      (generix.async:submit-async-job (lambda () (%fetch-markdown ssh host input path line col))
                                      :name "SIDE2 Markdown" :channel channel)
      (push channel *markdown-fetches*)
      (generix.session:register-session-poller
       channel
       (lambda (current)
         (let ((reply (first (generix.async:channel-drain channel))))
           (when reply
             (generix.session:unregister-session-poller channel)
             (setf *markdown-fetches* (delete channel *markdown-fetches*))
             (when (and (eq current session) (native-window-live-p win))
               (setf (generix.editor:editor-view-buffer view)
                     (if (eq :ok (first reply)) (second reply)
                         (generix.editor:make-editor-buffer
                          :text (format nil "Could not open link. ~A" (second reply)) :syntax :plain)))
               (generix.editor::ev-reveal-cursor view))))))
      win)))
