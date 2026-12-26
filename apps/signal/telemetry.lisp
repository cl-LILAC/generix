(in-package #:generix.signal)

;; Include the helper at compile time. A hot-loaded package and a relocated
;; desktop core must both use their own version, independent of the source tree.
(defmacro snapshot-script ()
  (uiop:read-file-string
   (merge-pathnames "snapshot.py" (or *compile-file-truename* *load-truename*))))

(defparameter *snapshot-script* (snapshot-script))

(defun python-command ()
  (let ((venv (merge-pathnames "venvs/reticulum/bin/python" (user-homedir-pathname))))
    (or (uiop:getenvp "GENERIX_SIGNAL_PYTHON")
        ;; Do not resolve the venv symlink to the system interpreter.
        (when (probe-file venv) (namestring venv))
        "python3")))

(defun rns-tool-command (tool-name)
  "Resolve RNS CLI TOOL-NAME (rnpath, rnprobe, rnsh) alongside PYTHON-COMMAND."
  (let* ((py (python-command))
         (slash (position #\/ py :from-end t)))
    (if slash
        (let ((sibling (concatenate 'string (subseq py 0 (1+ slash)) tool-name)))
          (if (probe-file sibling) sibling tool-name))
        tool-name)))

(defun rns-config-dir ()
  "Resolve the Reticulum configuration directory matching snapshot.py."
  (or (uiop:getenvp "GENERIX_SIGNAL_CONFIG")
      (dolist (dir (list "/etc/reticulum"
                         (namestring (merge-pathnames ".config/reticulum" (user-homedir-pathname)))))
        (when (probe-file (merge-pathnames "config" (uiop:ensure-directory-pathname dir)))
          (return dir)))
      (namestring (merge-pathnames ".reticulum" (user-homedir-pathname)))))

(defun rnsh-identity-path ()
  "Resolve the local rnsh client identity file path."
  (or (uiop:getenvp "GENERIX_SIGNAL_RNSH_IDENTITY")
      (namestring (merge-pathnames ".config/rnsh/identity" (user-homedir-pathname)))))

(defun text-field (record name &optional optional)
  (let ((s (json:json-field record name)))
    (unless (and optional (null s))
      (assert (and (stringp s) (<= 1 (length s) 512)))
      (substitute-if #\Space (lambda (ch) (< (char-code ch) 32)) s))))

(defun address-field (record name &optional optional)
  (let ((s (text-field record name optional)))
    (when s
      (assert (and (= (length s) 32) (every (lambda (ch) (digit-char-p ch 16)) s)))
      (string-downcase s))))

(defun number-field (record name &optional (type 'real))
  (let ((n (json:json-field record name)))
    (when (typep n type) n)))

(defun count-field (record name)
  (or (number-field record name '(unsigned-byte 64)) (error "Invalid counter")))

(defun timestamp (record name)
  (let ((n (number-field record name '(real 0 99999999999))))
    (when n (+ 2208988800 (floor n)))))

(defun decode-port (row)
  (let ((name (text-field row "name")) (status (json:json-field row "status")))
    (assert (member status '(t :false)))
    (make-port :id (or (text-field row "hash" t) name) :name name
               :label (or (text-field row "short_name" t) name)
               :type (text-field row "type") :online (eq status t)
               :rx (count-field row "rxb") :tx (count-field row "txb")
               :bitrate (number-field row "bitrate") :frequency (number-field row "frequency")
               :bandwidth (number-field row "bandwidth") :sf (number-field row "sf")
               :cr (number-field row "cr") :power (number-field row "txpower")
               :rssi (number-field row "rssi") :snr (number-field row "snr"))))

(defun decode-rf-metrics (row)
  (let* ((name (text-field row "name"))
         (id (or (text-field row "hash" t) name))
         (nf (number-field row "noise_floor"))
         (interf (number-field row "interference"))
         (air (number-field row "airtime_short"))
         (load (number-field row "channel_load_short"))
         (qual (number-field row "signal_quality"))
         (temp (number-field row "cpu_temp"))
         (bat (number-field row "battery_percent")))
    (when (or nf interf air load qual temp bat)
      (cons id (make-rf-metrics :id id
                                :noise-floor nf
                                :interference interf
                                :airtime-short air
                                :channel-load-short load
                                :signal-quality qual
                                :cpu-temp temp
                                :battery-percent bat)))))

(defun decode-route (row)
  (make-route :address (address-field row "hash") :hops (count-field row "hops")
              :interface (text-field row "interface")
              :interface-id (text-field row "interface_hash" t)
              :via (address-field row "via" t) :seen (timestamp row "timestamp")
              :expires (timestamp row "expires")))

(defun decode-snapshot (text)
  (let* ((data (json:parse-json text :reject-duplicates t))
         (problem (json:json-field data "error")))
    (if problem
        (values nil (or (second (assoc problem
                                  '(("missing" "RNS unavailable. Set GENERIX_SIGNAL_PYTHON to the Python executable in your Reticulum environment.")
                                    ("config" "No Reticulum config. Use a configured station or set GENERIX_SIGNAL_CONFIG to its config directory.")
                                    ("offline" "No shared instance. Start Sideband or rnsd on this host, then refresh.")
                                    ("sharing" "Instance sharing is disabled in the local Reticulum config.")
                                    ("access" "Status unavailable. Check the shared instance and local RPC access.")
                                    ("paths" "Path query failed. Check the shared instance, then refresh."))
                                  :test #'equal))
                        "Could not read the station. Check the RNS version and configuration.")
                nil)
        (let* ((iface-rows (json:json-records data "interfaces"))
               (ports (map 'list #'decode-port iface-rows))
               (rf-alist (remove nil (map 'list #'decode-rf-metrics iface-rows)))
               (routes (map 'list #'decode-route (json:json-records data "paths"))))
          (values (make-sample :ports ports :routes routes)
                  nil
                  rf-alist)))))

(defun read-station ()
  (multiple-value-bind (out err code cut)
      (async:run-bounded-command (list (python-command) "-I" "-B" "-c" *snapshot-script*)
                                 :timeout 8 :output-limit (* 2 1024 1024) :error-limit 4096)
    (declare (ignore err))
    (cond (cut (values nil "Station response exceeded 2 MiB. No partial results loaded." nil))
          ((member code '(124 137)) (values nil "Station timed out. Check the shared instance and retry." nil))
          ((not (eql code 0)) (values nil "Cannot run the station reader. Check GENERIX_SIGNAL_PYTHON." nil))
          (t (decode-snapshot out)))))

;;; ---------------------------------------------------------------------------
;;; Bounded active helpers (user-triggered only; never run automatically)
;;; ---------------------------------------------------------------------------

(defun clean-cli-lines (text)
  "Split CLI output into trimmed non-empty ASCII lines, stripping spinner carriage returns."
  (let ((lines nil)
        (cur (make-string-output-stream)))
    (loop for ch across (or text "") do
      (cond ((or (char= ch #\Newline) (char= ch #\Return))
             (let ((line (string-trim '(#\Space #\Tab) (get-output-stream-string cur))))
               (when (plusp (length line))
                 (push (substitute-if #\Space (lambda (c) (< (char-code c) 32)) line) lines))))
            (t (write-char ch cur))))
    (let ((tail (string-trim '(#\Space #\Tab) (get-output-stream-string cur))))
      (when (plusp (length tail))
        (push (substitute-if #\Space (lambda (c) (< (char-code c) 32)) tail) lines)))
    (nreverse lines)))

(defun extract-first-hash (text)
  "Extract the first 32-char hex hash from CLI output TEXT, or NIL."
  (let* ((s (or text ""))
         (len (length s)))
    (loop for i from 0 to (max -1 (- len 32))
          when (and (or (zerop i) (not (digit-char-p (char s (1- i)) 16)))
                    (or (= (+ i 32) len) (not (digit-char-p (char s (+ i 32)) 16)))
                    (every (lambda (ch) (digit-char-p ch 16)) (subseq s i (+ i 32))))
            do (return (string-downcase (subseq s i (+ i 32)))))))

(defun rnsd-user-service-available-p ()
  "Return T when a per-user cl-init socket and ~/.config/lilac/services.d/*rnsd*.lisp exist."
  (let* ((runtime (uiop:getenvp "XDG_RUNTIME_DIR"))
         (sock (and runtime (merge-pathnames "cl-init.sock" (uiop:ensure-directory-pathname runtime))))
         (svc-dir (merge-pathnames ".config/lilac/services.d/" (user-homedir-pathname))))
    (and sock (probe-file sock)
         (probe-file "/usr/local/bin/lilac-ctl")
         (uiop:directory-exists-p svc-dir)
         (not (null (find-if (lambda (p) (search "rnsd" (file-namestring p) :test #'char-equal))
                             (uiop:directory-files svc-dir)))))))

(defun parse-rnsd-service-state (text)
  "Parse State: line from `lilac-ctl --user service inspect rnsd`."
  (dolist (line (clean-cli-lines text) :unknown)
    (when (search "State:" line :test #'char-equal)
      (cond ((search "running" line :test #'char-equal) (return :running))
            ((search "starting" line :test #'char-equal) (return :starting))
            ((search "stopped" line :test #'char-equal) (return :stopped))
            ((search "failed" line :test #'char-equal) (return :failed))))))

(defun control-rnsd-service (action)
  "Inspect, start, or stop the user cl-init :rnsd service. Returns an ACTION-REPORT."
  (let* ((subcmd (ecase action
                   (:inspect "inspect")
                   (:start "start")
                   (:stop "stop")))
         (argv (list "/usr/local/bin/lilac-ctl" "--user" "service" subcmd "rnsd")))
    (multiple-value-bind (out err code cut)
        (async:run-bounded-command argv :timeout 10 :output-limit 32768 :error-limit 4096)
      (declare (ignore cut))
      (let* ((state (parse-rnsd-service-state out))
             (ok (eql code 0))
             (summary (cond ((not ok) (format nil "Radio service ~A failed (exit ~A)." subcmd code))
                            ((eq action :start) "Started user rnsd radio service.")
                            ((eq action :stop) "Stopped user rnsd radio service.")
                            (t (format nil "User rnsd service is ~(~A~)." state))))
             (detail (or (car (last (clean-cli-lines (if ok out err)))) "")))
        (when (and ok (eq action :start))
          ;; Give rnsd a moment to open USB serial and bind its shared RPC socket.
          (sleep 2.5))
        (make-action-report :kind :service :target subcmd :ok ok
                            :summary summary :detail detail)))))

(defun parse-rnpath-output (hash out err code)
  "Summarize rnpath output for HASH into an ACTION-REPORT."
  (let* ((lines (clean-cli-lines (concatenate 'string (or out "") (string #\Newline) (or err ""))))
         (found (find-if (lambda (l) (search "Path found" l :test #'char-equal)) lines))
         (missing (find-if (lambda (l) (or (search "Path not found" l :test #'char-equal)
                                           (search "not found" l :test #'char-equal)))
                           lines)))
    (cond (found
           (make-action-report :kind :find-route :target hash :ok t
                               :summary "Route found" :detail found))
          ((member code '(124 137))
           (make-action-report :kind :find-route :target hash :ok nil
                               :summary "Route lookup timed out"
                               :detail "No reply before the 20s limit. Check radio parameters and range."))
          (missing
           (make-action-report :kind :find-route :target hash :ok nil
                               :summary "No route found" :detail missing))
          ((eql code 0)
           (make-action-report :kind :find-route :target hash :ok t
                               :summary "Path lookup finished"
                               :detail (or (car (last lines)) "Refresh to inspect updated paths.")))
          (t
           (make-action-report :kind :find-route :target hash :ok nil
                               :summary "Route lookup failed"
                               :detail (or (car (last lines)) "Check that rnsd is running."))))))

(defun request-route (hash)
  "Actively request a Reticulum route for 32-hex HASH via rnpath."
  (let ((h (normalize-hash hash)))
    (unless h
      (return-from request-route
        (make-action-report :kind :find-route :target hash :ok nil
                            :summary "Invalid destination hash"
                            :detail "Enter a 32-character hexadecimal Reticulum destination hash.")))
    (multiple-value-bind (out err code cut)
        (async:run-bounded-command
         (list (rns-tool-command "rnpath") "--config" (rns-config-dir) "-w" "15" h)
         :timeout 22 :output-limit 32768 :error-limit 4096)
      (declare (ignore cut))
      (parse-rnpath-output h out err code))))

(defun parse-rnprobe-output (hash out err code)
  "Summarize rnprobe output for HASH into an ACTION-REPORT."
  (let* ((lines (clean-cli-lines (concatenate 'string (or out "") (string #\Newline) (or err ""))))
         (rtt (find-if (lambda (l) (search "Round-trip time" l :test #'char-equal)) lines))
         (valid (find-if (lambda (l) (search "Valid reply" l :test #'char-equal)) lines))
         (loss (find-if (lambda (l) (search "packet loss" l :test #'char-equal)) lines)))
    (cond ((or rtt valid)
           (make-action-report :kind :probe :target hash :ok t
                               :summary "Probe reply received"
                               :detail (or rtt valid)))
          ((member code '(124 137))
           (make-action-report :kind :probe :target hash :ok nil
                               :summary "Probe timed out"
                               :detail "No reply before the 25s limit. Peer may be out of range or probe replies disabled."))
          (t
           (make-action-report :kind :probe :target hash :ok nil
                               :summary "No probe reply"
                               :detail (or loss (car (last lines))
                                           "No probe reply received. Target may not have respond_to_probes enabled."))))))

(defun probe-destination (hash)
  "Send one bounded rnprobe request to HASH and return an ACTION-REPORT."
  (let ((h (normalize-hash hash)))
    (unless h
      (return-from probe-destination
        (make-action-report :kind :probe :target hash :ok nil
                            :summary "Invalid probe hash"
                            :detail "Enter a 32-character hexadecimal Reticulum probe destination hash.")))
    (multiple-value-bind (out err code cut)
        (async:run-bounded-command
         (list (rns-tool-command "rnprobe") "--config" (rns-config-dir)
               "-n" "1" "-t" "20" "rnstransport.probe" h)
         :timeout 26 :output-limit 32768 :error-limit 4096)
      (declare (ignore cut))
      (parse-rnprobe-output h out err code))))

(defun read-local-rnsh-identity ()
  "Read (or inspect) the local rnsh client identity hash via `rnsh -p`."
  (let ((id-path (rnsh-identity-path)))
    (multiple-value-bind (out err code cut)
        (async:run-bounded-command
         (list (rns-tool-command "rnsh") "--rnsconfig" (rns-config-dir)
               "--identity" id-path "-p")
         :timeout 10 :output-limit 16384 :error-limit 4096)
      (declare (ignore cut))
      (let* ((combined (concatenate 'string (or out "") (string #\Newline) (or err "")))
             (hash (extract-first-hash combined)))
        (if hash
            (make-action-report :kind :identity :target hash :ok t
                                :summary (format nil "Local rnsh ID: ~A" hash)
                                :detail (format nil "Allow this hash on the remote host (e.g. rnsh-allow ~A). Key file: ~A"
                                                hash id-path))
            (make-action-report :kind :identity :target nil :ok nil
                                :summary "Could not read local rnsh identity"
                                :detail (or (car (last (clean-cli-lines combined)))
                                            (format nil "rnsh exited ~A" code))))))))

(defun build-rnsh-argv (hash)
  "Build the exact argv list for launching an interactive rnsh 1.6+ shell to HASH."
  (let ((h (normalize-hash hash)))
    (assert h () "Invalid Reticulum destination hash for rnsh: ~S" hash)
    (list (rns-tool-command "rnsh")
          "--rnsconfig" (rns-config-dir)
          "--identity" (rnsh-identity-path)
          "-w" "30"
          h)))

(defun default-shell-launcher (hash label argv)
  "Open a native Generix PTY terminal window running rnsh ARGV."
  (let ((eng (and session:*active-session*
                  (session:session-engine session:*active-session*))))
    (unless eng
      (error "No active Generix desktop engine available to open terminal"))
    (term:launch-native-terminal
     eng
     :title (format nil "Signal Shell - ~A" (or label (short-hash hash)))
     :app-id "generix-signal-rnsh"
     :argv argv
     :auto-close-p nil)))
