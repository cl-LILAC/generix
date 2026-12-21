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
                        "Could not read the station. Check the RNS version and configuration."))
        (make-sample :ports (map 'list #'decode-port (json:json-records data "interfaces"))
                     :routes (map 'list #'decode-route (json:json-records data "paths"))))))

(defun read-station ()
  (multiple-value-bind (out err code cut)
      (async:run-bounded-command (list (python-command) "-I" "-B" "-c" *snapshot-script*)
                                 :timeout 8 :output-limit (* 2 1024 1024) :error-limit 4096)
    (declare (ignore err))
    (cond (cut (values nil "Station response exceeded 2 MiB. No partial results loaded."))
          ((member code '(124 137)) (values nil "Station timed out. Check the shared instance and retry."))
          ((not (eql code 0)) (values nil "Cannot run the station reader. Check GENERIX_SIGNAL_PYTHON."))
          (t (decode-snapshot out)))))
