;;;; Signal keeps observations separate from inferences about a delivery.
(defpackage #:generix.signal
  (:use #:cl #:generix.protocol #:generix.ui)
  (:shadow #:signal)
  (:local-nicknames (#:json #:generix.json) (#:async #:generix.async)
                    (#:win #:generix.windows) (#:session #:generix.session)
                    (#:term #:generix.terminal))
  (:export #:open-signal #:signal-package-version #:signal-package-self-check))
(in-package #:generix.signal)

;; Preserve v0.1.0 defstruct layouts verbatim so Tier 2 hot-loading into an
;; existing desktop generation never redefines structure slots incompatibly.
(defstruct port id name label type online rx tx bitrate frequency bandwidth power sf cr rssi snr)
(defstruct route address interface interface-id hops via seen expires)
(defstruct sample (time (get-universal-time)) ports routes)

;; New v0.2.0 structures for RF telemetry, saved peers, and active diagnostics.
(defstruct rf-metrics
  id noise-floor interference airtime-short channel-load-short
  signal-quality cpu-temp battery-percent)

(defstruct peer-bookmark
  name hash (kind :rnsh) probe-hash)

(defstruct action-report
  kind target ok summary detail (time (get-universal-time)))

(defparameter *peer-kinds* '(:rnsh :probe :lxmf :peer))

(defun normalize-hash (text)
  "Normalize TEXT to a 32-character lowercase hex Reticulum hash, or return NIL."
  (when (stringp text)
    (let ((clean (string-trim '(#\Space #\Tab #\Newline #\Return #\< #\>) text)))
      (when (and (= (length clean) 32)
                 (every (lambda (ch) (digit-char-p ch 16)) clean))
        (string-downcase clean)))))

(defun valid-hash-p (text)
  "Return T when TEXT is a valid 32-character Reticulum hex hash."
  (not (null (normalize-hash text))))

(defun short-hash (hash)
  "Return an 8-character prefix of HASH when long enough."
  (if (and (stringp hash) (>= (length hash) 8))
      (subseq hash 0 8)
      (or hash "")))

(defun sanitize-label (text &optional (max-len 64))
  "Collapse control characters and trim TEXT for single-line UI display."
  (let* ((raw (if (stringp text) text ""))
         (clean (string-trim '(#\Space #\Tab #\Newline #\Return)
                             (substitute-if #\Space (lambda (ch) (< (char-code ch) 32)) raw))))
    (if (> (length clean) max-len)
        (subseq clean 0 max-len)
        clean)))

(defun normalize-peer-kind (kind)
  "Normalize KIND to a valid keyword in *PEER-KINDS*."
  (if (member kind *peer-kinds* :test #'eq) kind :peer))

(defun peer-kind-label (kind)
  "Return a short ASCII label for peer bookmark KIND."
  (case kind
    (:rnsh "Shell")
    (:probe "Probe")
    (:lxmf "LXMF")
    (t "Peer")))

(defun port-by-id (sample id)
  (when sample (find id (sample-ports sample) :key #'port-id :test #'equal)))

(defun radio-p (port)
  (search "RNode" (port-type port)))

(defun route-port (sample route)
  ;; Never match a reused display name when the instance supplied an ID.
  (if (route-interface-id route)
      (port-by-id sample (route-interface-id route))
      (find (route-interface route) (sample-ports sample) :key #'port-name :test #'equal)))

(defun expired-p (sample route)
  (and (route-expires route) (<= (route-expires route) (sample-time sample))))

(defun continuous-p (new old)
  (and new old (equal (port-id new) (port-id old))
       (equal (port-type new) (port-type old))
       (>= (port-rx new) (port-rx old)) (>= (port-tx new) (port-tx old))))

(defun traffic-series (id history)
  "Return paired RX/TX byte differences, oldest first. Stop at the first gap."
  (let (rx tx)
    (loop for (a b) on history while b
          for new = (port-by-id a id) for old = (port-by-id b id)
          while (continuous-p new old)
          do (push (- (port-rx new) (port-rx old)) rx)
             (push (- (port-tx new) (port-tx old)) tx))
    (values (coerce rx 'vector) (coerce tx 'vector))))

(defun clock-text (time)
  (multiple-value-bind (sec min hour) (decode-universal-time time)
    (format nil "~2,'0D:~2,'0D:~2,'0D" hour min sec)))

(defun scaled-frequency (value divisor)
  (let ((n (/ value divisor)))
    (if (= n (round n)) (princ-to-string (round n))
        (string-right-trim "0" (format nil "~,6F" n)))))

(defun radio-details (port)
  (with-output-to-string (s)
    (when (port-frequency port) (format s "~A MHz   " (scaled-frequency (port-frequency port) 1000000)))
    (when (port-bandwidth port) (format s "~A kHz   " (scaled-frequency (port-bandwidth port) 1000)))
    (when (port-sf port) (format s "SF ~D   " (port-sf port)))
    (when (port-cr port) (format s "CR 4/~D   " (port-cr port)))
    (when (port-power port) (format s "~D dBm   " (port-power port)))
    (when (port-rssi port) (format s "RSSI ~A dBm   " (port-rssi port)))
    (when (port-snr port) (format s "SNR ~A dB" (port-snr port)))))

(defun rf-health-details (rf)
  "Format RF-METRICS into a crisp single-line ASCII telemetry summary."
  (when rf
    (string-trim
     '(#\Space)
     (with-output-to-string (s)
       (when (rf-metrics-noise-floor rf)
         (format s "Noise ~D dBm   " (round (rf-metrics-noise-floor rf))))
       (when (rf-metrics-airtime-short rf)
         (format s "Air ~,1F%   " (rf-metrics-airtime-short rf)))
       (when (rf-metrics-channel-load-short rf)
         (format s "Load ~,1F%   " (rf-metrics-channel-load-short rf)))
       (when (rf-metrics-signal-quality rf)
         (format s "Qual ~D%   " (round (rf-metrics-signal-quality rf))))
       (when (rf-metrics-cpu-temp rf)
         (format s "~DC   " (round (rf-metrics-cpu-temp rf))))
       (when (rf-metrics-battery-percent rf)
         (format s "Bat ~D%" (round (rf-metrics-battery-percent rf))))))))

(defun rf-interference-badge-text (rf)
  "Return a warning badge string when RF-METRICS reports interference."
  (when (and rf (rf-metrics-interference rf))
    (format nil "INTERF ~D dBm" (round (rf-metrics-interference rf)))))

(defun find-peer (peers hash)
  "Find a PEER-BOOKMARK matching HASH (or whose probe-hash matches HASH)."
  (let ((h (normalize-hash hash)))
    (when h
      (or (find h peers :key #'peer-bookmark-hash :test #'equal)
          (find h peers :key #'peer-bookmark-probe-hash :test #'equal)))))

(defun peer-display-name (peers hash)
  "Return the saved label for HASH when bookmarked, or NIL."
  (let ((peer (find-peer peers hash)))
    (when peer
      (if (equal (normalize-hash hash) (peer-bookmark-probe-hash peer))
          (format nil "~A (probe)" (peer-bookmark-name peer))
          (peer-bookmark-name peer)))))

(defun peer-probe-target (peer hash)
  "Choose the best destination hash to probe for PEER / HASH."
  (or (and peer (normalize-hash (peer-bookmark-probe-hash peer)))
      (and peer (normalize-hash (peer-bookmark-hash peer)))
      (normalize-hash hash)))

(defun signal-peers-path ()
  "Return the path to the user's saved Generix Signal peer bookmarks file."
  (let ((xdg (uiop:getenvp "XDG_CONFIG_HOME")))
    (merge-pathnames
     "generix/signal-peers.sexp"
     (if xdg
         (uiop:ensure-directory-pathname xdg)
         (merge-pathnames ".config/" (user-homedir-pathname))))))

(defun parse-peer-forms (forms)
  "Decode a pure-data list of peer plists into PEER-BOOKMARK structures."
  (let (out)
    (when (listp forms)
      (dolist (entry forms)
        (when (and (listp entry) (evenp (length entry)))
          (let* ((name (sanitize-label (getf entry :name)))
                 (hash (normalize-hash (getf entry :hash)))
                 (kind (normalize-peer-kind (getf entry :kind)))
                 (probe (normalize-hash (getf entry :probe-hash))))
            (when (and (plusp (length name)) hash
                       (not (find hash out :key #'peer-bookmark-hash :test #'equal)))
              (push (make-peer-bookmark :name name :hash hash :kind kind :probe-hash probe)
                    out))))))
    (nreverse out)))

(defun load-signal-peers (&optional (path (signal-peers-path)))
  "Load saved peer bookmarks from PATH using *READ-EVAL* NIL."
  (if (and path (probe-file path))
      (handler-case
          (with-open-file (in path :direction :input)
            (let ((*read-eval* nil))
              (parse-peer-forms (read in nil nil))))
        (error () nil))
      nil))

(defun save-signal-peers (peers &optional (path (signal-peers-path)))
  "Atomically persist PEERS as pure-data s-expressions at PATH."
  (when path
    (ensure-directories-exist path)
    (let ((tmp (merge-pathnames (format nil ".signal-peers-~D.tmp" (get-universal-time))
                                (uiop:pathname-directory-pathname path)))
          (forms (loop for p in peers
                       collect (append (list :name (sanitize-label (peer-bookmark-name p))
                                             :hash (normalize-hash (peer-bookmark-hash p))
                                             :kind (normalize-peer-kind (peer-bookmark-kind p)))
                                       (when (normalize-hash (peer-bookmark-probe-hash p))
                                         (list :probe-hash (normalize-hash (peer-bookmark-probe-hash p))))))))
      (with-open-file (out tmp :direction :output :if-exists :supersede)
        (with-standard-io-syntax
          (let ((*print-readably* nil)
                (*print-pretty* t)
                (*print-case* :downcase)
                (*package* (find-package :generix.signal)))
            (format out ";; Generix Signal saved Reticulum peers (pure data, *read-eval* nil)~%")
            (write forms :stream out)
            (terpri out))))
      (rename-file tmp path)
      t)))

(defun upsert-signal-peer (peers peer)
  "Insert or update PEER in PEERS (matched by hash) and return the new list."
  (let* ((h (normalize-hash (peer-bookmark-hash peer)))
         (clean (make-peer-bookmark :name (sanitize-label (peer-bookmark-name peer))
                                    :hash h
                                    :kind (normalize-peer-kind (peer-bookmark-kind peer))
                                    :probe-hash (normalize-hash (peer-bookmark-probe-hash peer))))
         (replaced nil)
         (updated (loop for p in peers
                        if (equal (peer-bookmark-hash p) h)
                          do (setf replaced t) and collect clean
                        else collect p)))
    (if replaced updated (append updated (list clean)))))

(defun remove-signal-peer (peers hash)
  "Remove any peer matching HASH from PEERS."
  (let ((h (normalize-hash hash)))
    (remove h peers :key #'peer-bookmark-hash :test #'equal)))

(defun example-sample (mode index now)
  "Simulated observations. Only the test destination changes its path."
  (let* ((test (plusp index))
         ;; The first eight readings vary in size. Each manual sample then
         ;; adds one announce to the selected link.
         (received (if (< index 9) (aref #(0 187 275 275 650 650 741 985 1172) index)
                       (+ 1172 (* 187 (- index 8)))))
         (sent (aref #(0 0 42 42 42 155 155 224 224) (min 8 index)))
         (rf (eq mode :radio))
         (lan (eq mode :lan))
         (radio (make-port :id "rf" :name "RNodeInterface[Field radio]" :label "Field radio"
                           :type "RNodeInterface" :online t :frequency 915000000 :sf 9
                           :cr 5 :bandwidth 125000 :power 20 :bitrate 1758
                           :rssi (when rf -30) :snr (when rf 12.0)
                           :rx (if rf received 0) :tx (+ 64 (if rf sent 0))))
         (local (make-port :id "lan" :name "AutoInterface[Local network]" :label "Local network"
                           :type "AutoInterface" :online t
                           :rx (+ 8256 (if lan received 0)) :tx (+ 1600 (if lan sent 0))))
         (via (if rf radio local)))
    (make-sample
     :time now :ports (list radio local)
     :routes
     (cons (make-route :address "9ed1b074243a9facfc1244cc54b7150e"
                       :interface (port-name local) :interface-id "lan" :hops 2
                       :via "84edd5823196aaaf3845b22b16366f44" :seen (- now 450))
           (when (and test (or rf lan))
             (list (make-route :address "ad80d012ab01cdef30984ae2dbeed801"
                               :interface (port-name via) :interface-id (port-id via)
                               :hops 1 :seen now :expires (+ now 900))))))))

(defun example-rf-metrics (mode)
  "Simulated RF health alist corresponding to EXAMPLE-SAMPLE."
  (list (cons "rf"
              (make-rf-metrics :id "rf"
                               :noise-floor -112
                               :interference (when (eq mode :quiet) -71)
                               :airtime-short (if (eq mode :radio) 2.4 0.0)
                               :channel-load-short (if (eq mode :radio) 3.1 0.2)
                               :signal-quality (when (eq mode :radio) 100.0)
                               :cpu-temp 54
                               :battery-percent 100))))

(defun signal-package-version ()
  "Return the semantic version of the Generix Signal package."
  "0.2.0")

(defun signal-package-self-check ()
  "Check counter, RF health, bookmark and path attribution without invoking Python or contacting a station."
  (let* ((now (get-universal-time))
         (base (example-sample :lan 0 (1- now)))
         (s (example-sample :lan 1 now))
         (peer (make-peer-bookmark :name "Home bridge"
                                   :hash "a772b7c74fc215b654cbb5e49906c1a6"
                                   :kind :rnsh
                                   :probe-hash "2e1d5aa1b7274d74d6111c7f6080dba3"))
         (peers (upsert-signal-peer nil peer))
         (rf (cdr (assoc "rf" (example-rf-metrics :quiet) :test #'equal))))
    (assert (equalp #(0) (traffic-series "rf" (list s base))))
    (assert (equalp #(187) (traffic-series "lan" (list s base))))
    (assert (eq (route-port s (second (sample-routes s))) (second (sample-ports s))))
    (assert (equal "a772b7c74fc215b654cbb5e49906c1a6"
                   (normalize-hash " <A772B7C74FC215B654CBB5E49906C1A6> ")))
    (assert (null (normalize-hash "not-a-hash")))
    (assert (equal "Home bridge" (peer-display-name peers (peer-bookmark-hash peer))))
    (assert (equal "2e1d5aa1b7274d74d6111c7f6080dba3" (peer-probe-target peer nil)))
    (assert (search "Noise -112 dBm" (rf-health-details rf)))
    (assert (search "INTERF -71 dBm" (rf-interference-badge-text rf)))
    (list :ok t :app :signal :version (signal-package-version))))
