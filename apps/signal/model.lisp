;;;; Signal keeps observations separate from inferences about a delivery.
(defpackage #:generix.signal
  (:use #:cl #:generix.protocol #:generix.ui)
  (:shadow #:signal)
  (:local-nicknames (#:json #:generix.json) (#:async #:generix.async)
                    (#:win #:generix.windows) (#:session #:generix.session))
  (:export #:open-signal #:signal-package-version #:signal-package-self-check))
(in-package #:generix.signal)

(defstruct port id name label type online rx tx bitrate frequency bandwidth power sf cr rssi snr)
(defstruct route address interface interface-id hops via seen expires)
(defstruct sample (time (get-universal-time)) ports routes)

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
                           :type "RNodeInterface" :online t :frequency 915000000 :sf 8
                           :cr 5 :bandwidth 500000 :power 14 :bitrate 12500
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

(defun signal-package-version ()
  "Return the semantic version of the Generix Signal package."
  "0.1.0")

(defun signal-package-self-check ()
  "Check counter and path attribution without invoking Python or contacting a station."
  (let* ((now (get-universal-time))
         (base (example-sample :lan 0 (1- now)))
         (s (example-sample :lan 1 now)))
    (assert (equalp #(0) (traffic-series "rf" (list s base))))
    (assert (equalp #(187) (traffic-series "lan" (list s base))))
    (assert (eq (route-port s (second (sample-routes s))) (second (sample-ports s))))
    (list :ok t :app :signal :version (signal-package-version))))
