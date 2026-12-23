;;;; One immutable, bounded event per build. No project or log file is opened.
(in-package #:generix.conductor)

(defconstant +log-lines+ 200)
(defconstant +log-columns+ 1024)
(defconstant +log-chars+ 32768)

(defun plain-text (text start end)
  ;; Toolchains often emit ANSI colors. Drop CSI sequences and neutralize
  ;; control characters, even if an escape was split at the size limit.
  (with-output-to-string (out)
    (loop for i from start below end for ch = (char text i) do
      (cond ((and (char= ch #\Escape) (< (1+ i) end) (char= #\[ (char text (1+ i))))
             (incf i)
             (loop while (< (1+ i) end) do (incf i) until (char<= #\@ (char text i) #\~)))
            ((graphic-char-p ch) (write-char ch out))
            (t (write-char #\Space out))))))

(defun project-label (project)
  (let* ((path (string-right-trim "/" (or project "")))
         (start (1+ (or (position #\/ path :from-end t) -1)))
         (name (plain-text path start (min (length path) (+ start 40)))))
    (if (zerop (length name)) "MicroBench" name)))

(defun snapshot-build (status project exit-code elapsed-ms output-lines)
  ;; Job output is a borrowed list in chronological order. Work backwards
  ;; from the end so the final compiler diagnostics survive a noisy build.
  (let* ((tail (last output-lines +log-lines+)) (cut (not (eq tail output-lines)))
         (room +log-chars+) (lines nil))
    (dolist (line (reverse tail))
      (when (zerop room) (setf cut t) (return))
      (let ((n (min room +log-columns+ (length line))))
        (when (< n (length line)) (setf cut t))
        (push (plain-text line 0 n) lines)
        (decf room n)))
    (make-build-result :status status :project (project-label project) :exit-code exit-code
                       :elapsed-ms elapsed-ms :lines (coerce lines 'vector) :truncated-p cut)))

(declaim (ftype function dispatch-resident-build))

(defmethod build-finished :after ((session session:desktop-session) (source (eql :microbench))
                                  status &key project exit-code elapsed-ms output-lines)
  (when (and (sh:available-p session) (member status '(:success :failed)))
    (let ((result nil))
      (flet ((ensure-snapshot ()
               (or result (setf result (snapshot-build status project exit-code elapsed-ms output-lines)))))
        (do-studios (app session)
          (when (by-op (armed app) :build)
            (dispatch-event app (ensure-snapshot))))
        (dispatch-resident-build session #'ensure-snapshot)))))

;; Stable identities let Step continue the same sample without touching a
;; compiler, a device, the run journal, or the notification service.
(defparameter *sample-success* (snapshot-build :success "Blink" 0 872 '("Build complete.")))
(defparameter *sample-failure* (snapshot-build :failed "Blink" 1 406 '("main.c:12: missing ';'")))

(defun build-bell ()
  (let* ((nodes (list (part 1 :build 0 130)
                      (part 2 :succeeded 185 70 1) (part 3 :failed 185 190 1)
                      (part 4 :announce 390 0 2) (part 5 :offer-log 390 260 3)))
         ;; Notifications and logs remain useful on a desktop without the
         ;; matching Afterimage API or factory library.
         (data (handler-case (library-instrument "@Beacon")
                 (error (reason) (return-from build-bell (values nodes reason))))))
    (dolist (k (instrument-knobs data))
      (let ((from (cond ((string= (knob-key k) "SUCCESS") 6)
                        ((string= (knob-key k) "FAILURE") 7))))
        (setf (knob-shown k) (not (null from)) (knob-from k) from)))
    (let ((parts (nconc nodes (list (part 6 :pulse 561 70 2 1500)
                                    (part 7 :pulse 561 190 3 3000)
                                    (part 8 :instrument 765 20 nil data)))))
      (graph-order parts :complete t)
      parts)))
