;;;; uLisp REPL client and ESP32 PlatformIO project generator.

(in-package #:generix.microbench)

(export '(ulisp-backend ulisp-eval ulisp-send-form ulisp-globals ulisp-room
          ulisp-save-image ulisp-load-image generate-ulisp-preset))

(defun %copy-ulisp-sketch (sketch source)
  ;; PlatformIO's .ino prototype scanner recognizes 'object* fn(...)'
  ;; but misses 'object *fn(...)'. Adjust only the generated copy.
  (with-open-file (in sketch)
    (with-open-file (out source :direction :output :if-exists :error)
      (loop for line = (read-line in nil) while line
            do (when (and (or (uiop:string-prefix-p "object *" line)
                              (uiop:string-prefix-p "char *" line))
                          (search ") {" line))
                 (rotatef (char line (position #\Space line)) (char line (position #\* line))))
               (write-line line out)))))

(defun generate-ulisp-preset (project-dir &key (board "esp32dev") (env "ulisp") sketch)
  "Create a PlatformIO preset and optionally import a local uLisp ESP SKETCH.
Pass :SKETCH with the path to ulisp-esp.ino for a build-ready project.
Without it only the configuration and empty src/ directory are created.
Return the INI and source pathnames. Never overwrite an existing project."
  (dolist (name (list board env))
    (unless (and (plusp (length name))
                 (every (lambda (c) (or (alphanumericp c) (find c "-_."))) name)
                 (not (member name '("." "..") :test #'string=)))
      (%bench-error "Invalid PlatformIO identifier ~S" name)))
  (let* ((dir (uiop:ensure-directory-pathname project-dir))
         (ini (%project-file dir "platformio.ini"))
         (source (%project-file dir "src/ulisp-esp.ino")))
    (when (or (probe-file ini) (probe-file (%project-file dir "src/")))
      (%bench-error "Project already contains platformio.ini or src/"))
    (when (and sketch (not (uiop:file-exists-p sketch)))
      (%bench-error "uLisp sketch not found at ~A" sketch))
    (ensure-directories-exist source)
    (with-open-file (out ini :direction :output :if-exists :error)
      (format out "; uLisp ESP from https://github.com/technoblogy/ulisp-esp~%
[env:~A]
platform = espressif32@6.12.0
board = ~A
framework = arduino
board_build.filesystem = littlefs
monitor_speed = 9600
" env board))
    (when sketch (%copy-ulisp-sketch sketch source))
    (values ini source)))

(defclass ulisp-backend (microbench-backend) ()
  (:default-initargs :name :ulisp :priority 60 :description "uLisp serial REPL")
  (:documentation "Live evaluation on uLisp boards using an existing serial session."))

(defmethod backend-available-p ((backend ulisp-backend)) t)
(defmethod backend-ulisp-p ((backend ulisp-backend)) t)

(defmethod backend-detect-p ((backend ulisp-backend) dir)
  (and dir (or (uiop:file-exists-p (%project-file dir "ulisp-esp.ino"))
               (uiop:file-exists-p (%project-file dir "src/ulisp-esp.ino"))
               (directory (%project-file dir "*.ulisp")))
       t))

(defmethod backend-monitor-baud ((backend ulisp-backend) dir &key env)
  (declare (ignore dir env))
  9600)

(defun %ulisp-form (form)
  "Check for one expression without interning symbols or running reader macros."
  (let* ((text (if (stringp form) (%trim form)
                   (write-to-string form :case :downcase :pretty nil :escape t)))
         (n (length text)) (i 0))
    (labels ((peek () (and (< i n) (char text i)))
             (spacep (ch) (member ch '(#\Tab #\Space #\Return #\Newline)))
             (skip ()
               (loop while (peek)
                     do (cond ((spacep (peek)) (incf i))
                              ((eql (peek) #\;)
                               (setf i (or (position #\Newline text :start i) n)))
                              (t (return)))))
             (invalid () (%bench-error "Expected one complete uLisp expression"))
             (expression ()
               (skip)
               (case (peek)
                 ((nil #\)) (invalid))
                 ((#\' #\` #\,) (incf i) (expression))
                 (#\(
                  (incf i)
                  (loop do (skip) until (eql (peek) #\)) do (expression))
                  (incf i))
                 (#\"
                  (incf i)
                  (loop while (peek)
                        do (case (peek)
                             (#\\ (incf i))
                             (#\" (incf i) (return)))
                           (incf i)
                        finally (invalid)))
                 (otherwise
                  (when (and (eql (peek) #\#) (< (1+ i) n))
                    (case (char text (1+ i))
                      (#\\ (incf i 2) (unless (peek) (invalid)) (incf i))
                      ((#\( #\') (incf i) (return-from expression (expression)))))
                  (loop while (and (peek) (not (spacep (peek))) (not (find (peek) "();\"'")))
                        do (incf i))))))
      (expression)
      (skip)
      (unless (and (= i n) (not (find #\Null text))) (invalid))
      text)))

(defun %send-frame (session source deadline)
  (let ((bytes (sb-ext:string-to-octets (format nil "~A~%" source) :external-format :utf-8))
        (offset 0))
    (loop while (< offset (length bytes))
          do (when (>= (monotonic-ms) deadline) (return-from %send-frame nil))
             (let ((n (session-send-bytes session (if (zerop offset) bytes (subseq bytes offset)))))
               (cond ((plusp n) (incf offset n))
                     ((= n -2) (sleep 0.001))
                     (t (%bench-error "uLisp serial write failed")))))
    offset))

(defun ulisp-send-form (session form &key (timeout-ms 2000))
  "Send one LF-terminated expression without consuming replies.
Return the byte count, or NIL if writing exceeded TIMEOUT-MS."
  (%send-frame session (%ulisp-form form) (+ (monotonic-ms) timeout-ms)))

(defun %repl-prompt-p (text)
  ;; A plain prompt, a free-space counter, or a nested break prompt.
  ;; %ulisp-prompt-p also matches the startup banner, which isn't a reply.
  (let* ((s (%trim text)) (n (length s)))
    (and (plusp n) (char= (char s (1- n)) #\>)
         (loop for i below (1- n) for ch = (char s i)
               always (or (digit-char-p ch) (find ch " :"))))))

(defun %repl-result (lines source)
  ;; The monitor preserves each wire byte as a Latin-1 character. Decode
  ;; complete replies here, even when a UTF-8 character spanned two reads.
  (let* ((raw (format nil "~{~A~^~%~}" (reverse lines)))
         (reply (%trim (sb-ext:octets-to-string
                        (sb-ext:string-to-octets raw :external-format :latin-1)
                        :external-format '(:utf-8 :replacement #\?))))
         (len (length source))
         (output (if (and (uiop:string-prefix-p source reply)
                          (< len (length reply)) (char= #\Newline (char reply len)))
                     (%trim (subseq reply len)) reply)))
    (values output
            (not (some (lambda (line)
                         (or (uiop:string-prefix-p "Error:" line)
                             (uiop:string-prefix-p "Error [" line)
                             (uiop:string-prefix-p "Break!" line)))
                       lines)))))

(defun %repl-read (session timeout-ms)
  ;; VMIN=0 can return zero on an idle TTY. SESSION-POLL drains until
  ;; EAGAIN and interprets zero as EOF. Read one ready chunk at a time so
  ;; a quiet FD stays open and continuous output can't starve the deadline.
  (let* ((fd (session-fd session))
         (events (aref (poll-fds (list fd) timeout-ms) 0))
         (buf (%session-read-buf session)))
    (when (logtest events +poll-in+)
      (let ((n (sb-sys:with-pinned-objects (buf)
                 (%ensure-writable-octets buf (length buf))
                 (%mb-serial-read fd (sb-sys:vector-sap buf) (length buf)))))
        (when (plusp n)
          (incf (session-rx-bytes session) n)
          (let ((chunk (sb-ext:octets-to-string buf :end n :external-format :latin-1)))
            (return-from %repl-read (values (%session-ingest-text session chunk) t))))))
    (when (logtest events (logior +poll-hup+ +poll-err+))
      (session-poll session))))

(defun ulisp-eval (session form &key (timeout-ms 2000))
  "Send one expression and return (values output-string ok-p). Wait for a
fresh prompt with one deadline for transmission and reply. Retain monitor
history and hooks. Board responses never pass through the Lisp reader."
  (let ((deadline (+ (monotonic-ms) timeout-ms))
        (source (%ulisp-form form))
        (lines nil))
    (unless (eq (session-state session) :connected)
      (return-from ulisp-eval (values "Serial session is not connected" nil)))
    (loop while (and (< (monotonic-ms) deadline) (nth-value 1 (%repl-read session 0))))
    (unless (eq (session-state session) :connected)
      (return-from ulisp-eval (values "Serial session disconnected" nil)))
    (let ((old (%session-partial session)))
      (unless (%send-frame session source deadline)
        (return-from ulisp-eval (values "uLisp write timeout" nil)))
      (labels ((fresh (text)
                 (if (and old (uiop:string-prefix-p old text))
                     (subseq text (length old)) text))
               (done ()
                 (setf (session-ulisp-detected-p session) t)
                 (return-from ulisp-eval (%repl-result lines source))))
        (loop for remaining = (- deadline (monotonic-ms))
              while (and (plusp remaining) (eq (session-state session) :connected))
              do (dolist (line (%repl-read session remaining))
                   (let ((text (strip-ansi (fresh (serial-line-raw line)))))
                     (setf old nil)
                     (when (%repl-prompt-p text) (done))
                     (push text lines)))
                 ;; A normal prompt stays in the monitor without a newline.
                 (when (%repl-prompt-p (strip-ansi (fresh (%session-partial session))))
                   (done)))
        (values (format nil "~A~{~%~A~}"
                        (if (eq (session-state session) :connected)
                            "uLisp timeout" "Serial session disconnected")
                        (reverse lines))
                nil)))))

(defmethod backend-ulisp-eval ((backend ulisp-backend) session form &key (timeout-ms 2000))
  (ulisp-eval session form :timeout-ms timeout-ms))

(defun ulisp-globals (session &key (timeout-ms 2000))
  "Request the board's global symbols, returning output and success."
  (ulisp-eval session "(globals)" :timeout-ms timeout-ms))

(defun ulisp-room (session &key (timeout-ms 2000))
  "Request the board's free workspace, returning output and success."
  (ulisp-eval session "(room)" :timeout-ms timeout-ms))

(defun ulisp-save-image (session &key (timeout-ms 10000))
  "Persist the current uLisp image on the board, returning output and success."
  (ulisp-eval session "(save-image)" :timeout-ms timeout-ms))

(defun ulisp-load-image (session &key (timeout-ms 10000))
  "Restore the board's saved uLisp image, returning output and success."
  (ulisp-eval session "(load-image)" :timeout-ms timeout-ms))

(register-backend (make-instance 'ulisp-backend))
