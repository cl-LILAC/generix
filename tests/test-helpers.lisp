;;;; Shared helpers for the standalone test scripts.
;;;;
;;;; Every tests/test-*.lisp that needs them loads this file itself:
;;;;
;;;;   (load (merge-pathnames "test-helpers.lisp" *load-truename*))
;;;;
;;;; so `sbcl --non-interactive --load tests/test-x.lisp` keeps working alone.
;;;; Nothing here needs Generix at load time. CAPTURE-SESSION-PNG looks its
;;;; Generix functions up when it is called.
(require :asdf)
(require :sb-posix)

(defpackage #:generix.test-helpers
  (:use #:cl)
  (:export #:reset-checks #:record-check #:run-check #:finish-checks #:with-checks
           #:check-count #:failure-count #:*failure-limit*
           #:write-rgba-png #:capture-session-png #:distinct-octet-count
           #:with-temp-dir #:settled-heap-bytes))
(in-package #:generix.test-helpers)

(defun settled-heap-bytes ()
  "Read GET-BYTES-CONSED after charging this thread's unfinished regions.
Use at both ends of an allocation test. An arena switch can otherwise
attribute warmup to an idle step, or leave a small allocation uncounted.
This is a process-wide counter. Finish background work before sampling."
  (when (fboundp 'sb-vm::close-thread-alloc-region)
    (sb-vm::close-thread-alloc-region))
  (sb-ext:get-bytes-consed))

;;; ---------------------------------------------------------------------------
;;; Checks. A failed check is counted and the suite goes on, so the summary
;;; gives the real number of failures. FINISH-CHECKS exits with status 1 when
;;; anything failed.
;;; ---------------------------------------------------------------------------

(defvar *lock* (sb-thread:make-mutex :name "Test checks"))
(defvar *passed* 0)
(defvar *failures* nil "Descriptions of the failed checks, newest first.")
(defvar *failure-limit* 10
  "The run stops after this many failed checks: in a suite whose checks build on
each other, what follows is noise. NIL means no limit.")

(define-condition run-stopped (error) ()
  (:report "The run was stopped after too many failed checks."))

(defun reset-checks ()
  "Forget every recorded check."
  (sb-thread:with-mutex (*lock*) (setf *passed* 0 *failures* nil))
  (values))

(defun check-count ()
  "The number of checks that passed."
  (sb-thread:with-mutex (*lock*) *passed*))

(defun failure-count ()
  "The number of checks that failed, including a run that stopped on an error."
  (sb-thread:with-mutex (*lock*) (length *failures*)))

(defun record-check (description ok &optional detail)
  "Count one check and print its [PASS] or [FAIL] line. Returns true when OK is true.
DETAIL, if given, is printed after the description of a failed check."
  (let ((stop nil))
    (sb-thread:with-mutex (*lock*)
      (cond (ok (incf *passed*))
            (t (push (if detail (format nil "~A: ~A" description detail) (princ-to-string description))
                     *failures*)
               (setf stop (and *failure-limit* (= (length *failures*) *failure-limit*))))))
    (format t "~&[~:[FAIL~;PASS~]] ~A~@[: ~A~]~%" ok description (and (not ok) detail))
    (when stop
      (finish-output)
      (error 'run-stopped))
    (and ok t)))

(defun call-check (description thunk)
  (multiple-value-bind (ok problem)
      (handler-case (funcall thunk)
        (run-stopped (stopped) (error stopped))
        (error (condition) (values nil (or (ignore-errors (princ-to-string condition)) "error"))))
    (record-check description ok problem)))

(defmacro run-check (description &body body)
  "Evaluate BODY as one check: it passes when the last form returns true. An error
signalled inside BODY fails this check, and the suite goes on."
  `(call-check ,description (lambda () ,@body)))

(defun finish-checks (suite &key (exit t))
  "Print `SUITE: N passed, M failed` and the failed checks. Returns true when
nothing failed. Otherwise exits with status 1, or returns NIL when EXIT is NIL."
  (let ((passed (check-count))
        (failures (sb-thread:with-mutex (*lock*) (reverse *failures*))))
    (format t "~&~A: ~D passed, ~D failed~%" suite passed (length failures))
    (dolist (failure failures) (format t "  failed: ~A~%" failure))
    (finish-output)
    (cond ((null failures) t)
          (exit (finish-output *error-output*)
                ;; Not a normal exit: a failed suite may leave a thread that never ends.
                (sb-ext:exit :code 1 :abort t))
          (t nil))))

(defun call-with-checks (suite thunk)
  (reset-checks)
  (block run
    (handler-bind
        ((run-stopped (lambda (condition) (declare (ignore condition)) (return-from run)))
         (error (lambda (condition)
                  ;; Not a failed check but a broken run. Say where, count it, and
                  ;; unwind through the suite's own cleanup forms.
                  (format *error-output* "~&Unhandled ~S: ~A~%" (type-of condition) condition)
                  (ignore-errors (sb-debug:print-backtrace :count 30 :stream *error-output*))
                  (finish-output *error-output*)
                  (let ((*failure-limit* nil))
                    (record-check "The run ended early" nil
                                  (or (ignore-errors (princ-to-string condition)) "error")))
                  (return-from run))))
      (funcall thunk)))
  (finish-checks suite))

(defmacro with-checks ((suite) &body body)
  "Run BODY as the suite named SUITE and finish with its summary. An error that
BODY does not handle ends the run and counts as one failure."
  `(call-with-checks ,suite (lambda () ,@body)))

;;; ---------------------------------------------------------------------------
;;; Temporary directories
;;; ---------------------------------------------------------------------------

(defun call-with-temp-dir (prefix parent thunk)
  (let* ((parent (merge-pathnames (uiop:ensure-directory-pathname (or parent (uiop:temporary-directory)))
                                  (uiop:getcwd)))
         (dir (progn
                (ensure-directories-exist parent)
                (uiop:ensure-directory-pathname
                 (sb-posix:mkdtemp (concatenate 'string (sb-ext:native-namestring parent) prefix "XXXXXX"))))))
    (unwind-protect (funcall thunk dir)
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defmacro with-temp-dir ((var prefix &key in) &body body)
  "Bind VAR to a new private directory whose name starts with PREFIX, run BODY,
then delete the directory and everything in it. The directory is made in the
system temporary directory, or in the directory IN."
  `(call-with-temp-dir ,prefix ,in (lambda (,var) ,@body)))

;;; ---------------------------------------------------------------------------
;;; PNG. A complete encoder: the Up filter on every row, then one fixed-Huffman
;;; deflate block with LZ77 matches. No external program is run.
;;; ---------------------------------------------------------------------------

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defvar *crc-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8) (setf c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
        (setf (aref table n) c)))))

(defun crc32 (octets)
  (declare (type octets octets))
  (let ((table *crc-table*) (crc #xFFFFFFFF))
    (declare (type (simple-array (unsigned-byte 32) (256)) table) (type (unsigned-byte 32) crc))
    (dotimes (i (length octets))
      (setf crc (logxor (aref table (logand #xFF (logxor crc (aref octets i)))) (ash crc -8))))
    (logxor crc #xFFFFFFFF)))

(defun adler32 (octets)
  (declare (type octets octets))
  (let ((a 1) (b 0))
    (declare (type (unsigned-byte 32) a b))
    (dotimes (i (length octets))
      (setf a (mod (+ a (aref octets i)) 65521)
            b (mod (+ b a) 65521)))
    (logior (ash b 16) a)))

(defun reverse-bits (value width)
  (let ((result 0))
    (dotimes (i width result)
      (setf result (logior (ash result 1) (ldb (byte 1 i) value))))))

;; Deflate writes a Huffman code from its most significant bit; everything else
;; goes least significant bit first. These tables hold the codes already reversed.
(defvar *literal-codes*
  (let ((codes (make-array 288 :element-type 'fixnum)))
    (dotimes (symbol 288 codes)
      (setf (aref codes symbol)
            (cond ((< symbol 144) (reverse-bits (+ #x30 symbol) 8))
                  ((< symbol 256) (reverse-bits (+ #x190 (- symbol 144)) 9))
                  ((< symbol 280) (reverse-bits (- symbol 256) 7))
                  (t (reverse-bits (+ #xC0 (- symbol 280)) 8)))))))
(defvar *distance-codes*
  (let ((codes (make-array 30 :element-type 'fixnum)))
    (dotimes (code 30 codes) (setf (aref codes code) (reverse-bits code 5)))))

(defvar *length-base*
  (coerce '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258)
          '(simple-array fixnum (*))))
(defvar *length-extra*
  (coerce '(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0) '(simple-array fixnum (*))))
(defvar *distance-base*
  (coerce '(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073
            4097 6145 8193 12289 16385 24577)
          '(simple-array fixnum (*))))
(defvar *distance-extra*
  (coerce '(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13)
          '(simple-array fixnum (*))))
;; For a match length of 3 to 258, the index of its length code.
(defvar *length-index*
  (let ((index (make-array 259 :element-type 'fixnum :initial-element 0)))
    (loop for length from 3 to 258
          do (setf (aref index length)
                   (position-if (lambda (base) (<= base length)) *length-base* :from-end t)))
    index))

(defun deflate (data)
  "Compress DATA into a zlib stream."
  (declare (type octets data) (optimize (speed 2) (safety 1)))
  (let* ((n (length data))
         ;; A literal takes at most 9 bits and no match takes more per octet.
         (out (make-array (+ 16 (ceiling (* 9 n) 8)) :element-type '(unsigned-byte 8)))
         (pos 0) (acc 0) (bits 0)
         (head (make-array 32768 :element-type 'fixnum :initial-element -1))
         (literal-codes *literal-codes*) (distance-codes *distance-codes*)
         (length-base *length-base*) (length-extra *length-extra*)
         (distance-base *distance-base*) (distance-extra *distance-extra*)
         (length-index *length-index*))
    (declare (type fixnum n pos acc bits)
             (type (simple-array fixnum (*)) head literal-codes distance-codes length-base length-extra
                   distance-base distance-extra length-index))
    (labels ((put (value width)
               (declare (type fixnum value width))
               (setf acc (logior acc (the fixnum (ash value bits))))
               (incf bits width)
               (loop while (>= bits 8)
                     do (setf (aref out pos) (logand acc #xFF))
                        (incf pos)
                        (setf acc (ash acc -8))
                        (decf bits 8)))
             (put-symbol (symbol)
               (declare (type fixnum symbol))
               (put (aref literal-codes symbol)
                    (cond ((< symbol 144) 8) ((< symbol 256) 9) ((< symbol 280) 7) (t 8))))
             (hash (i)
               (declare (type fixnum i))
               (logand #x7FFF (logxor (ash (aref data i) 10) (ash (aref data (+ i 1)) 5)
                                      (aref data (+ i 2))))))
      (declare (inline put put-symbol hash))
      (setf (aref out 0) #x78 (aref out 1) #x01 pos 2)
      (put 1 1)                         ; the last block
      (put 1 2)                         ; fixed Huffman codes
      (let ((i 0))
        (declare (type fixnum i))
        (loop while (< i n)
              do (let ((match 0) (distance 0))
                   (declare (type fixnum match distance))
                   (when (<= (+ i 3) n)
                     (let* ((h (hash i)) (candidate (aref head h)))
                       (declare (type fixnum h candidate))
                       (setf (aref head h) i)
                       (when (and (>= candidate 0) (<= (- i candidate) 32768))
                         (let ((limit (min 258 (- n i))) (length 0))
                           (declare (type fixnum limit length))
                           (loop while (and (< length limit)
                                            (= (aref data (+ candidate length)) (aref data (+ i length))))
                                 do (incf length))
                           (when (>= length 3)
                             (setf match length distance (- i candidate)))))))
                   (cond ((zerop match)
                          (put-symbol (aref data i))
                          (incf i))
                         (t
                          (let ((index (aref length-index match)))
                            (put-symbol (+ 257 index))
                            (put (- match (aref length-base index)) (aref length-extra index)))
                          (let ((code (loop for code of-type fixnum from 29 downto 0
                                            when (<= (aref distance-base code) distance) return code)))
                            (declare (type fixnum code))
                            (put (aref distance-codes code) 5)
                            (put (- distance (aref distance-base code)) (aref distance-extra code)))
                          ;; Let later matches start inside this one.
                          (loop for j of-type fixnum from (+ i 1) below (min (+ i match) (- n 2))
                                do (setf (aref head (hash j)) j))
                          (incf i match))))))
      (put-symbol 256)
      (when (plusp bits) (put 0 (- 8 bits)))
      (let ((sum (adler32 data)))
        (loop for shift in '(24 16 8 0)
              do (setf (aref out pos) (ldb (byte 8 shift) sum))
                 (incf pos)))
      (subseq out 0 pos))))

(defun filtered-rows (rgba width height)
  "The image as PNG scanlines: a filter octet, then each octet minus the one above it."
  (declare (type octets rgba) (type fixnum width height) (optimize (speed 2) (safety 1)))
  (let* ((stride (* 4 width))
         (rows (make-array (* height (+ 1 stride)) :element-type '(unsigned-byte 8))))
    (declare (type fixnum stride))
    (dotimes (y height rows)
      (let ((source (* y stride)) (target (* y (+ 1 stride))))
        (declare (type fixnum source target))
        (setf (aref rows target) 2)
        (if (zerop y)
            (replace rows rgba :start1 (+ target 1) :start2 0 :end2 stride)
            (dotimes (x stride)
              (setf (aref rows (+ target 1 x))
                    (logand #xFF (- (aref rgba (+ source x)) (aref rgba (+ source x (- stride))))))))))))

(defun write-rgba-png (path rgba-octets width height)
  "Write WIDTH x HEIGHT pixels, four octets each in the order red, green, blue,
alpha and row by row from the top, to PATH as an 8-bit RGBA PNG. Returns PATH."
  (check-type width (integer 1 65535))
  (check-type height (integer 1 65535))
  (unless (= (length rgba-octets) (* 4 width height))
    (error "A ~Dx~D RGBA image has ~D octets, not ~D" width height (* 4 width height) (length rgba-octets)))
  (let ((rgba (coerce rgba-octets 'octets)))
    (flet ((u32 (value) (loop for shift in '(24 16 8 0) collect (ldb (byte 8 shift) value))))
      (ensure-directories-exist path)
      (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
        (write-sequence #(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A) out)
        (loop for (type data) in (list (list "IHDR" (coerce (append (u32 width) (u32 height) '(8 6 0 0 0))
                                                           'octets))
                                       (list "IDAT" (deflate (filtered-rows rgba width height)))
                                       (list "IEND" (make-array 0 :element-type '(unsigned-byte 8))))
              do (let ((body (concatenate 'octets (map 'octets #'char-code type) data)))
                   (write-sequence (u32 (length data)) out)
                   (write-sequence body out)
                   (write-sequence (u32 (crc32 body)) out))))))
  path)

(defun distinct-octet-count (octets)
  "How many different octet values OCTETS holds. A blank frame has very few."
  (let ((seen (make-array 256 :element-type 'bit :initial-element 0)))
    (map nil (lambda (octet) (setf (sbit seen octet) 1)) octets)
    (count 1 seen)))

(defun capture-session-png (session path &optional output-id)
  "Read the frame last presented on one output of SESSION and write it to PATH as
a PNG. OUTPUT-ID defaults to the session engine's output. Returns PATH, the
width and the height."
  (let ((backend (uiop:symbol-call :generix.session :session-backend session))
        (id (or output-id
                (uiop:symbol-call :generix.tier1 :engine-output-id
                                  (uiop:symbol-call :generix.session :session-engine session)))))
    (multiple-value-bind (rgba width height) (uiop:symbol-call :generix.hal :backend-capture-rgba backend id)
      (unless (and rgba (plusp width) (plusp height) (= (length rgba) (* 4 width height)))
        (error "Output ~S returned no complete RGBA frame (~Sx~S)" id width height))
      (write-rgba-png path rgba width height)
      (values path width height))))
