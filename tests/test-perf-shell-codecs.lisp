;;;; Regression tests for Wave 2B: Generix Shell, JSON, Icons & Image Codec Performance.
;;;; Run standalone: sbcl --non-interactive --load tests/test-perf-shell-codecs.lisp
(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix/core))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-shell-codecs-tests
  (:use #:cl #:generix.ui #:generix.canvas #:generix.icons #:generix.shell
        #:generix.json #:generix.image #:generix.test-helpers)
  (:shadowing-import-from #:generix.image #:write-rgba-png))
(in-package #:generix.perf-shell-codecs-tests)

(defmacro check (description &body body)
  `(run-check ,description ,@body))

;;; ---------------------------------------------------------------------------
;;; 1. Shell Presentation Filtering, Stat Cache, and Probe Budgets
;;; ---------------------------------------------------------------------------

(defun shell-presentation-tests (dir)
  (let* ((repo-root (namestring (truename (asdf:system-source-directory :generix))))
         (temp-file (merge-pathnames "sample-hit.txt" dir))
         (temp-path (namestring temp-file)))
    (with-open-file (out temp-file :direction :output :if-exists :supersede)
      (write-line "sample" out))

    ;; 1a. Non-file tokens produce ZERO probe-file calls.
    (let* ((probes 0)
           (generix.shell::*shell-probe-file-fn*
             (lambda (p) (incf probes) (probe-file p)))
           (noise (concatenate 'string
                               "12:34:56 [23:59:59.999] 2026-12-14T04:32:15Z "
                               "0.001 -3.14159 1.5e-5 12.5ms v1.2.3 127.0.0.1 "
                               "http://example.com/a.c https://github.com/foo/bar.lisp:42 "
                               "-Wall --output=foo.o -I/usr/include "
                               "main..HEAD ... foo. lisp/ 0x1a2b.0 user@host.com")))
      (let ((pres (generix.shell::%extract-line-presentations noise repo-root)))
        (check "Non-file noise tokens trigger 0 probe-file calls and produce no presentations"
          (and (zerop probes) (null pres)))))

    ;; 1b. Real file:line, file:line:col, relative & absolute files still extract cleanly.
    (let* ((probes 0)
           (cache (make-hash-table :test #'equal))
           (generix.shell::*shell-probe-file-fn*
             (lambda (p) (incf probes) (probe-file p)))
           (line (format nil "error at lisp/shell.lisp:42 and lisp/json.lisp:10:5 plus Makefile and ~A"
                         temp-path)))
      (let* ((pres (generix.shell::%extract-line-presentations line repo-root :stat-cache cache))
             (labels (mapcar #'third pres))
             (objs (mapcar #'first pres)))
        (check "Valid file:line, file:line:col, Makefile, and absolute path extract clickable presentations"
          (and (= (length pres) 4)
               (every (lambda (o) (typep o 'source-reference)) objs)
               (member "lisp/shell.lisp:42" labels :test #'string=)
               (member "lisp/json.lisp:10" labels :test #'string=)
               (member "Makefile" labels :test #'string=)
               (member temp-path labels :test #'string=)
               (= 42 (source-reference-line (first objs)))
               (= 10 (source-reference-line (second objs))))))

      ;; 1c. Stat cache serves repeated lookups with 0 additional probe-file calls.
      (let ((probes-before probes))
        (let ((pres2 (generix.shell::%extract-line-presentations line repo-root :stat-cache cache)))
          (check "Stat cache serves repeated presentation extraction with 0 fresh probes"
            (and (= (length pres2) 4)
                 (= probes probes-before))))))

    ;; 1d. Per-line cap (<= 4 fresh probes) and per-burst cap (<= 32 fresh probes).
    (let* ((probes 0)
           (cache (make-hash-table :test #'equal))
           (generix.shell::*shell-probe-file-fn*
             (lambda (p) (incf probes) (probe-file p))))
      (let ((many-on-one-line
              (format nil "~{no-such-file-~D.c~^ ~}" (loop for i from 1 to 20 collect i))))
        (generix.shell::%extract-line-presentations many-on-one-line repo-root :stat-cache cache)
        (check "Single line with 20 plausible missing files is capped at per-line probe limit"
          (<= probes generix.shell::*shell-probes-per-line-limit*)))
      (setf probes 0)
      (clrhash cache)
      (let ((generix.shell::*shell-burst-probes-remaining*
              generix.shell::*shell-probes-per-burst-limit*))
        (dotimes (row 30)
          (let ((row-line (format nil "miss-~D-a.c miss-~D-b.c miss-~D-c.c miss-~D-d.c"
                                  row row row row)))
            (generix.shell::%extract-line-presentations row-line repo-root :stat-cache cache)))
        (check "High-volume 30-line burst is capped at per-burst probe limit (<= 32)"
          (<= probes generix.shell::*shell-probes-per-burst-limit*))))

    ;; 1e. Stat cache stays bounded at <= *shell-stat-cache-max*.
    (let* ((cache (make-hash-table :test #'equal))
           (generix.shell::*shell-probe-file-fn* (lambda (p) (declare (ignore p)) nil)))
      (dotimes (i (+ generix.shell::*shell-stat-cache-max* 120))
        (generix.shell::%extract-line-presentations
         (format nil "bounded-miss-~D.c" i) repo-root :stat-cache cache))
      (check "Stat cache stays bounded at <= *shell-stat-cache-max* entries"
        (<= (hash-table-count cache) generix.shell::*shell-stat-cache-max*)))))

;;; ---------------------------------------------------------------------------
;;; 2. Shell Long-Line PTY Ingest, Scrollback Widget Preservation, History/Jobs
;;; ---------------------------------------------------------------------------

(defun shell-pty-and-bounds-tests ()
  (let ((app (make-instance 'lisp-shell-app)))
    (unwind-protect
         (progn
           ;; 2a. 8 KiB single line split across two 4 KiB octet reads + CRLF split.
           (let* ((sap (sb-alien:alien-sap (generix.shell::%shell-read-buf app)))
                  (chunk (make-array 4096 :element-type '(unsigned-byte 8)
                                          :initial-element (char-code #\a))))
             (dotimes (i 4096) (setf (sb-sys:sap-ref-8 sap i) (aref chunk i)))
             (generix.shell::ingest-pty-octets app sap 4096)
             (generix.shell::ingest-pty-octets app sap 4096)
             ;; Deliver CR then LF in separate calls.
             (setf (sb-sys:sap-ref-8 sap 0) 13)
             (generix.shell::ingest-pty-octets app sap 1)
             (setf (sb-sys:sap-ref-8 sap 0) 10)
             (generix.shell::ingest-pty-octets app sap 1)
             (let* ((lines (shell-app-lines app))
                    (last-line (aref lines (1- (length lines))))
                    (raw (generix.shell::shell-line-raw last-line)))
               (check "8 KiB PTY line across split reads + split CRLF decodes losslessly"
                 (and (= (length raw) 8192)
                      (every (lambda (c) (char= c #\a)) raw)))))

           ;; 2b. CR progress overwrite and split UTF-8 byte sequence.
           (generix.shell::%ingest-pty-bytes app (format nil "progress 10%~Cdone!~%" #\Return))
           (let* ((lines (shell-app-lines app))
                  (raw (generix.shell::shell-line-raw (aref lines (1- (length lines))))))
             (check "Carriage-return overwrite replaces partial line before newline"
               (string= raw "done!")))
           (let ((sap (sb-alien:alien-sap (generix.shell::%shell-read-buf app))))
             (dolist (b '(#xce #xbb 10))
               (setf (sb-sys:sap-ref-8 sap 0) b)
               (generix.shell::ingest-pty-octets app sap 1))
             (let* ((lines (shell-app-lines app))
                    (raw (generix.shell::shell-line-raw (aref lines (1- (length lines))))))
               (check "Split UTF-8 multibyte character survives reusable octet-buf decode"
                 (string= raw "λ"))))

           ;; 2c. Scrollback trim past 400 preserves surviving line widgets in place.
           (generix.shell::clear-shell-lines app)
           (let ((rows (generix.shell::shell-rows app)))
             (dotimes (i 400)
               (generix.shell::%shell-append-line app (format nil "line-~D" i) :color #xE0E8FFFF))
             (let ((evicted-w (first (ui-children rows)))
                   (survivor-w (nth 250 (ui-children rows)))
                   (survivor-line (aref (shell-app-lines app) 250)))
               ;; Appending line 400 (401st total) triggers trim from 401 -> 300 (drops 101 oldest).
               ;; Appending 4 more yields 304 lines; old index 250 moves to index 149.
               (dotimes (k 5)
                 (generix.shell::%shell-append-line app (format nil "extra-~D" k) :color #xE0E8FFFF))
               (let ((kids (ui-children rows))
                     (vec (shell-app-lines app)))
                 (check "Scrollback trim past 400 keeps model/widgets in sync and preserves surviving widget identity"
                   (and (= (length vec) 304)
                        (= (length kids) 304)
                        (null (ui-parent evicted-w))
                        (eq survivor-w (nth 149 kids))
                        (eq survivor-line (aref vec 149))
                        (string= (generix.shell::shell-line-raw (aref vec 303)) "extra-4"))))))

           ;; 2d. Command history bounded at <= 500 entries.
           (setf (shell-app-history app)
                 (loop for i from 1 to 540 collect (format nil "cmd-~D" i)))
           (generix.shell::%shell-trim-history app)
           (let ((trimmed-len (length (shell-app-history app))))
             (shell-run-command app "clear")
             (check "Command history is bounded at <= 500 entries with newest command at head"
               (and (= trimmed-len 500)
                    (= (length (shell-app-history app)) 500)
                    (string= (first (shell-app-history app)) "clear"))))

           ;; 2e. Completed jobs bounded at <= 64 while preserving running active job.
           (let* ((active (make-instance 'shell-job :command "running-job" :status :running))
                  (old-jobs (loop for i from 1 to 80
                                  collect (make-instance 'shell-job
                                                         :command (format nil "job-~D" i)
                                                         :status :done
                                                         :exit-code 0))))
             (setf (shell-app-jobs app) (cons active old-jobs)
                   (shell-app-active-job app) active)
             (generix.shell::%shell-trim-jobs app)
             (let ((kept (shell-app-jobs app)))
               (setf (shell-app-active-job app) nil)
               (check "shell-app-jobs trims completed jobs to <= 64 while preserving the active job"
                 (and (= (length kept) 64)
                      (eq (first kept) active)
                      (string= (shell-job-command (second kept)) "job-1"))))))
      (shell-dispose app))))

;;; ---------------------------------------------------------------------------
;;; 3. JSON Parser Parity (Integers, Floats, Exponents, Strings, Nesting, Errors)
;;; ---------------------------------------------------------------------------

(defun ref-read-double (str)
  (with-standard-io-syntax
    (let ((*read-eval* nil) (*read-default-float-format* 'double-float))
      (read-from-string str))))

(defun json-parser-tests ()
  ;; 3a. Integers (fixnums, negative, zero, bignums).
  (check "JSON parses zero, negative integers, 64-bit integers, and bignums exactly"
    (and (eql (parse-json "0") 0)
         (eql (parse-json "-0") 0)
         (eql (parse-json "42") 42)
         (eql (parse-json "-42") -42)
         (eql (parse-json "1234567890123") 1234567890123)
         (eql (parse-json "-9007199254740993") -9007199254740993)
         (= (parse-json "9999999999999999999999999") 9999999999999999999999999)
         (= (parse-json "-9999999999999999999999999") -9999999999999999999999999)))

  ;; 3b. Floats & exponents (fast path + >15-digit and |exp|>22 fallback) match CL double-float exactly.
  (let ((cases '("0.0" "-0.0" "3.14" "-3.25" "0.001" "1.5e-6" "1E5" "1.25e+10"
                 "0.000000000000000001" "12345678901234.5" "0.123456789012345"
                 "1.2345678901234567" "1.23e30" "1e-30" "-6.02214076e23" "123e+0")))
    (check "JSON float & exponent parser matches reference double-float bit-for-bit"
      (every (lambda (s)
               (let ((got (parse-json s))
                     (ref (ref-read-double s)))
                 (and (typep got 'double-float) (= got ref))))
             cases)))

  ;; 3c. Unescaped fast-path strings and escaped bulk-slice strings + Unicode surrogate pairs.
  (check "JSON parses empty, unescaped, escaped, BMP Unicode, and surrogate-pair strings"
    (and (string= (parse-json "\"\"") "")
         (string= (parse-json "\"plain unescaped string 12345\"") "plain unescaped string 12345")
         (string= (parse-json "\"a\\\"b\\\\c\\/d\\be\\ff\\ng\\rh\\ti\"")
                  (format nil "a\"b\\c/d~Ce~Cf~%g~Ch~Ci" #\Backspace #\Page #\Return #\Tab))
         (string= (parse-json "\"prefix \\u03BB suffix\"") (format nil "prefix ~C suffix" (code-char #x03BB)))
         (string= (parse-json "\"hi \\uD83D\\uDE00!\"")
                  (format nil "hi ~C!" (code-char #x1F600)))))

  ;; 3d. Nested structures, booleans, null, whitespace.
  (let ((obj (parse-json " { \"ok\": true, \"no\": false, \"nil\": null, \"arr\": [1, -2.5, \"x\", {\"k\": [0, 1e2]}] } ")))
    (check "JSON parses nested objects, arrays, literals, and whitespace"
      (and (hash-table-p obj)
           (eq (gethash "ok" obj) t)
           (eq (gethash "no" obj) :false)
           (null (gethash "nil" obj))
           (vectorp (gethash "arr" obj))
           (= (aref (gethash "arr" obj) 0) 1)
           (= (aref (gethash "arr" obj) 1) -2.5d0)
           (string= (aref (gethash "arr" obj) 2) "x")
           (= (aref (gethash "k" (aref (gethash "arr" obj) 3)) 1) 100.0d0))))

  ;; 3e. Malformed JSON tokens still signal errors.
  (let ((bad-inputs '("01" "-01" "1." "1e" "1e+" "\"unterminated" "\"bad\\x\"" "1 2" "")))
    (check "JSON rejects malformed numbers, strings, and trailing tokens"
      (every (lambda (s)
               (handler-case (progn (parse-json s) nil)
                 (error () t)))
             bad-inputs))))

;;; ---------------------------------------------------------------------------
;;; 4. CRC32 Table Parity, PNG Roundtrip (Single & Multi-IDAT), Scaled Icon Cache
;;; ---------------------------------------------------------------------------

(defun ref-crc32 (data start end)
  (let ((crc #xffffffff))
    (loop for i from start below end do
      (setf crc (logxor crc (aref data i)))
      (dotimes (bit 8)
        (setf crc (logxor (ash crc -1) (if (oddp crc) #xedb88320 0)))))
    (logxor crc #xffffffff)))

(defun make-pattern-rgba (w h)
  (let ((buf (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (dotimes (y h buf)
      (dotimes (x w)
        (let ((off (* 4 (+ x (* y w)))))
          ;; Mix repeating bands and high-entropy diagonal gradients to exercise LZ77 + literals.
          (setf (aref buf off)       (logand #xff (+ (* x 7) (* y 3) (logxor x y)))
                (aref buf (+ off 1)) (logand #xff (if (zerop (mod y 4)) 180 (+ (* y 11) x)))
                (aref buf (+ off 2)) (logand #xff (+ 40 (* (mod x 16) 13) (* y 5)))
                (aref buf (+ off 3)) (if (and (= (mod x 5) 0) (= (mod y 5) 0)) 128 255)))))))

(defun split-png-idat (png-bytes parts)
  "Take a valid single-IDAT PNG byte vector and split its IDAT payload into PARTS chunks."
  (let* ((pos 8)
         (len (length png-bytes))
         (out (make-array (+ len (* 12 parts)) :element-type '(unsigned-byte 8)
                                               :adjustable t :fill-pointer 0)))
    (flet ((emit-u32 (v)
             (vector-push-extend (ldb (byte 8 24) v) out)
             (vector-push-extend (ldb (byte 8 16) v) out)
             (vector-push-extend (ldb (byte 8 8) v) out)
             (vector-push-extend (ldb (byte 8 0) v) out))
           (emit-slice (seq s e)
             (loop for i from s below e do (vector-push-extend (aref seq i) out))))
      (emit-slice png-bytes 0 8)
      (loop while (< pos len) do
        (let* ((sz (logior (ash (aref png-bytes pos) 24)
                           (ash (aref png-bytes (+ pos 1)) 16)
                           (ash (aref png-bytes (+ pos 2)) 8)
                           (aref png-bytes (+ pos 3))))
               (tag (logior (ash (aref png-bytes (+ pos 4)) 24)
                            (ash (aref png-bytes (+ pos 5)) 16)
                            (ash (aref png-bytes (+ pos 6)) 8)
                            (aref png-bytes (+ pos 7))))
               (data-start (+ pos 8))
               (data-end (+ data-start sz)))
          (if (and (= tag #x49444154) (> sz parts))
              (let ((step (ceiling sz parts)))
                (loop for s from data-start below data-end by step do
                  (let* ((e (min data-end (+ s step)))
                         (chunk-len (- e s))
                         (body (make-array (+ 4 chunk-len) :element-type '(unsigned-byte 8))))
                    (setf (aref body 0) #x49 (aref body 1) #x44 (aref body 2) #x41 (aref body 3) #x54)
                    (replace body png-bytes :start1 4 :start2 s :end2 e)
                    (emit-u32 chunk-len)
                    (emit-slice body 0 (length body))
                    (emit-u32 (generix.icons::crc32 body 0 (length body))))))
              (emit-slice png-bytes pos (+ data-end 4)))
          (setf pos (+ data-end 4))))
      (coerce out '(simple-array (unsigned-byte 8) (*))))))

(defun codec-and-icon-tests ()
  ;; 4a. Table-driven CRC32 parity against standard check vector and reference bitwise loop.
  (let* ((check-vec (map '(simple-array (unsigned-byte 8) (*)) #'char-code "123456789"))
         (grad (make-array 512 :element-type '(unsigned-byte 8))))
    (dotimes (i 512) (setf (aref grad i) (logand #xff (+ (* i 37) 13))))
    (check "Icon table-driven CRC32 matches IEEE 802.3 check value and bitwise reference"
      (and (= (generix.icons::crc32 check-vec 0 9) #xCBF43926)
           (= (generix.icons::crc32 grad 0 0) (ref-crc32 grad 0 0))
           (= (generix.icons::crc32 grad 0 512) (ref-crc32 grad 0 512))
           (= (generix.icons::crc32 grad 17 319) (ref-crc32 grad 17 319)))))

  ;; 4b. Bit-exact PNG encode/decode roundtrip across small & medium RGBA images.
  (dolist (dims '((1 1) (17 13) (64 48) (128 96)))
    (let* ((w (first dims))
           (h (second dims))
           (rgba (make-pattern-rgba w h))
           (png (encode-rgba-png rgba w h))
           (dec (decode-png-octets png)))
      (check (format nil "PNG encode/decode roundtrip ~Dx~D is bit-exact" w h)
        (and (= (image-width dec) w)
             (= (image-height dec) h)
             (equalp (image-rgba dec) rgba)))))

  ;; 4c. Multi-IDAT PNG decoding parity.
  (let* ((rgba (make-pattern-rgba 40 30))
         (png (encode-rgba-png rgba 40 30))
         (multi (split-png-idat png 4))
         (dec (decode-png-octets multi)))
    (check "Multi-IDAT PNG decodes bit-exact RGBA"
      (and (= (image-width dec) 40)
           (= (image-height dec) 30)
           (equalp (image-rgba dec) rgba))))

  ;; 4d. Real repo icon assets decode cleanly via both codecs.
  (let ((repo-img (load-image-file (truename "assets/icons/lambda.png")))
        (icon (find-icon :lambda)))
    (check "Repo PNG asset decodes cleanly in both generix.image and generix.icons"
      (and icon
           (= (image-width repo-img) (icon-width icon))
           (= (image-height repo-img) (icon-height icon)))))

  ;; 4e. Scaled-icon cache pixel-exactness, 0 B steady-state blit, and LRU bound (<= 128).
  (generix.icons::clear-scaled-icon-cache)
  (let* ((icon (find-icon :lambda))
         (src (generix.icons::realize-icon icon))
         (sw (canvas-width src))
         (sh (canvas-height src))
         (dst (make-rgba-canvas 64 64))
         (ref (make-rgba-canvas 64 64)))
    (unwind-protect
         (progn
           ;; Fill both canvases with identical background color.
           (canvas-fill-rect dst 0 0 64 64 #x1E2233FF)
           (canvas-fill-rect ref 0 0 64 64 #x1E2233FF)
           ;; Draw scaled 23x23 icon with alpha=200 via cached canvas-draw-icon.
           (canvas-draw-icon dst icon 7 9 :size 23 :alpha 200)
           ;; Compute reference nearest-neighbor source-over directly.
           (let ((src-sap (canvas-sap src))
                 (ref-sap (canvas-sap ref)))
             (loop for py from 9 below (+ 9 23)
                   for sy = (floor (* (- py 9) sh) 23) do
                     (loop for px from 7 below (+ 7 23)
                           for sx = (floor (* (- px 7) sw) 23)
                           for color = (sb-sys:sap-ref-32 src-sap (* 4 (+ (* sy sw) sx)))
                           for off = (* 4 (+ (* py 64) px))
                           unless (zerop (ldb (byte 8 24) color)) do
                             (setf (sb-sys:sap-ref-32 ref-sap off)
                                   (generix.canvas::pixel-over color (sb-sys:sap-ref-32 ref-sap off) 200)))))
           (let ((exact t)
                 (dst-sap (canvas-sap dst))
                 (ref-sap (canvas-sap ref)))
             (dotimes (i (* 64 64))
               (unless (= (sb-sys:sap-ref-32 dst-sap (* 4 i))
                          (sb-sys:sap-ref-32 ref-sap (* 4 i)))
                 (setf exact nil)
                 (return)))
             (check "Cached scaled canvas-draw-icon matches reference pixel-for-pixel"
               exact))

           ;; Steady-state repeated scaled blit allocates 0 B.
           (dotimes (i 16) (canvas-draw-icon dst icon 4 4 :size 23 :alpha 255))
           (sb-ext:gc :full t)
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 2048) (canvas-draw-icon dst icon 4 4 :size 23 :alpha 255))
             (let ((delta (- (sb-ext:get-bytes-consed) before)))
               (check (format nil "2048 cached scaled canvas-draw-icon blits allocate 0 B (~D B)" delta)
                 (zerop delta))))

           ;; LRU cap stays <= *scaled-icon-cache-max* (128) across 160 distinct sizes.
           (loop for sz from 1 to 160 do
             (unless (and (= sz sw) (= sz sh))
               (canvas-draw-icon dst icon 0 0 :size sz :alpha 255)))
           (check "Scaled-icon LRU cache stays bounded at <= *scaled-icon-cache-max* (128)"
             (<= generix.icons::*scaled-icon-count* generix.icons::*scaled-icon-cache-max*)))
      (destroy-rgba-canvas dst)
      (destroy-rgba-canvas ref)
      (generix.icons::clear-scaled-icon-cache))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Wave 2B Shell, JSON, Icons & Image Codecs")
  (with-temp-dir (dir "perf-shell-codecs-")
    (shell-presentation-tests dir))
  (shell-pty-and-bounds-tests)
  (json-parser-tests)
  (codec-and-icon-tests))
