;;;; Standalone test suite for Wave 3 Track 2:
;;;; Linux evdev Gamepad FFI & 60 Hz Circular Rewind Ring Buffer.
;;;;
;;;; Works both standalone and after integration wires generix.asd.
;;;; Run with:
;;;;   sbcl --noinform --non-interactive --load tests/test-gbc-gamepad-rewind.lisp

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(let* ((root (make-pathname :name nil :type nil :version nil
                            :directory (butlast (pathname-directory *load-truename*))
                            :defaults *load-truename*)))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/gbc-studio")
  (let ((sym (find-symbol "MAKE-GBC-REWIND-BUFFER" :generix.gbc-studio)))
    (unless (and sym (fboundp sym))
      (load (merge-pathnames "apps/gbc-studio/gamepad-rewind.lisp" root)))))

(defpackage #:generix.gbc-gamepad-rewind-tests
  (:use #:cl #:generix.test-helpers #:generix.gbc-studio))

(in-package #:generix.gbc-gamepad-rewind-tests)

;;; ---------------------------------------------------------------------------
;;; 1. Gamepad API & 0 B Hot-Path Allocation Tests
;;; ---------------------------------------------------------------------------

(defun test-gamepad-api ()
  (run-check "*gbc-gamepad-mapping* includes standard GBC buttons and L1 rewind binding"
    (and (listp *gbc-gamepad-mapping*)
         (eq (cdr (assoc :south *gbc-gamepad-mapping*)) :a)
         (eq (cdr (assoc :east *gbc-gamepad-mapping*)) :b)
         (eq (cdr (assoc :start *gbc-gamepad-mapping*)) :start)
         (eq (cdr (assoc :select *gbc-gamepad-mapping*)) :select)
         (eq (cdr (assoc :l1 *gbc-gamepad-mapping*)) :rewind)))

  (run-check "Gamepad lifecycle functions work gracefully regardless of hardware/.so presence"
    (let* ((avail (gbc-gamepad-available-p))
           (cnt (gbc-gamepad-device-count))
           (rescanned (gbc-gamepad-rescan))
           (bad-name-hi (gbc-gamepad-device-name 999))
           (bad-name-neg (gbc-gamepad-device-name -1)))
      (multiple-value-bind (mask extra) (gbc-gamepad-poll-mask)
        (and (typep avail 'boolean)
             (integerp cnt) (>= cnt 0)
             (integerp rescanned) (>= rescanned 0)
             (null bad-name-hi)
             (null bad-name-neg)
             (integerp mask) (<= 0 mask #xFF)
             (integerp extra) (>= extra 0)))))

  (run-check "gbc-gamepad-poll-mask allocates 0 B across 4,096 calls when disabled"
    (let ((*gbc-gamepad-enabled-p* nil)
          (all-zero t))
      (loop repeat 32 do (gbc-gamepad-poll-mask))
      (sb-ext:gc :full t)
      (let ((start (sb-ext:get-bytes-consed)))
        (loop repeat 4096 do
          (multiple-value-bind (m e) (gbc-gamepad-poll-mask)
            (unless (and (zerop m) (zerop e))
              (setf all-zero nil))))
        (and all-zero
             (zerop (- (sb-ext:get-bytes-consed) start))))))

  (run-check "gbc-gamepad-poll-mask allocates 0 B across 4,096 calls in warm enabled hot path"
    (let ((*gbc-gamepad-enabled-p* t))
      (loop repeat 32 do (gbc-gamepad-poll-mask))
      (sb-ext:gc :full t)
      (let ((start (sb-ext:get-bytes-consed)))
        (loop repeat 4096 do
          (gbc-gamepad-poll-mask))
        (zerop (- (sb-ext:get-bytes-consed) start)))))

  (run-check "gbc-gamepad-close is safe and idempotent"
    (and (null (gbc-gamepad-close))
         (null (gbc-gamepad-close)))))

;;; ---------------------------------------------------------------------------
;;; 2. Rewind Ring Buffer Tests on Mock Machine
;;; ---------------------------------------------------------------------------

(defun test-rewind-mock-machine ()
  (let ((buf (make-gbc-rewind-buffer))
        (m (make-mock-gbc-machine)))
    (run-check "make-gbc-rewind-buffer defaults to capacity=180, interval=4, count=0"
      (and (typep buf 'gbc-rewind-buffer)
           (= (rewind-capacity buf) 180)
           (= (rewind-interval-frames buf) 4)
           (= (rewind-count buf) 0)
           (not (gbc-rewind-can-step-back-p buf))
           (null (gbc-rewind-step-back buf m))))

    ;; Interval sampling: 12 frames with interval=4 -> 3 snapshots
    (let ((pushed 0))
      (dotimes (i 12)
        (gbc-step-frame m)
        (gbc-write-u8 m #xC010 (+ 100 i))
        (when (gbc-rewind-push buf m)
          (incf pushed)))
      (run-check "Interval sampling (interval=4) records 3 snapshots across 12 frames"
        (and (= pushed 3)
             (= (rewind-count buf) 3)
             (gbc-rewind-can-step-back-p buf)
             (null (gbc-list-save-slots m)))))

    ;; Force push records immediately even mid-interval
    (gbc-step-frame m)
    (gbc-write-u8 m #xC010 #xEE)
    (run-check "gbc-rewind-push :force t records immediately and increments count"
      (and (gbc-rewind-push buf m :force t)
           (= (rewind-count buf) 4)))

    ;; Step back restores forced snapshot (#xEE, frame 13), then frame 12 (#x6F = 111), frame 8 (107), frame 4 (103)
    (gbc-step-frame m)
    (gbc-write-u8 m #xC010 #xFF)
    (run-check "gbc-rewind-step-back restores exact WRAM & frame counts in LIFO order"
      (let (ok1 ok2 ok3 ok4 f1 w1 f2 w2 f3 w3 f4 w4)
        (setf ok1 (gbc-rewind-step-back buf m)
              f1 (cpu-frame-count (gbc-snapshot-cpu m))
              w1 (gbc-read-u8 m #xC010))
        (setf ok2 (gbc-rewind-step-back buf m)
              f2 (cpu-frame-count (gbc-snapshot-cpu m))
              w2 (gbc-read-u8 m #xC010))
        (setf ok3 (gbc-rewind-step-back buf m)
              f3 (cpu-frame-count (gbc-snapshot-cpu m))
              w3 (gbc-read-u8 m #xC010))
        (setf ok4 (gbc-rewind-step-back buf m)
              f4 (cpu-frame-count (gbc-snapshot-cpu m))
              w4 (gbc-read-u8 m #xC010))
        (and ok1 (= f1 13) (= w1 #xEE)
             ok2 (= f2 12) (= w2 111)
             ok3 (= f3 8)  (= w3 107)
             ok4 (= f4 4)  (= w4 103)
             (= (rewind-count buf) 0)
             (not (gbc-rewind-can-step-back-p buf))
             (null (gbc-rewind-step-back buf m))))))

  ;; Circular wrap-around test (capacity=3, interval=1, push 5 snapshots -> keeps 3, 4, 5)
  (let ((ring (make-gbc-rewind-buffer :capacity 3 :interval-frames 1))
        (m (make-mock-gbc-machine)))
    (loop for step from 1 to 5 do
      (gbc-step-frame m)
      (gbc-write-u8 m #xC020 (* step 10))
      (gbc-rewind-push ring m))
    (run-check "Ring wrap-around caps rewind-count at capacity=3 and retains newest 3 snapshots (5, 4, 3)"
      (let ((c-before (rewind-count ring))
            (restored nil))
        (loop while (gbc-rewind-step-back ring m)
              do (push (cons (cpu-frame-count (gbc-snapshot-cpu m))
                             (gbc-read-u8 m #xC020))
                       restored))
        (and (= c-before 3)
             (equal (nreverse restored) '((5 . 50) (4 . 40) (3 . 30)))
             (= (rewind-count ring) 0))))

    ;; Clear & closed-machine safety
    (gbc-rewind-push ring m :force t)
    (gbc-rewind-push ring m :force t)
    (gbc-rewind-clear ring)
    (run-check "gbc-rewind-clear empties buffer cleanly and closed machines fail-safe to NIL"
      (let ((cleared-ok (and (= (rewind-count ring) 0)
                             (not (gbc-rewind-can-step-back-p ring))
                             (null (gbc-rewind-step-back ring m)))))
        (gbc-rewind-push ring m :force t)
        (gbc-close m)
        (and cleared-ok
             (null (gbc-rewind-push ring m :force t))
             (null (gbc-rewind-step-back ring m)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Live SameBoy Rewind Test (when libgenerix_gbc.so is available)
;;; ---------------------------------------------------------------------------

(defun make-frame-counter-cgb-rom ()
  "Construct a minimal valid 32 KiB CGB ROM that increments WRAM $C000 once per VBlank."
  (let ((rom (make-array 32768 :element-type '(unsigned-byte 8) :initial-element #xFF))
        (logo #(#xCE #xED #x66 #x66 #xCC #x0D #x00 #x0B #x03 #x73 #x00 #x83 #x00 #x0C #x00 #x0D
                #x00 #x08 #x11 #x1F #x88 #x89 #x00 #x0E #xDC #xCC #x6E #xE6 #xDD #xDD #xD9 #x99
                #xBB #xBB #x67 #x63 #x6E #x0E #xEC #xCC #xDD #xDC #x99 #x9F #xBB #xB9 #x33 #x3E))
        ;; $0150: di; ld sp,$FFFE; ld a,$91; ldh [$40],a; xor a; ld [$C000],a;
        ;; .loop ($015C): ldh a,[$44]; cp 144; jr c,.loop; ld hl,$C000; inc [hl];
        ;; .waitEnd ($0166): ldh a,[$44]; cp 144; jr nc,.waitEnd; jr .loop
        (code #(#xF3 #x31 #xFE #xFF #x3E #x91 #xE0 #x40 #xAF #xEA #x00 #xC0
                #xF0 #x44 #xFE #x90 #x38 #xFA #x21 #x00 #xC0 #x34
                #xF0 #x44 #xFE #x90 #x30 #xFA #x18 #xEE)))
    ;; Entry stub at $0100: NOP; JP $0150
    (setf (aref rom #x0100) #x00
          (aref rom #x0101) #xC3
          (aref rom #x0102) #x50
          (aref rom #x0103) #x01)
    ;; Nintendo logo $0104..$0133
    (replace rom logo :start1 #x0104)
    ;; Title + CGB-only header $0134..$014C
    (loop for i from #x0134 to #x014C do (setf (aref rom i) 0))
    (loop for ch across "REWINDTEST" for i from #x0134 do (setf (aref rom i) (char-code ch)))
    (setf (aref rom #x0143) #xC0
          (aref rom #x0147) #x19
          (aref rom #x0148) #x00
          (aref rom #x0149) #x00)
    ;; Header checksum at $014D
    (let ((chk 0))
      (loop for a from #x0134 to #x014C
            do (setf chk (logand (- chk (aref rom a) 1) #xFF)))
      (setf (aref rom #x014D) chk))
    ;; Program code at $0150
    (replace rom code :start1 #x0150)
    rom))

(defun test-rewind-sameboy-machine ()
  (when (sameboy-available-p)
    (let ((m (make-sameboy-machine :model :cgb-e))
          (buf (make-gbc-rewind-buffer :capacity 16 :interval-frames 4)))
      (unwind-protect
           (progn
             (gbc-load-rom-octets m (make-frame-counter-cgb-rom) :title "REWINDTEST")
             ;; Wait >= 90 frames so cgb_boot_fast finishes and $C000 ticks steadily
             (gbc-step-frames m 90)
             (let ((base-counter (gbc-read-u8 m #xC000)))
               (gbc-rewind-push buf m :force t)
               (loop repeat 12 do
                 (gbc-step-frame m)
                 (gbc-rewind-push buf m))
               (let ((later-counter (gbc-read-u8 m #xC000))
                     (cnt-after-push (rewind-count buf)))
                 (run-check "Live SameBoy: rewind ring records 4 snapshots and restores exact WRAM state across step-backs"
                   (let ((ok1 (gbc-rewind-step-back buf m))
                         (ok2 (gbc-rewind-step-back buf m))
                         (ok3 (gbc-rewind-step-back buf m))
                         (ok4 (gbc-rewind-step-back buf m))
                         (restored-counter (gbc-read-u8 m #xC000)))
                     (and (/= later-counter base-counter)
                          (= cnt-after-push 4)
                          ok1 ok2 ok3 ok4
                          (= restored-counter base-counter)
                          (= (rewind-count buf) 0)
                          (null (gbc-list-save-slots m))))))))
        (gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; Entry Point
;;; ---------------------------------------------------------------------------

(with-checks ("gbc-gamepad-and-rewind")
  (test-gamepad-api)
  (test-rewind-mock-machine)
  (test-rewind-sameboy-machine))
