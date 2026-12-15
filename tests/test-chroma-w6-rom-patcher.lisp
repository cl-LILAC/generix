;;;; Standalone test suite for Wave 6 Track 3:
;;;; Live SM83/Hex ROM Patcher, Revertible Patch Ledger, Standard IPS Codec,
;;;; CHROMA Lisp Patch Exporter, and Motif `ui-chroma-rom-patcher` (0-B idle).
;;;;
;;;; Works both standalone and after integration wires generix.asd.
;;;; Run with:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-w6-rom-patcher.lisp

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(let* ((root (make-pathname :name nil :type nil :version nil
                            :directory (butlast (pathname-directory *load-truename*))
                            :defaults *load-truename*)))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/chroma")
  (let ((sym (find-symbol "CHROMA-ASSEMBLE-PATCH-SPEC" :generix.chroma)))
    (unless (and sym (fboundp sym))
      (load (merge-pathnames "apps/chroma/rom-patcher.lisp" root)))))

(defpackage #:generix.chroma-w6-rom-patcher-tests
  (:use #:cl #:generix.test-helpers #:generix.chroma)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui  #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th  #:generix.theme)))

(in-package #:generix.chroma-w6-rom-patcher-tests)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun u8 (&rest bytes)
  (let ((v (make-array (length bytes) :element-type '(unsigned-byte 8))))
    (loop for b in bytes for i from 0 do (setf (aref v i) b))
    v))

;;; ---------------------------------------------------------------------------
;;; 1. Patch Spec Assembler (Hex & CHROMA SM83 Lisp)
;;; ---------------------------------------------------------------------------

(defun test-assemble-patch-spec ()
  ;; Hex byte strings (spaces, $, commas, 0x, contiguous)
  (let ((h1 (chroma-assemble-patch-spec "00 00 3E 63"))
        (h2 (chroma-assemble-patch-spec "$AF,$EA,$00,$C0"))
        (h3 (chroma-assemble-patch-spec "0xC3 0x50 0x01"))
        (h4 (chroma-assemble-patch-spec "003E63C9")))
    (run-check "chroma-assemble-patch-spec parses hex byte strings (spaces, $, commas, 0x, contiguous)"
      (and (vectorp h1) (not (stringp h1)) (equalp h1 (u8 #x00 #x00 #x3E #x63))
           (equalp h2 (u8 #xAF #xEA #x00 #xC0))
           (equalp h3 (u8 #xC3 #x50 #x01))
           (equalp h4 (u8 #x00 #x3E #x63 #xC9)))))

  ;; CHROMA SM83 Lisp instruction strings & quoted form lists
  (let ((s1 (chroma-assemble-patch-spec "(nop) (ld :a 99) (ret)"))
        (s2 (chroma-assemble-patch-spec '((nop) (ld :a #x63) (ret))))
        (s3 (chroma-assemble-patch-spec '(ld :a #x42)))
        (s4 (chroma-assemble-patch-spec "(local-label .loop) (dec :a) (jr :nz .loop) (ret)"
                                        :org #x0200)))
    (run-check "chroma-assemble-patch-spec assembles CHROMA SM83 Lisp strings, lists, and local jr loops"
      (and (equalp s1 (u8 #x00 #x3E #x63 #xC9))
           (equalp s2 (u8 #x00 #x3E #x63 #xC9))
           (equalp s3 (u8 #x3E #x42))
           ;; DEC A = 3D (1B), JR NZ, -3 (FD) = 20 FD (2B), RET = C9 (1B)
           (equalp s4 (u8 #x3D #x20 #xFD #xC9)))))

  ;; Raw byte vectors and integer lists
  (let ((v1 (chroma-assemble-patch-spec (u8 #xAF #xC9)))
        (v2 (chroma-assemble-patch-spec '(#x00 #xC9))))
    (run-check "chroma-assemble-patch-spec accepts raw byte vectors and integer lists"
      (and (vectorp v1) (not (stringp v1)) (equalp v1 (u8 #xAF #xC9))
           (equalp v2 (u8 #x00 #xC9))))))

;;; ---------------------------------------------------------------------------
;;; 2. Live Patch Ledger (Mock & SameBoy): Apply, Toggle, Revert All
;;; ---------------------------------------------------------------------------

(defun test-live-patch-ledger-mock ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (ledger (make-chroma-patch-ledger :rom-name "mock.gbc")))
    ;; Seed known original bytes at ROM0 $0150, ROMX bank 1 $4010, and WRAM $C020
    (gbc:gbc-write-region m :rom #x0150 (u8 #x11 #x22 #x33 #x44))
    (gbc:gbc-write-region m :rom #x4010 (u8 #xAA #xBB #xCC))
    (gbc:gbc-write-u8 m #xC020 #x05)
    (gbc:gbc-write-u8 m #xC021 #x06)

    ;; Apply ROM0 patch
    (let ((e1 (chroma-apply-rom-patch ledger m #x0150 "(nop) (ld :a #x63) (ret)"
                                      :label "Hero Infinite HP")))
      (run-check "chroma-apply-rom-patch writes ROM0 bytes and snapshots originals"
        (and (= (getf e1 :id) 1)
             (eq (getf e1 :region) :rom)
             (= (getf e1 :bank) 0)
             (= (getf e1 :rom-offset) #x0150)
             (getf e1 :enabled-p)
             (equalp (getf e1 :original-bytes) (u8 #x11 #x22 #x33 #x44))
             (equalp (getf e1 :patched-bytes) (u8 #x00 #x3E #x63 #xC9))
             (equalp (gbc:gbc-read-region m :rom #x0150 4) (u8 #x00 #x3E #x63 #xC9)))))

    ;; Apply ROMX banked patch + WRAM :bus patch
    (let ((e2 (chroma-apply-rom-patch ledger m #x4010 "00 00 00" :bank 1 :label "Bank1 NOP"))
          (e3 (chroma-apply-rom-patch ledger m #xC020 "63 63" :label "WRAM Lives=99")))
      (run-check "chroma-apply-rom-patch handles ROMX banked offset and >= $8000 :bus writes"
        (and (eq (getf e2 :region) :rom)
             (= (getf e2 :bank) 1)
             (= (getf e2 :rom-offset) #x4010)
             (equalp (gbc:gbc-read-region m :rom #x4010 3) (u8 #x00 #x00 #x00))
             (eq (getf e3 :region) :bus)
             (= (gbc:gbc-read-u8 m #xC020) #x63)
             (= (gbc:gbc-read-u8 m #xC021) #x63)
             (= (length (patch-ledger-entries ledger)) 3))))

    ;; Toggle patch #1 OFF -> original bytes restored; toggle ON -> patched bytes back
    (let ((t-off (chroma-toggle-rom-patch ledger m 1)))
      (run-check "chroma-toggle-rom-patch OFF restores exact original bytes"
        (and (not (getf t-off :enabled-p))
             (equalp (gbc:gbc-read-region m :rom #x0150 4) (u8 #x11 #x22 #x33 #x44)))))
    (let ((t-on (chroma-toggle-rom-patch ledger m 1)))
      (run-check "chroma-toggle-rom-patch ON re-applies exact patched bytes"
        (and (getf t-on :enabled-p)
             (equalp (gbc:gbc-read-region m :rom #x0150 4) (u8 #x00 #x3E #x63 #xC9)))))

    ;; Overlapping patch on $0150 + revert-all unwinds LIFO back to original #x11 #x22 #x33 #x44
    (chroma-apply-rom-patch ledger m #x0150 "C9" :label "Override $0150")
    (let ((cnt (chroma-revert-all-patches ledger m)))
      (run-check "chroma-revert-all-patches unwinds all active patches (incl. overlaps) back to originals"
        (and (= cnt 4)
             (every (lambda (e) (not (getf e :enabled-p))) (patch-ledger-entries ledger))
             (equalp (gbc:gbc-read-region m :rom #x0150 4) (u8 #x11 #x22 #x33 #x44))
             (equalp (gbc:gbc-read-region m :rom #x4010 3) (u8 #xAA #xBB #xCC))
             (= (gbc:gbc-read-u8 m #xC020) #x05)
             (= (gbc:gbc-read-u8 m #xC021) #x06))))))

(defun test-live-patch-ledger-sameboy ()
  (if (not (gbc:sameboy-available-p))
      (run-check "SameBoy live ROM patch test skipped (libgenerix_sameboy.so unavailable)" t)
      (with-temp-dir (dir "chroma-patch-sb-")
        (let* ((prog (build-chroma-demo-rom))
               (rom-path (merge-pathnames "demo_patch.gbc" dir))
               (m (gbc:make-sameboy-machine))
               (ledger (make-chroma-patch-ledger :rom-name "demo_patch.gbc")))
          (unwind-protect
               (progn
                 (write-rom-files prog rom-path)
                 (gbc:gbc-load-rom m rom-path)
                 (let ((orig (gbc:gbc-read-region m :rom #x0150 3)))
                   (chroma-apply-rom-patch ledger m #x0150 "(nop) (nop) (nop)" :label "SB NOP3")
                   (let ((after-apply (gbc:gbc-read-region m :rom #x0150 3)))
                     (chroma-revert-all-patches ledger m)
                     (let ((after-revert (gbc:gbc-read-region m :rom #x0150 3)))
                       (run-check "SameBoy live ROM patch applies and reverts cleanly"
                         (and (equalp after-apply (u8 #x00 #x00 #x00))
                              (equalp after-revert orig)))))))
            (ignore-errors (gbc:gbc-close m)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Standard IPS Codec (Normal, RLE, #x454F46 EOF Guard, File I/O)
;;; ---------------------------------------------------------------------------

(defun test-ips-codec ()
  (with-temp-dir (dir "chroma-ips-test-")
    (let* ((m (gbc:make-mock-gbc-machine))
           (ledger (make-chroma-patch-ledger :rom-name "ips_test.gbc")))
      ;; Enabled ROM patch, disabled ROM patch (excluded), WRAM :bus patch (excluded)
      (chroma-apply-rom-patch ledger m #x0150 "(nop) (ld :a #x63) (ret)" :label "P1")
      (chroma-apply-rom-patch ledger m #x0200 "AA BB" :label "P2-disabled")
      (chroma-toggle-rom-patch ledger m 2)
      (chroma-apply-rom-patch ledger m #xC000 "12 34" :label "WRAM-bus")
      ;; Long uniform run (24 NOPs -> triggers RLE record encoding!)
      (let ((nops24 (make-array 24 :element-type '(unsigned-byte 8) :initial-element #x00)))
        (chroma-apply-rom-patch ledger m #x0300 nops24 :label "NOP-sled-24"))

      (let* ((ips (encode-ips-patch ledger))
             (decoded (decode-ips-patch ips)))
        (run-check "encode-ips-patch / decode-ips-patch round-trips enabled :rom entries & RLE runs"
          (and (= (aref ips 0) #x50) (= (aref ips 4) #x48) ; "PATCH"
               (= (aref ips (- (length ips) 3)) #x45)      ; "EOF"
               (= (aref ips (- (length ips) 2)) #x4F)
               (= (aref ips (- (length ips) 1)) #x46)
               ;; RLE made 24-byte sled only 8 bytes (3 off + 2 zero + 2 len + 1 val) vs 29 literal!
               (< (length ips) 32)
               (= (length decoded) 2)
               (= (getf (first decoded) :offset) #x0150)
               (equalp (getf (first decoded) :bytes) (u8 #x00 #x3E #x63 #xC9))
               (= (getf (second decoded) :offset) #x0300)
               (= (length (getf (second decoded) :bytes)) 24)
               (every #'zerop (getf (second decoded) :bytes)))))

      ;; Direct hand-crafted RLE IPS stream decoding
      (let* ((raw-rle (u8 #x50 #x41 #x54 #x43 #x48         ; "PATCH"
                          #x00 #x02 #x00                   ; offset $000200
                          #x00 #x00                        ; size = 0 -> RLE
                          #x00 #x08 #xEA                   ; count = 8, value = $EA
                          #x45 #x4F #x46))                 ; "EOF"
             (recs (decode-ips-patch raw-rle)))
        (run-check "decode-ips-patch decodes standard IPS RLE records accurately"
          (and (= (length recs) 1)
               (= (getf (first recs) :offset) #x0200)
               (equalp (getf (first recs) :bytes)
                       (u8 #xEA #xEA #xEA #xEA #xEA #xEA #xEA #xEA)))))

      ;; #x454F46 ("EOF") offset guard!
      (let* ((eof-entry (list (list :offset #x454F46 :bytes (u8 #xDE #xAD) :prev-byte #x99)))
             (ips-eof (encode-ips-patch eof-entry))
             (dec-eof (decode-ips-patch ips-eof)))
        (run-check "encode-ips-patch guards #x454F46 ('EOF') offset by backing up to #x454F45"
          (and (= (length dec-eof) 1)
               (= (getf (first dec-eof) :offset) #x454F45)
               (equalp (getf (first dec-eof) :bytes) (u8 #x99 #xDE #xAD)))))

      ;; File write + read-back round-trip
      (let ((out-path (merge-pathnames "hack.ips" dir)))
        (multiple-value-bind (p sz) (write-ips-patch-file ledger out-path)
          (let ((disk-bytes (with-open-file (in p :element-type '(unsigned-byte 8))
                              (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
                                (read-sequence b in)
                                b))))
            (run-check "write-ips-patch-file writes exact IPS file readable by decode-ips-patch"
              (and (probe-file p)
                   (= sz (length disk-bytes))
                   (= (length (decode-ips-patch disk-bytes)) 2)))))))))

;;; ---------------------------------------------------------------------------
;;; 4. CHROMA Lisp Exporter (`export-patch-ledger-chroma`)
;;; ---------------------------------------------------------------------------

(defun test-export-patch-ledger-chroma ()
  (let* ((m1 (gbc:make-mock-gbc-machine))
         (ledger (make-chroma-patch-ledger :rom-name "export_test.gbc")))
    (chroma-apply-rom-patch ledger m1 #x0150 "(nop) (ret)" :label "FastReturn")
    (chroma-apply-rom-patch ledger m1 #x0160 "FF" :label "DisabledOne")
    (chroma-toggle-rom-patch ledger m1 2)
    (let ((src (export-patch-ledger-chroma ledger)))
      (run-check "export-patch-ledger-chroma emits clean CHROMA Lisp for enabled patches only"
        (and (stringp src)
             (not (null (search "chroma-apply-rom-patch" src)))
             (not (null (search "#x0150" src)))
             (not (null (search "FastReturn" src)))
             (null (search "DisabledOne" src)))))))

;;; ---------------------------------------------------------------------------
;;; 5. Motif `ui-chroma-rom-patcher` Render, Clicks & Strictly 0-B Idle Gate
;;; ---------------------------------------------------------------------------

(defun test-ui-rom-patcher ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (patcher (make-instance 'ui-chroma-rom-patcher
                                 :machine m
                                 :target-address #x0150))
         (root (make-instance 'ui:ui-root :children (list patcher)))
         (canvas (cvs:make-rgba-canvas 540 260))
         (theme (th:active-theme)))
    (gbc:gbc-write-region m :rom #x0150 (u8 #x12 #x34 #x56))
    (unwind-protect
         (progn
           (ui:ui-layout root 0 0 540 260)
           (ui:ui-render root canvas theme root)
           (let* ((n (* 540 260 4))
                  (octs (make-array n :element-type '(unsigned-byte 8)))
                  (sap (cvs:canvas-sap canvas)))
             (dotimes (i n) (setf (aref octs i) (sb-sys:sap-ref-8 sap i)))
             (run-check "ui-chroma-rom-patcher lays out and renders quick-hack buttons & ledger"
               (and (>= (ui:ui-w patcher) 480)
                    (>= (ui:ui-h patcher) 220)
                    (> (distinct-octet-count octs) 3))))

           ;; Click button 3 ("LD A,$63") -> applies 3E 63 at $0150
           (multiple-value-bind (bx by bw bh) (generix.chroma::%rp-button-rect 3)
             (declare (ignore bw bh))
             (ui:ui-handle-pointer patcher :press (+ (ui:ui-x patcher) bx 4)
                                   (+ (ui:ui-y patcher) by 4) 272 0))
           (let ((after-click (gbc:gbc-read-region m :rom #x0150 2)))
             ;; Click row 0 in patch ledger -> toggles patch OFF -> restores #x12 #x34
             (ui:ui-handle-pointer patcher :press (+ (ui:ui-x patcher) 20)
                                   (+ (ui:ui-y patcher) generix.chroma::+rp-list-y+ 4) 272 0)
             (let ((after-toggle (gbc:gbc-read-region m :rom #x0150 2)))
               ;; Click row 0 again (ON), then EXPORT IPS (btn 5), SEND->CODE (btn 6), REVERT ALL (btn 4)
               (ui:ui-handle-pointer patcher :press (+ (ui:ui-x patcher) 20)
                                     (+ (ui:ui-y patcher) generix.chroma::+rp-list-y+ 4) 272 0)
               (dolist (btn '(5 6 4))
                 (multiple-value-bind (bx by bw bh) (generix.chroma::%rp-button-rect btn)
                   (declare (ignore bw bh))
                   (ui:ui-handle-pointer patcher :press (+ (ui:ui-x patcher) bx 4)
                                         (+ (ui:ui-y patcher) by 4) 272 0)))
               (run-check "ui-chroma-rom-patcher quick-hack clicks, row toggle, IPS export, SEND->CODE, and REVERT ALL work"
                 (and (equalp after-click (u8 #x3E #x63))
                      (equalp after-toggle (u8 #x12 #x34))
                      (equalp (gbc:gbc-read-region m :rom #x0150 2) (u8 #x12 #x34))
                      (let ((ips (generix.chroma::%rp-last-ips-octets patcher)))
                        (and (vectorp ips) (not (stringp ips)) (>= (length ips) 8)))
                      (plusp (length (generix.chroma::%rp-last-chroma-code patcher)))))))

           ;; Strictly 0-B idle allocation gate for cache check & repeated ui-render!
           (loop repeat 8 do
             (generix.chroma::%rp-ensure-cache patcher)
             (ui:ui-render patcher canvas theme root))
           (sb-ext:gc :full t)
           (let ((c0 (sb-ext:get-bytes-consed)))
             (loop repeat 1024 do
               (generix.chroma::%rp-ensure-cache patcher))
             (let ((cache-bytes (- (sb-ext:get-bytes-consed) c0))
                   (r0 (sb-ext:get-bytes-consed)))
               (loop repeat 64 do
                 (ui:ui-render patcher canvas theme root))
               (let ((render-bytes (- (sb-ext:get-bytes-consed) r0)))
                 (run-check "ui-chroma-rom-patcher allocates 0 B on idle cache checks & idle renders"
                   (and (zerop cache-bytes)
                        (zerop render-bytes)))))))
      (cvs:destroy-rgba-canvas canvas))))

;;; ---------------------------------------------------------------------------
;;; Entry Point
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w6-rom-patcher")
  (test-assemble-patch-spec)
  (test-live-patch-ledger-mock)
  (test-live-patch-ledger-sameboy)
  (test-ips-codec)
  (test-export-patch-ledger-chroma)
  (test-ui-rom-patcher))
