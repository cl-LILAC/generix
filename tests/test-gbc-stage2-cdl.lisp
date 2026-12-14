;;;; Standalone test suite for Wave 4 Track 3:
;;;;   - Stage-2 Symbolic CDL Lifter (LIFT-ROM-TO-CHROMA-STAGE2 & :STAGE 2)
;;;;     * Hardware I/O register constants (+rLCDC+, +rLY+, +rJOYP+/rP1, +rIE+, ...)
;;;;     * Semantic interrupt/entry/routine/local labels (vblank_isr, entry_0100,
;;;;       rst_00..38, sub_B<bank>_<addr>, loc_B<bank>_<addr>)
;;;;     * Detected CGB RGB555 palette & 2bpp tile annotations
;;;;     * Bit-for-bit EQUALP re-assembly on live SameBoy chroma-demo & chroma-quest
;;;;   - CDL-BANK-COVERAGE-SUMMARY per-bank & total coverage summaries
;;;;   - UI-GBC-CDL-VIEW Motif widget rendering, click controls, and 0-B idle gate
;;;;
;;;;   HOME=/tmp/generix-test-gbc-stage2-cdl sbcl --noinform --non-interactive \
;;;;     --load tests/test-gbc-stage2-cdl.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-gbc-stage2-cdl")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*gbc-stage2-cdl-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*gbc-stage2-cdl-test-root*)
(setf *default-pathname-defaults* cl-user::*gbc-stage2-cdl-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*gbc-stage2-cdl-test-root*))
(asdf:load-system :generix/chroma)

;; Standalone compatibility if generix.asd has not wired the updated cdl-lifter.lisp yet
(unless (fboundp 'generix.gbc-studio:lift-rom-to-chroma-stage2)
  (load (merge-pathnames "apps/gbc-studio/cdl-lifter.lisp" cl-user::*gbc-stage2-cdl-test-root*)))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.gbc-stage2-cdl-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:gbc    #:generix.gbc-studio)
                    (#:chroma #:generix.chroma)
                    (#:ui     #:generix.ui)
                    (#:cvs    #:generix.canvas)
                    (#:th     #:generix.theme)))
(in-package #:generix.gbc-stage2-cdl-tests)

(setf *failure-limit* nil)

(defmacro check (label form)
  `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun %eval-lifted-chroma-file (path builder-symbol-name)
  "Load lifted CHROMA source PATH and invoke BUILDER-SYMBOL-NAME in #:generix.chroma."
  (let ((*package* (find-package :generix.chroma)))
    (load path :verbose nil :print nil)
    (let ((sym (find-symbol (string-upcase builder-symbol-name) :generix.chroma)))
      (unless (and sym (fboundp sym))
        (error "Lifted builder ~A was not defined in #:generix.chroma" builder-symbol-name))
      (funcall sym))))

(defun %synthetic-cdl-for-rom (rom &key (code-end #x0220))
  "Fallback synthetic CDL marking VBlank vector ($0040..$0042), entry ($0100..$0103),
and main startup/loop code ($0150..CODE-END) when SameBoy CDL FFI is absent."
  (let ((flags (make-array (length rom) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for a from #x0040 to #x0042
          when (< a (length flags))
            do (setf (aref flags a)
                     (logior gbc:+cdl-flag-code+
                             (if (= a #x0040) gbc:+cdl-flag-entry+ 0))))
    (loop for a from #x0100 to #x0103
          when (< a (length flags))
            do (setf (aref flags a)
                     (logior gbc:+cdl-flag-code+
                             (if (= a #x0100) gbc:+cdl-flag-entry+ 0))))
    (loop for a from #x0150 below (min code-end (length flags))
          do (setf (aref flags a)
                   (logior gbc:+cdl-flag-code+
                           (if (= a #x0150) gbc:+cdl-flag-entry+ 0))))
    flags))

(defun %record-live-cdl-if-available (rom title &key (warmup-frames 85) (input-frames 20))
  "Record live SameBoy CDL flags for ROM when libgenerix_gbc.so + CDL symbols exist,
or return NIL if running without SameBoy."
  (when (and (gbc:sameboy-available-p)
             (gbc::%cdl-foreign-available-p))
    (let ((m (gbc:make-gbc-machine :model :cgb-e :backend :sameboy)))
      (unwind-protect
           (progn
             (gbc:gbc-load-rom-octets m rom :title title)
             (gbc:gbc-cdl-start m)
             ;; Step >= 90 frames past CGB boot ROM so Start, VBlank, and main loop run
             (gbc:gbc-step-frames m warmup-frames)
             (setf (gbc:gbc-key-mask m) (logior gbc:+gbc-key-right+ gbc:+gbc-key-a+))
             (gbc:gbc-step-frames m input-frames)
             (setf (gbc:gbc-key-mask m) 0)
             (gbc:gbc-step-frames m 5)
             (gbc:gbc-cdl-snapshot m))
        (ignore-errors (gbc:gbc-close m))))))

(defun %canvas-non-uniform-p (canvas)
  "True when CANVAS contains at least 2 distinct pixel bytes (proving rendering drew content)."
  (let* ((w (cvs:canvas-width canvas))
         (h (cvs:canvas-height canvas))
         (sap (cvs:canvas-sap canvas))
         (n (* w h 4)))
    (when (and sap (>= n 8))
      (let ((first-word (sb-sys:sap-ref-32 sap 0)))
        (loop for off from 4 below n by 4
              when (/= (sb-sys:sap-ref-32 sap off) first-word)
                return t)))))

(defun %click-cdl-button (view btn-index)
  (multiple-value-bind (bx by bw bh) (gbc::%cdl-view-button-rect view btn-index)
    (ui:ui-handle-pointer view :press
                          (+ (ui:ui-x view) bx (floor bw 2))
                          (+ (ui:ui-y view) by (floor bh 2))
                          272 0)))

;;; ---------------------------------------------------------------------------
;;; Suite
;;; ---------------------------------------------------------------------------

(with-checks ("gbc-stage2-cdl")
  ;; -------------------------------------------------------------------------
  ;; 1. Exports & Stage-1 backward compatibility
  ;; -------------------------------------------------------------------------
  (check "Wave 4 Track 3 symbols are exported and defined"
         (and (fboundp 'gbc:lift-rom-to-chroma-stage2)
              (fboundp 'gbc:cdl-bank-coverage-summary)
              (find-class 'gbc:ui-gbc-cdl-view nil)))

  ;; -------------------------------------------------------------------------
  ;; 2. Stage-2 Symbolic Lifting on chroma-demo (live SameBoy + bit-exact EQUALP)
  ;; -------------------------------------------------------------------------
  (let* ((demo-prog (chroma:chroma-demo))
         (demo-rom (chroma:program-rom-octets demo-prog))
         (demo-sym (chroma:program-symbol-table demo-prog))
         (live-demo-cdl (%record-live-cdl-if-available demo-rom "CHROMADEMO"))
         (demo-cdl (or live-demo-cdl (%synthetic-cdl-for-rom demo-rom :code-end #x0240))))
    (unless live-demo-cdl
      (format t "~&[INFO] SameBoy CDL unavailable; using synthetic CDL for chroma-demo.~%"))

    (let* ((s1-src (gbc:lift-rom-to-chroma demo-rom demo-cdl :program-name "compat-s1-demo"))
           (s2-via-kw (gbc:lift-rom-to-chroma demo-rom demo-cdl :program-name "s2-demo" :stage 2))
           (s2-direct (gbc:lift-rom-to-chroma-stage2 demo-rom demo-cdl :program-name "s2-demo")))
      (check "lift-rom-to-chroma remains Stage-1 by default and delegates :stage 2 to Stage-2"
             (and (search "Stage-1 Deterministic CDL Lifter" s1-src)
                  (search "Stage-2 Symbolic CDL Lifter" s2-direct)
                  (string= s2-via-kw s2-direct)))

      (check "Stage-2 chroma-demo maps hardware I/O registers (+rLCDC+, +rLY+, +rBCPS+/+rVBK+/+rIE+)"
             (and (search "+rLCDC+" s2-direct)
                  (search "rLCDC" s2-direct)
                  (search "+rLY+" s2-direct)
                  (search "rLY" s2-direct)
                  (or (search "+rBCPS+" s2-direct)
                      (search "+rVBK+" s2-direct)
                      (search "+rSCX+" s2-direct)
                      (search "+rIE+" s2-direct))))

      (check "Stage-2 chroma-demo emits semantic vector/entry/routine/local labels"
             (and (search "vblank_isr" s2-direct)
                  (search "entry_0100" s2-direct)
                  (search "sub_B00_" s2-direct)
                  (search "loc_B00_" s2-direct)))

      (check "Stage-2 chroma-demo annotates detected CGB palette / 2bpp tile data runs"
             (or (search "CGB" s2-direct)
                 (search "2bpp tile" s2-direct)))

      ;; CRITICAL INVARIANT: Stage-2 lifted source re-assembles BIT-FOR-BIT EQUALP
      (with-temp-dir (tmp "gbc-s2-cdl-")
        (let ((s2-path (merge-pathnames "lifted-s2-chromademo.lisp" tmp))
              (s2-sym-path (merge-pathnames "lifted-s2-chromademo-sym.lisp" tmp)))
          (gbc:write-lifted-chroma-file s2-path demo-rom demo-cdl
                                        :program-name "lifted-s2-chromademo-rt"
                                        :stage 2)
          (let* ((rt-prog (%eval-lifted-chroma-file s2-path "lifted-s2-chromademo-rt"))
                 (rt-rom (chroma:program-rom-octets rt-prog)))
            (check "Stage-2 stripped chroma-demo re-assembles BIT-FOR-BIT EQUALP to original ROM"
                   (and (= (length rt-rom) (length demo-rom))
                        (equalp rt-rom demo-rom))))

          ;; With symbol table: preserves user symbols AND annotates BgPalettes / TileData AND EQUALP
          (multiple-value-bind (wp sym-src)
              (gbc:write-lifted-chroma-file s2-sym-path demo-rom demo-cdl
                                            :program-name "lifted-s2-chromademo-sym-rt"
                                            :symbol-table demo-sym
                                            :stage 2)
            (let* ((rt-prog (%eval-lifted-chroma-file wp "lifted-s2-chromademo-sym-rt"))
                   (rt-rom (chroma:program-rom-octets rt-prog)))
              (check "Stage-2 chroma-demo with symbol-table annotates palettes/tiles and re-assembles BIT-FOR-BIT EQUALP"
                     (and (search "CGB RGB555 palette candidate" sym-src)
                          (search "2bpp tile candidate" sym-src)
                          (= (length rt-rom) (length demo-rom))
                          (equalp rt-rom demo-rom)))))))))

  ;; -------------------------------------------------------------------------
  ;; 3. Stage-2 Symbolic Lifting on chroma-quest (multi-bank Layer 3 game)
  ;; -------------------------------------------------------------------------
  (let* ((quest-prog (chroma:build-chroma-quest))
         (quest-rom (chroma:program-rom-octets quest-prog))
         (live-quest-cdl (%record-live-cdl-if-available quest-rom "CHROMAQUEST"
                                                        :warmup-frames 90
                                                        :input-frames 25))
         (quest-cdl (or live-quest-cdl (%synthetic-cdl-for-rom quest-rom :code-end #x0280))))
    (unless live-quest-cdl
      (format t "~&[INFO] SameBoy CDL unavailable; using synthetic CDL for chroma-quest.~%"))

    (with-temp-dir (tmp "gbc-s2-quest-")
      (let* ((q-path (merge-pathnames "lifted-s2-chroma-quest.lisp" tmp))
             (q-src (nth-value 1 (gbc:write-lifted-chroma-file
                                  q-path quest-rom quest-cdl
                                  :program-name "lifted-s2-chroma-quest-rt"
                                  :stage 2))))
        (check "Stage-2 chroma-quest contains symbolic hardware I/O (+rLCDC+/+rLY+) and semantic labels"
               (and (search "Stage-2 Symbolic CDL Lifter" q-src)
                    (search "+rLCDC+" q-src)
                    (search "+rLY+" q-src)
                    (search "entry_0100" q-src)
                    (search "sub_B00_" q-src)))
        (let* ((rt-prog (%eval-lifted-chroma-file q-path "lifted-s2-chroma-quest-rt"))
               (rt-rom (chroma:program-rom-octets rt-prog)))
          (check "Stage-2 lifted chroma-quest re-assembles BIT-FOR-BIT EQUALP to original ROM"
                 (and (= (length rt-rom) (length quest-rom))
                      (equalp rt-rom quest-rom)))))))

  ;; -------------------------------------------------------------------------
  ;; 4. cdl-bank-coverage-summary
  ;; -------------------------------------------------------------------------
  (let ((flags (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; Bank 0: 100 code bytes, 50 data bytes
    (loop for i from 0 below 100 do (setf (aref flags i) gbc:+cdl-flag-code+))
    (loop for i from 100 below 150 do (setf (aref flags i) gbc:+cdl-flag-data+))
    ;; Bank 1: 64 data bytes
    (loop for i from #x4000 below (+ #x4000 64) do (setf (aref flags i) gbc:+cdl-flag-data+))
    ;; Bank 2: 32 code bytes
    (loop for i from #x8000 below (+ #x8000 32) do (setf (aref flags i) gbc:+cdl-flag-code+))
    (multiple-value-bind (banks total) (gbc:cdl-bank-coverage-summary flags)
      (check "cdl-bank-coverage-summary returns accurate per-bank (:bank :size :code :data :unknown :coverage-pct) plists and total"
             (and (= (length banks) 4)
                  (every (lambda (b)
                           (and (integerp (getf b :bank))
                                (= (getf b :size) 16384)
                                (= (+ (getf b :code) (getf b :data) (getf b :unknown))
                                   (getf b :size))
                                (floatp (getf b :coverage-pct))))
                         banks)
                  (= (getf (first banks) :code) 100)
                  (= (getf (first banks) :data) 50)
                  (= (getf (second banks) :data) 64)
                  (= (getf (third banks) :code) 32)
                  (= (getf (fourth banks) :code) 0)
                  (= (getf total :rom-bytes) 65536)
                  (= (getf total :code) 132)
                  (= (getf total :data) 114)
                  (= (getf total :bank-count) 4)))))

  ;; -------------------------------------------------------------------------
  ;; 5. Motif UI-GBC-CDL-VIEW: rendering, click controls & 0-B idle gate
  ;; -------------------------------------------------------------------------
  (with-temp-dir (tmp "gbc-cdl-ui-")
    (let* ((demo-prog (chroma:chroma-demo))
           (demo-rom (chroma:program-rom-octets demo-prog))
           (mock (gbc:make-mock-gbc-machine))
           (root (make-instance 'ui:ui-root))
           (view (make-instance 'gbc:ui-gbc-cdl-view
                                :app nil
                                :machine mock
                                :export-dir tmp))
           (canvas (cvs:make-rgba-canvas 460 280))
           (theme (th:active-theme)))
      (unwind-protect
           (progn
             (gbc:gbc-load-rom-octets mock demo-rom :title "CHROMADEMO")
             (ui:ui-attach root view)
             (ui:ui-layout root 0 0 460 280)
             (ui:ui-render root canvas theme root)

             (check "ui-gbc-cdl-view lays out cleanly and renders Motif workbench pixels"
                    (and (typep view 'ui:ui-node)
                         (= (ui:ui-w view) 460)
                         (= (ui:ui-h view) 280)
                         (%canvas-non-uniform-p canvas)))

             ;; Click START button (index 0) -> activates CDL
             (check "Clicking START on ui-gbc-cdl-view enables CDL recording"
                    (and (%click-cdl-button view 0)
                         (gbc:gbc-cdl-active-p mock)))

             ;; Step mock frames & render coverage bars
             (gbc:gbc-step-frames mock 4)
             (setf (gbc::%cdl-view-dirty-p view) t)
             (ui:ui-render root canvas theme root)
             (check "ui-gbc-cdl-view caches per-bank rows after stepping frames"
                    (and (plusp (length (gbc::%cdl-view-cached-rows view)))
                         (plusp (getf (gbc::%cdl-view-cached-total view) :code))))

             ;; Click EXPORT S1 (index 2) -> writes Stage-1 CHROMA file
             (%click-cdl-button view 2)
             (check "Clicking EXPORT S1 exports Stage-1 CHROMA Lisp file"
                    (and (eql (gbc::cdl-view-last-export-stage view) 1)
                         (gbc::cdl-view-last-export-path view)
                         (probe-file (gbc::cdl-view-last-export-path view))
                         (search "Stage-1 Deterministic CDL Lifter"
                                 (gbc::cdl-view-last-export-source view))))

             ;; Click EXPORT S2 (index 3) -> writes Stage-2 symbolic CHROMA file
             (%click-cdl-button view 3)
             (check "Clicking EXPORT S2 exports Stage-2 symbolic CHROMA Lisp file"
                    (and (eql (gbc::cdl-view-last-export-stage view) 2)
                         (gbc::cdl-view-last-export-path view)
                         (probe-file (gbc::cdl-view-last-export-path view))
                         (search "Stage-2 Symbolic CDL Lifter"
                                 (gbc::cdl-view-last-export-source view))))

             ;; Click RESET (index 1) -> clears collected flags
             (%click-cdl-button view 1)
             (check "Clicking RESET clears CDL code bytes to 0"
                    (zerop (getf (gbc:gbc-cdl-stats mock) :code-bytes)))

             ;; Click STOP (index 0) -> pauses CDL
             (%click-cdl-button view 0)
             (check "Clicking STOP disables CDL recording"
                    (not (gbc:gbc-cdl-active-p mock)))

             ;; 0-B Idle Allocation Gate: warm cache, verify no background pollers,
             ;; and assert 4096 idle cache checks allocate 0 bytes and trigger 0 repaints/layouts
             (ui:ui-render root canvas theme root)
             (let* ((spkg (find-package :generix.session))
                    (pollers-sym (and spkg (find-symbol "*SESSION-STEP-POLLERS*" spkg)))
                    (pollers (and pollers-sym (boundp pollers-sym) (symbol-value pollers-sym)))
                    (has-cdl-poller (find-if (lambda (p)
                                               (search "CDL" (string-upcase (princ-to-string (car p)))))
                                             pollers))
                    (paints0 (ui:ui-paint-count root))
                    (layouts0 (ui:ui-layout-count root)))
               (dotimes (i 64) (gbc::%cdl-view-ensure-cache view))
               (sb-ext:gc :full t)
               (let ((b0 (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096) (gbc::%cdl-view-ensure-cache view))
                 (let ((idle-bytes (- (sb-ext:get-bytes-consed) b0)))
                   (check (format nil "ui-gbc-cdl-view 0-B idle gate (4096 idle checks = ~D B, 0 pollers)" idle-bytes)
                          (and (null has-cdl-poller)
                               (zerop idle-bytes)
                               (= paints0 (ui:ui-paint-count root))
                               (= layouts0 (ui:ui-layout-count root))))))))
        (ignore-errors (cvs:destroy-rgba-canvas canvas))
        (ignore-errors (gbc:gbc-close mock))))))
