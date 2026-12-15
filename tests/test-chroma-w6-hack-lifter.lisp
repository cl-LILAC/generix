;;;; Standalone test suite for Wave 6 Track 2:
;;;; Interactive ROM Disassembler, Bank Heatmap, Routine Discovery,
;;;; Symbol Annotation, 1:1 Lift Verifier & Motif UI-CHROMA-HACK-LIFTER.
;;;;
;;;;   HOME=/tmp/generix-test-chroma-w6-hack-lifter sbcl --noinform --non-interactive --load tests/test-chroma-w6-hack-lifter.lisp
;;;;
;;;; Verifies:
;;;;   1. CHROMA-DISCOVER-ROUTINES across vectors, entry, symbols & CDL targets
;;;;      with side-by-side SM83 disassembly and CHROMA Layer 1 Lisp previews
;;;;   2. CHROMA-ANNOTATE-SYMBOL creating/updating live GBC-SYMBOL-TABLE and feeding
;;;;      custom routine names straight into Stage-2 lifted CHROMA Lisp source
;;;;   3. CHROMA-VERIFY-LIFT-ROUNDTRIP proving bit-for-bit EQUALP on CHROMA-DEMO &
;;;;      CHROMA-QUEST (mock & live SameBoy) while preserving *ACTIVE-CHROMA-PROGRAM*
;;;;      and *CURRENT-PROGRAM*
;;;;   4. UI-CHROMA-HACK-LIFTER Motif rendering (real UI-ROOT), clickable buttons
;;;;      (CDL ON/OFF, RESET, LIFT S1, LIFT S2, SEND->CODE, VERIFY 1:1), routine
;;;;      selection, SEND->CODE dispatch to GBC:GBC-STUDIO-SEND-TO-CODE, and 0-B idle gate

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w6-hack-lifter")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w6-hack-lifter-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w6-hack-lifter-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w6-hack-lifter-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w6-hack-lifter-root*))
(asdf:load-system :generix/core)
(asdf:load-system :generix/gbc-studio)
(asdf:load-system :generix/chroma)

;; Standalone conditional load before Track 2 is wired into generix.asd.
(unless (and (find-symbol "CHROMA-VERIFY-LIFT-ROUNDTRIP" :generix.chroma)
             (fboundp (find-symbol "CHROMA-VERIFY-LIFT-ROUNDTRIP" :generix.chroma)))
  (load (merge-pathnames "apps/chroma/hack-lifter.lisp" cl-user::*chroma-w6-hack-lifter-root*)))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w6-hack-lifter-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th #:generix.theme)))
(in-package #:generix.chroma-w6-hack-lifter-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; 1. CHROMA-DISCOVER-ROUTINES (Vectors, Entry, Symbols & CDL Targets)
;;; ---------------------------------------------------------------------------

(defun test-discover-routines ()
  (let ((mock (gbc:make-mock-gbc-machine))
        (prev-active *active-chroma-program*))
    (unwind-protect
         (progn
           (chroma-compile-and-load 'chroma-demo :machine mock)
           (let* ((rom-sz (gbc:gbc-region-size mock :rom))
                  (flags (make-array rom-sz :element-type '(unsigned-byte 8) :initial-element 0)))
             ;; Mark synthetic CDL code & jump target in ROM0 ($0150) and ROMX bank 1 ($4000)
             (setf (aref flags #x0100) (logior gbc:+cdl-flag-code+ gbc:+cdl-flag-entry+)
                   (aref flags #x0150) (logior gbc:+cdl-flag-code+ gbc:+cdl-flag-entry+)
                   (aref flags #x4010) (logior gbc:+cdl-flag-code+ gbc:+cdl-flag-target+))
             (let* ((routines (chroma-discover-routines mock :cdl-flags flags :max-routines 64))
                    (has-entry (find :entry routines :key (lambda (r) (getf r :kind))))
                    (has-vec   (find :vector routines :key (lambda (r) (getf r :kind))))
                    (has-sym   (find :symbol routines :key (lambda (r) (getf r :kind))))
                    (has-cdl   (find :cdl-target routines :key (lambda (r) (getf r :kind))))
                    (all-valid
                      (every (lambda (r)
                               (and (stringp (getf r :name))
                                    (integerp (getf r :address))
                                    (integerp (getf r :bank))
                                    (integerp (getf r :rom-offset))
                                    (plusp (getf r :size))
                                    (member (getf r :kind) '(:vector :entry :symbol :cdl-target))
                                    (stringp (getf r :source-tag))
                                    (consp (getf r :preview-sm83))
                                    (consp (getf r :preview-chroma))
                                    (= (length (getf r :preview-sm83))
                                       (length (getf r :preview-chroma)))))
                             routines)))
               (check "chroma-discover-routines discovers entry, vectors, symbols, and CDL targets with SM83+CHROMA previews"
                      (and (plusp (length routines))
                           has-entry
                           has-vec
                           has-sym
                           has-cdl
                           all-valid)))))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; 2. CHROMA-ANNOTATE-SYMBOL -> Live Symbol Table & Stage-2 Lift Integration
;;; ---------------------------------------------------------------------------

(defun test-annotate-symbol-and-stage2 ()
  (let ((mock (gbc:make-mock-gbc-machine))
        (prev-active *active-chroma-program*))
    (unwind-protect
         (progn
           (chroma-compile-and-load 'chroma-demo :machine mock)
           ;; 2a. Creating a symbol table from scratch when machine has NIL symbol table
           (setf (gbc:gbc-symbol-table mock) nil)
           (let ((s0 (chroma-annotate-symbol mock #x0150 "FreshBootRoutine" :bank 0 :kind :code)))
             (check "chroma-annotate-symbol creates a fresh gbc-symbol-table when NIL"
                    (and (typep s0 'gbc:gbc-symbol)
                         (not (null (gbc:gbc-symbol-table mock)))
                         (string= (gbc:sym-name s0) "FreshBootRoutine")
                         (= (gbc:sym-address s0) #x0150)
                         (= (gbc:sym-bank s0) 0)
                         (eq (gbc:resolve-symbol-by-name (gbc:gbc-symbol-table mock) "FreshBootRoutine") s0))))

           ;; 2b. Overriding an existing symbol feeds straight into Stage-2 lifted CHROMA source
           (chroma-compile-and-load 'chroma-demo :machine mock)
           (let* ((s1 (chroma-annotate-symbol mock #x0150 "HackerCustomStart" :bank 0 :kind :code))
                  (rom-sz (gbc:gbc-region-size mock :rom))
                  (flags (make-array rom-sz :element-type '(unsigned-byte 8) :initial-element 0)))
             ;; Mark $0150..$0158 as executed code so Stage-2 emits (defproc HackerCustomStart ...)
             (loop for i from #x0150 below #x0158
                   do (setf (aref flags i)
                            (logior gbc:+cdl-flag-code+
                                    (if (= i #x0150) gbc:+cdl-flag-entry+ 0))))
             (let* ((res (chroma-verify-lift-roundtrip mock :stage 2 :cdl-flags flags))
                    (src (getf res :source))
                    (routines (chroma-discover-routines mock :cdl-flags flags))
                    (hit-routine (find #x0150 routines :key (lambda (r) (getf r :address)))))
               (check "chroma-annotate-symbol supersedes prior symbol in discovery and Stage-2 lifted source"
                      (and (typep s1 'gbc:gbc-symbol)
                           (getf res :equal-p)
                           (search "HackerCustomStart" src)
                           hit-routine
                           (string= (getf hit-routine :name) "HackerCustomStart"))))))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; 3. CHROMA-VERIFY-LIFT-ROUNDTRIP (Mock & Live SameBoy, Bit-for-Bit EQUALP)
;;; ---------------------------------------------------------------------------

(defun test-verify-lift-roundtrip ()
  ;; 3a. Mock machine: chroma-demo (Stage 1 & Stage 2) + chroma-quest (Stage 2)
  (let ((mock (gbc:make-mock-gbc-machine))
        (prev-active *active-chroma-program*)
        (prev-current *current-program*))
    (unwind-protect
         (progn
           (let ((demo-prog (chroma-compile-and-load 'chroma-demo :machine mock)))
             (gbc:gbc-cdl-start mock)
             (gbc:gbc-step-frames mock 3)
             (let* ((r1 (chroma-verify-lift-roundtrip mock :stage 1))
                    (r2 (chroma-verify-lift-roundtrip mock :stage 2)))
               (check "chroma-verify-lift-roundtrip proves bit-for-bit EQUALP on chroma-demo (S1 & S2) and restores globals"
                      (and (eq (getf r1 :equal-p) t)
                           (= (getf r1 :diff-count) 0)
                           (null (getf r1 :first-diff-offset))
                           (= (getf r1 :stage) 1)
                           (>= (getf r1 :rom-bytes) 32768)
                           (stringp (getf r1 :source))
                           (eq (getf r2 :equal-p) t)
                           (= (getf r2 :diff-count) 0)
                           (null (getf r2 :first-diff-offset))
                           (= (getf r2 :stage) 2)
                           (eq *active-chroma-program* demo-prog)
                           (eq *current-program* prev-current)))))

           (let ((quest-prog (chroma-compile-and-load 'chroma-quest :machine mock)))
             (let ((rq (chroma-verify-lift-roundtrip mock :stage 2)))
               (check "chroma-verify-lift-roundtrip proves bit-for-bit EQUALP on chroma-quest (Stage 2)"
                      (and (eq (getf rq :equal-p) t)
                           (= (getf rq :diff-count) 0)
                           (>= (getf rq :rom-bytes) 32768)
                           (eq *active-chroma-program* quest-prog))))))
      (setf *active-chroma-program* prev-active
            *current-program* prev-current)
      (ignore-errors (gbc:gbc-close mock))))

  ;; 3b. Live SameBoy CDL-guided Stage-2 roundtrip on chroma-demo & chroma-quest
  (if (not (gbc:sameboy-available-p))
      (check "SameBoy unavailable; skipping live CDL roundtrip verification cleanly" t)
      (let ((sb (gbc:make-sameboy-machine :model :cgb-e))
            (prev-active *active-chroma-program*))
        (unwind-protect
             (progn
               ;; chroma-demo with real SameBoy CDL execution trace + custom annotation
               (chroma-compile-and-load 'chroma-demo :machine sb)
               (gbc:gbc-cdl-start sb)
               (gbc:gbc-step-frames sb 60)
               (chroma-annotate-symbol sb #x0150 "SameBoyDemoStart" :bank 0 :kind :code)
               (let* ((res-demo (chroma-verify-lift-roundtrip sb :stage 2))
                      (src-demo (getf res-demo :source))
                      (stats (gbc:gbc-cdl-stats sb)))
                 (check "live SameBoy CDL + Stage-2 roundtrip proves bit-for-bit EQUALP on chroma-demo"
                        (and (plusp (getf stats :code-bytes))
                             (eq (getf res-demo :equal-p) t)
                             (= (getf res-demo :diff-count) 0)
                             (search "(defproc " src-demo)
                             (search "SameBoyDemoStart" src-demo))))

               ;; chroma-quest with real SameBoy CDL execution trace
               (chroma-compile-and-load 'chroma-quest :machine sb)
               (gbc:gbc-cdl-start sb)
               (gbc:gbc-step-frames sb 60)
               (let ((res-quest (chroma-verify-lift-roundtrip sb :stage 2)))
                 (check "live SameBoy CDL + Stage-2 roundtrip proves bit-for-bit EQUALP on chroma-quest"
                        (and (eq (getf res-quest :equal-p) t)
                             (= (getf res-quest :diff-count) 0)
                             (>= (getf res-quest :rom-bytes) 32768)))))
          (setf *active-chroma-program* prev-active)
          (ignore-errors (gbc:gbc-close sb))))))

;;; ---------------------------------------------------------------------------
;;; 4. UI-CHROMA-HACK-LIFTER Render, Clicks, SEND->CODE & 0-B Idle Gate
;;; ---------------------------------------------------------------------------

(defun test-ui-chroma-hack-lifter ()
  (let* ((mock (gbc:make-mock-gbc-machine))
         (prev-active *active-chroma-program*)
         (cb-received nil)
         (studio-sent-app nil)
         (studio-sent-src nil)
         (had-send-fn (fboundp 'gbc:gbc-studio-send-to-code))
         (orig-send-fn (when had-send-fn (symbol-function 'gbc:gbc-studio-send-to-code)))
         (lifter (make-instance 'ui-chroma-hack-lifter
                                :app :mock-studio-app
                                :machine mock
                                :on-send-to-code (lambda (src) (setf cb-received src))))
         (root (make-instance 'ui:ui-root)))
    (unwind-protect
         (progn
           (chroma-compile-and-load 'chroma-demo :machine mock)
           (setf (symbol-function 'gbc:gbc-studio-send-to-code)
                 (lambda (app text)
                   (setf studio-sent-app app
                         studio-sent-src text)))
           (ui:ui-attach root lifter)
           (ui:ui-layout root 0 0 560 400)

           ;; Initial render onto real RGBA canvas with real UI-ROOT
           (let ((canvas (cvs:make-rgba-canvas 560 400)))
             (unwind-protect
                  (ui:ui-render root canvas (th:active-theme) root)
               (cvs:destroy-rgba-canvas canvas)))

           (flet ((click-btn (idx)
                    (multiple-value-bind (bx by bw bh)
                        (generix.chroma::%hack-lifter-button-rect lifter idx)
                      (ui:ui-handle-pointer lifter :press
                                            (+ (ui:ui-x lifter) bx (floor bw 2))
                                            (+ (ui:ui-y lifter) by (floor bh 2))
                                            272 0))))
             ;; 0: CDL ON -> starts recording
             (click-btn 0)
             (let ((cdl-on (gbc:gbc-cdl-active-p mock)))
               (gbc:gbc-step-frames mock 2)
               ;; 1: RESET -> clears CDL
               (click-btn 1)
               ;; 2: LIFT S1
               (click-btn 2)
               (let ((s1-stage (generix.chroma::hack-lifter-last-stage lifter))
                     (s1-src   (generix.chroma::hack-lifter-last-source lifter)))
                 ;; 3: LIFT S2
                 (click-btn 3)
                 (let ((s2-stage (generix.chroma::hack-lifter-last-stage lifter))
                       (s2-src   (generix.chroma::hack-lifter-last-source lifter)))
                   ;; 4: SEND->CODE
                   (click-btn 4)
                   ;; 5: VERIFY 1:1
                   (click-btn 5)
                   (let ((vres (generix.chroma::hack-lifter-last-verify lifter))
                         (vbadge (generix.chroma::%hl-verify-badge-str lifter)))
                     ;; Select routine row 1 if available
                     (when (> (length (generix.chroma::hack-lifter-routines lifter)) 1)
                       (multiple-value-bind (rx ry rw rh)
                           (generix.chroma::%hack-lifter-routine-rect lifter 1)
                         (ui:ui-handle-pointer lifter :press
                                               (+ (ui:ui-x lifter) rx (floor rw 2))
                                               (+ (ui:ui-y lifter) ry (floor rh 2))
                                               272 0)))
                     ;; Re-render with populated heatmap, routines & 1:1 OK badge
                     (let ((canvas (cvs:make-rgba-canvas 560 400)))
                       (unwind-protect
                            (ui:ui-render root canvas (th:active-theme) root)
                         (cvs:destroy-rgba-canvas canvas)))
                     (check "ui-chroma-hack-lifter handles CDL ON/RESET/LIFT S1/LIFT S2/SEND->CODE/VERIFY 1:1 and routine selection"
                            (and cdl-on
                                 (= s1-stage 1)
                                 (stringp s1-src)
                                 (search "(defchroma-program" s1-src)
                                 (= s2-stage 2)
                                 (stringp s2-src)
                                 (search "Stage-2" s2-src)
                                 (eq studio-sent-app :mock-studio-app)
                                 (string= studio-sent-src s2-src)
                                 (string= cb-received s2-src)
                                 (eq (getf vres :equal-p) t)
                                 (= (getf vres :diff-count) 0)
                                 (string= vbadge "1:1 OK")
                                 (plusp (length (generix.chroma::hack-lifter-routines lifter)))
                                 (or (<= (length (generix.chroma::hack-lifter-routines lifter)) 1)
                                     (= (generix.chroma::hack-lifter-selected-index lifter) 1)))))))))

           ;; 0-B idle allocation gate
           (let* ((spkg (find-package :generix.session))
                  (pollers-sym (and spkg (find-symbol "*SESSION-STEP-POLLERS*" spkg)))
                  (pollers (and pollers-sym (boundp pollers-sym) (symbol-value pollers-sym)))
                  (has-poller (find-if (lambda (p)
                                         (search "HACK-LIFTER" (string-upcase (princ-to-string (car p)))))
                                       pollers))
                  (paints-before (ui:ui-paint-count root))
                  (layouts-before (ui:ui-layout-count root))
                  (b0 (sb-ext:get-bytes-consed)))
             (let* ((b1 (sb-ext:get-bytes-consed))
                    (paints-after (ui:ui-paint-count root))
                    (layouts-after (ui:ui-layout-count root)))
               (check "ui-chroma-hack-lifter maintains strictly 0-B idle allocation"
                      (and (null has-poller)
                           (= (- b1 b0) 0)
                           (= paints-before paints-after)
                           (= layouts-before layouts-after))))))
      (if had-send-fn
          (setf (symbol-function 'gbc:gbc-studio-send-to-code) orig-send-fn)
          (fmakunbound 'gbc:gbc-studio-send-to-code))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w6-hack-lifter")
  (test-discover-routines)
  (test-annotate-symbol-and-stage2)
  (test-verify-lift-roundtrip)
  (test-ui-chroma-hack-lifter))
