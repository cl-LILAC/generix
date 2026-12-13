;;;; Standalone hardware-in-the-loop test suite for CHROMA Phase 2B GOAL Mini-Game
;;;; ("Slime Arena" — apps/chroma/goal-game.lisp).
;;;;
;;;;   HOME=/tmp/generix-test-chroma-game sbcl --noinform --non-interactive \
;;;;     --load tests/test-chroma-game.lisp
;;;;
;;;; Verifies:
;;;;   1. Pure-Lisp compilation of CHROMA-SLIME-ARENA (zero RGBDS): >= 32 KiB MBC5 CGB ROM,
;;;;      Nintendo logo + valid checksums, PLAYER & GAME structs, SLIME entity pool, and
;;;;      ScoreBonusFar placed in ROMX bank >= 1
;;;;   2. Live SameBoy CGB gameplay (when gbc:sameboy-available-p is true):
;;;;      - Initial decoded struct values via chroma-read-struct
;;;;      - D-pad :right + :down fixed-8.8 movement, :move state & OAM Sprite 0 update
;;;;      - :a button cross-bank ROMX ScoreBonusFar far-call (score > 0, :dashing, :dash)
;;;;      - Autonomous slime entity state transitions (:patrol -> :hop -> :patrol) & movement
;;;;      - >= 5 visible OAM sprites (player + 4 slimes) and rich non-blank CGB framebuffer

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller)) caller "/tmp/generix-test-chroma-game")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-game-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-game-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-game-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-game-test-root*))
(asdf:load-system :generix/chroma)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-game-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)))
(in-package #:generix.chroma-game-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers (tolerant across alist / plist / hash-table decoded struct maps)
;;; ---------------------------------------------------------------------------

(defun find-chroma-symbol-ci (prog name)
  (let ((syms (program-symbols prog)))
    (or (gethash name syms)
        (loop for k being the hash-keys of syms using (hash-value v)
              when (string-equal k name) return v))))

(defun %normalize-key (k)
  (string-upcase (etypecase k
                   (string k)
                   (symbol (symbol-name k)))))

(defun %extract-field-val (entry)
  (cond
    ((and (consp entry) (not (consp (cdr entry)))) (cdr entry))
    ((and (consp entry) (keywordp (second entry)))
     (or (getf (cdr entry) :value) (second entry)))
    ((and (consp entry) (= (length entry) 2)) (second entry))
    ((consp entry) (cdr entry))
    (t entry)))

(defun sfield (struct-map key)
  "Look up decoded field KEY in a CHROMA-READ-STRUCT / entity :FIELDS map
regardless of whether Track 4 returned an alist, plist, or hash-table."
  (let ((target (%normalize-key key)))
    (labels ((lookup (m)
               (cond
                 ((null m) nil)
                 ((hash-table-p m)
                  (or (gethash key m)
                      (gethash target m)
                      (loop for k being the hash-keys of m using (hash-value v)
                            when (string-equal (%normalize-key k) target)
                              return (if (and (consp v) (keywordp (car v)) (getf v :value))
                                         (getf v :value)
                                         v))))
                 ;; Plist (starts with keyword, e.g. (:fields ... :x 48.0 ...))
                 ((and (consp m) (keywordp (car m)))
                  (let ((inner (getf m :fields)))
                    (if (and inner (not (string= target "FIELDS")))
                        (lookup inner)
                        (loop for (k v) on m by #'cddr
                              when (string-equal (%normalize-key k) target)
                                return v))))
                 ;; Alist ((key . val) ...) or ((key val) ...)
                 ((and (consp m) (consp (car m)))
                  (let ((hit (find target m :key (lambda (e) (%normalize-key (car e)))
                                            :test #'string-equal)))
                    (when hit (%extract-field-val hit))))
                 (t nil))))
      (lookup struct-map))))

(defun efield (entity-plist key)
  "Look up field KEY on an entry returned by CHROMA-READ-ENTITIES."
  (or (sfield (getf entity-plist :fields) key)
      (sfield entity-plist key)))

(defun wait-for-cgb-boot (sb &key (max-frames 240))
  "Step SB past the CGB boot ROM until CGB mode + LCD bit 7 + consecutive $C000 frame ticks."
  (let ((prev nil) (streak 0))
    (loop repeat max-frames
          do (gbc:gbc-step-frame sb)
             (let* ((cpu (gbc:gbc-snapshot-cpu sb))
                    (cur (gbc:gbc-read-u8 sb #xC000)))
               (if (and (gbc:cpu-cgb-mode-p cpu)
                        (logbitp 7 (gbc:cpu-lcdc cpu))
                        (>= (gbc:cpu-pc cpu) #x0040)
                        prev
                        (= cur (logand (1+ prev) #xFF)))
                   (incf streak)
                   (setf streak 0))
               (setf prev cur))
          until (>= streak 2))
    (>= streak 2)))

;;; ---------------------------------------------------------------------------
;;; 1. Pure-Lisp Compilation, Header, Schema & Bank Placement Checks
;;; ---------------------------------------------------------------------------

(defun test-slime-arena-build ()
  (let* ((prog (build-chroma-slime-arena))
         (rom (program-rom-octets prog))
         (player-schema (find-struct-schema 'player prog))
         (game-schema (find-struct-schema 'game prog))
         (slime-schema (find-entity-schema 'slime prog))
         (far-sec (find-section 'ScoreBonusFar prog))
         (far-sym (find-chroma-symbol-ci prog "ScoreBonusFar")))
    (check "chroma-slime-arena compiles in pure Lisp to a valid >= 32 KiB MBC5 CGB ROM"
           (and (typep prog 'chroma-program)
                (typep rom '(simple-array (unsigned-byte 8) (*)))
                (>= (length rom) 32768)
                (zerop (logand (length rom) (1- (length rom))))
                (= (aref rom #x0143) #xC0)
                (member (aref rom #x0147) '(#x19 #x1A #x1B))))

    (check "chroma-slime-arena ROM has valid Nintendo logo and header/global checksums"
           (let* ((logo (subseq rom #x0104 #x0134))
                  (hdr-sum (compute-header-checksum rom))
                  (glb-sum (compute-global-checksum rom))
                  (rom-glb (logior (ash (aref rom #x014E) 8) (aref rom #x014F))))
             (and (equalp logo +nintendo-logo-bytes+)
                  (= (aref rom #x014D) hdr-sum)
                  (= rom-glb glb-sum))))

    (check "game and player typed WRAM structs are registered in program-structs"
           (and game-schema player-schema
                (member game-schema (program-structs prog))
                (member player-schema (program-structs prog))
                (find-field-schema game-schema 'frame)
                (find-field-schema game-schema 'mode)
                (find-field-schema player-schema 'x)
                (find-field-schema player-schema 'y)
                (find-field-schema player-schema 'state)
                (find-field-schema player-schema 'flags)))

    (check "slime GOAL entity schema is registered in program-entities with pool 4 and :patrol/:hop states"
           (and slime-schema
                (member slime-schema (program-entities prog))
                (= 4 (entity-pool-size slime-schema))
                (find-state-schema slime-schema :patrol)
                (find-state-schema slime-schema :hop)))

    (check "ScoreBonusFar is packed into ROMX bank >= 1"
           (and far-sec far-sym
                (eq :romx (section-kind far-sec))
                (>= (section-resolved-bank far-sec) 1)
                (>= (csym-bank far-sym) 1)))

    prog))

;;; ---------------------------------------------------------------------------
;;; 2. Live SameBoy Hardware-in-the-Loop Gameplay Verification
;;; ---------------------------------------------------------------------------

(defun test-slime-arena-live-sameboy (prog)
  (cond
    ((not (gbc:sameboy-available-p))
     (format t "~&[INFO] SameBoy shared library not built here; skipping live SameBoy gameplay checks.~%"))
    (t
     (let ((sb (gbc:make-sameboy-machine :model :cgb-e)))
       (unwind-protect
            (progn
              (chroma-compile-and-load prog :machine sb)
              (let ((booted (wait-for-cgb-boot sb)))
                (check "SameBoy boots chroma-slime-arena in CGB mode with active game.frame ticks"
                       booted))

              ;; 1. Initial struct state via chroma-read-struct
              (let ((p0 (chroma-read-struct sb prog 'player))
                    (g0 (chroma-read-struct sb prog 'game)))
                (let ((px (sfield p0 :x))
                      (py (sfield p0 :y))
                      (hp (sfield p0 :hp))
                      (st (sfield p0 :state))
                      (mode (sfield g0 :mode)))
                  (check "chroma-read-struct decodes initial player (x≈48, y≈64, hp=10, :idle) and game (:play)"
                         (and (numberp px) (< (abs (- px 48.0d0)) 0.5d0)
                              (numberp py) (< (abs (- py 64.0d0)) 0.5d0)
                              (eql hp 10)
                              (eq st :idle)
                              (eq mode :play)))))

              ;; 2. Hold D-pad :right + :down for 10 frames -> fixed 8.8 movement + :move + OAM Sprite 0
              (let* ((p-before (chroma-read-struct sb prog 'player))
                     (x0 (sfield p-before :x))
                     (y0 (sfield p-before :y))
                     (sp0-before (find 0 (gbc:gbc-oam-entries sb) :key #'gbc:sprite-index))
                     (ox0 (gbc:sprite-x sp0-before))
                     (oy0 (gbc:sprite-y sp0-before)))
                (setf (gbc:gbc-key-mask sb) (logior gbc:+gbc-key-right+ gbc:+gbc-key-down+))
                (gbc:gbc-step-frames sb 10)
                (let* ((p-moving (chroma-read-struct sb prog 'player))
                       (x1 (sfield p-moving :x))
                       (y1 (sfield p-moving :y))
                       (st-moving (sfield p-moving :state))
                       (sp0-after (find 0 (gbc:gbc-oam-entries sb) :key #'gbc:sprite-index))
                       (ox1 (gbc:sprite-x sp0-after))
                       (oy1 (gbc:sprite-y sp0-after)))
                  (setf (gbc:gbc-key-mask sb) 0)
                  (gbc:gbc-step-frames sb 2)
                  (check "Holding :right + :down moves player fixed8.8 X/Y, sets :move state, and moves OAM Sprite 0"
                         (and (> x1 (+ x0 5.0d0))
                              (> y1 (+ y0 5.0d0))
                              (eq st-moving :move)
                              (> ox1 ox0)
                              (> oy1 oy0)))))

              ;; 3. Press :a -> cross-bank ROMX ScoreBonusFar far-call -> score > 0, :dashing, :dash
              (setf (gbc:gbc-key-mask sb) gbc:+gbc-key-a+)
              (gbc:gbc-step-frames sb 2)
              (setf (gbc:gbc-key-mask sb) 0)
              (let* ((p-dash (chroma-read-struct sb prog 'player))
                     (score (sfield p-dash :score))
                     (flags (sfield p-dash :flags))
                     (st (sfield p-dash :state)))
                (check "Pressing :a executes ROMX ScoreBonusFar far-call (score > 0, :dashing flag, :dash state)"
                       (and (integerp score) (> score 0)
                            (member :dashing flags)
                            (eq st :dash))))

              ;; 4. Step 30 frames -> slimes autonomously transition :patrol <-> :hop and change X
              (let* ((initial-slimes (chroma-read-entities sb prog 'slime :active-only t))
                     (init-xs (mapcar (lambda (e) (efield e :x)) initial-slimes))
                     (saw-patrol nil)
                     (saw-hop nil)
                     (x-changed-p nil)
                     (transitions 0)
                     (prev-states (mapcar (lambda (e) (getf e :state)) initial-slimes)))
                (dolist (st prev-states)
                  (when (eq st :patrol) (setf saw-patrol t))
                  (when (eq st :hop) (setf saw-hop t)))
                (dotimes (step 15)
                  (declare (ignore step))
                  (gbc:gbc-step-frames sb 2)
                  (let* ((now (chroma-read-entities sb prog 'slime :active-only t))
                         (cur-states (mapcar (lambda (e) (getf e :state)) now))
                         (cur-xs (mapcar (lambda (e) (efield e :x)) now)))
                    (loop for x0 in init-xs for x1 in cur-xs do
                      (when (and x0 x1 (/= x0 x1))
                        (setf x-changed-p t)))
                    (loop for prev in prev-states for cur in cur-states do
                      (when (eq cur :patrol) (setf saw-patrol t))
                      (when (eq cur :hop) (setf saw-hop t))
                      (when (and prev cur (not (eq prev cur)))
                        (incf transitions)))
                    (setf prev-states cur-states)))
                (let ((final-slimes (chroma-read-entities sb prog 'slime :active-only t)))
                  (check "4 active slimes autonomously transition :patrol <-> :hop and move X over 30 frames"
                         (and (= 4 (length initial-slimes))
                              (= 4 (length final-slimes))
                              saw-patrol saw-hop
                              (>= transitions 4)
                              x-changed-p))))

              ;; 5. >= 5 visible OAM sprites (1 player + 4 slimes) and rich CGB framebuffer pixels
              (let* ((sprites (gbc:gbc-oam-entries sb))
                     (visible (count-if #'gbc:sprite-visible-p sprites))
                     (octets (gbc:gbc-framebuffer-octets sb)))
                (check "SameBoy renders >= 5 visible OAM sprites and rich non-blank CGB framebuffer pixels"
                       (and (>= visible 5)
                            (> (distinct-octet-count octets) 8))))

              ;; Optional screenshot capture
              (let ((cap (uiop:getenv "GENERIX_SLIME_CAPTURE")))
                (when (and cap (plusp (length cap)) (not (string= cap "0")))
                  (ensure-directories-exist "build/")
                  (gbc:gbc-capture-screen-png sb "build/slime-arena-demo.png" :scale 3))))
         (ignore-errors (gbc:gbc-close sb)))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("CHROMA Slime Arena GOAL Game")
  (let ((prog (test-slime-arena-build)))
    (test-slime-arena-live-sameboy prog)))
(format t "~&CHROMA Slime Arena checks passed.~%")
