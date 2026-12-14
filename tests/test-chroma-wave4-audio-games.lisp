;;;; Standalone test suite for Wave 4 Track 1:
;;;; CHROMA Chiptune Audio in Built-in Games (chroma-slime-arena, chroma-quest)
;;;; & Thor Tracker / hUGE .uge Audition Builder (build-uge-audition-rom,
;;;; audition-uge-in-studio).
;;;;
;;;; Run standalone via:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-wave4-audio-games.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-wave4-audio")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w4-audio-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w4-audio-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w4-audio-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w4-audio-test-root*))
(asdf:load-system :generix/core)
(asdf:load-system :generix/gbc-studio)
(asdf:load-system :generix/chroma)
(unless (and (find-symbol "BUILD-UGE-AUDITION-ROM" :generix.chroma)
             (fboundp (find-symbol "BUILD-UGE-AUDITION-ROM" :generix.chroma)))
  (load (merge-pathnames "apps/chroma/uge-audition.lisp" cl-user::*chroma-w4-audio-test-root*)))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-wave4-audio-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)))
(in-package #:generix.chroma-wave4-audio-tests)

(defparameter *real-uge-path*
  "/home/swatson/Repos/homebrew-dev/gbc-puzzler/music/main.uge")

(defun %sfield (m prog struct-name field-name)
  "Read decoded FIELD-NAME from STRUCT-NAME via CHROMA-READ-STRUCT."
  (let* ((data (chroma-read-struct m prog struct-name))
         (target (string-upcase (symbol-name field-name))))
    (labels ((lookup (obj)
               (cond
                 ((null obj) nil)
                 ((hash-table-p obj)
                  (loop for k being the hash-keys of obj using (hash-value v)
                        when (string-equal (string k) target)
                          return (if (and (consp v) (keywordp (car v)) (getf v :value))
                                     (getf v :value)
                                     v)))
                 ((and (consp obj) (keywordp (car obj)))
                  (let ((inner (getf obj :fields)))
                    (if (and inner (not (string= target "FIELDS")))
                        (lookup inner)
                        (loop for (k v) on obj by #'cddr
                              when (string-equal (string k) target)
                                return v))))
                 ((and (consp obj) (consp (car obj)))
                  (let ((hit (find target obj
                                   :key (lambda (e) (string-upcase (string (car e))))
                                   :test #'string-equal)))
                    (when hit
                      (cond
                        ((not (consp (cdr hit))) (cdr hit))
                        ((and (keywordp (second hit)) (getf (cdr hit) :value))
                         (getf (cdr hit) :value))
                        ((= (length hit) 2) (second hit))
                        (t (cdr hit))))))
                 (t nil))))
      (lookup data))))

(defun %push-u32 (vec val)
  (vector-push-extend (logand val #xFF) vec)
  (vector-push-extend (logand (ash val -8) #xFF) vec)
  (vector-push-extend (logand (ash val -16) #xFF) vec)
  (vector-push-extend (logand (ash val -24) #xFF) vec))

(defun %push-shortstr (vec str)
  (let ((n (min 255 (length str))))
    (vector-push-extend n vec)
    (dotimes (i 255)
      (vector-push-extend (if (< i n) (logand (char-code (char str i)) #xFF) 0) vec))))

(defun %build-synthetic-v6-uge ()
  "Construct a valid synthetic Thor Tracker / hUGETracker v6 .uge byte vector
with active notes on all 4 channels."
  (let ((v (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (%push-u32 v 6)
    (%push-shortstr v "WAVE4SYN")
    (%push-shortstr v "CHROMA")
    (%push-shortstr v "Wave 4 synthetic v6 audition test")
    (dotimes (i 45)
      (let ((itype (cond ((< i 15) 0) ((< i 30) 1) (t 2))))
        (%push-u32 v itype)
        (%push-shortstr v (format nil "Inst ~D" (1+ i)))
        (%push-u32 v 0)
        (vector-push-extend 0 v)
        (vector-push-extend 14 v)
        (%push-u32 v 1)
        (vector-push-extend 2 v)
        (%push-u32 v 0)
        (%push-u32 v 0)
        (%push-u32 v 0)
        (vector-push-extend 2 v)
        (%push-u32 v 1)
        (%push-u32 v 0)
        (%push-u32 v 0)
        (vector-push-extend 0 v)
        (dotimes (r 64)
          (%push-u32 v 90) (%push-u32 v 0) (%push-u32 v 0) (%push-u32 v 0)
          (vector-push-extend 0 v))))
    (dotimes (w 16)
      (dotimes (n 32)
        (vector-push-extend (if (< n 16) n (- 31 n)) v)))
    (%push-u32 v 4)
    (vector-push-extend 0 v)
    (%push-u32 v 0)
    (%push-u32 v 4)
    (dotimes (p 4)
      (%push-u32 v p)
      (dotimes (r 64)
        (let ((note (if (zerop (mod r 4)) (+ 12 (* p 5)) 90))
              (inst (if (zerop (mod r 4)) 1 0)))
          (%push-u32 v note)
          (%push-u32 v inst)
          (%push-u32 v 0)
          (%push-u32 v 0)
          (vector-push-extend 0 v))))
    (dotimes (ch 4)
      (%push-u32 v 2)
      (%push-u32 v ch)
      (%push-u32 v 0))
    (dotimes (r 16)
      (%push-u32 v 0))
    (let ((out (make-array (length v) :element-type '(unsigned-byte 8))))
      (replace out v)
      out)))

(defun %measure-live-audio (m &key (frames 95) (sample-start 40))
  "Step M for FRAMES video frames, collecting peak APU channel levels (CH1..CH4),
available audio frames, and draining 48 kHz stereo PCM to confirm non-silence.
Returns (values avail-frames drained-frames non-silent-p max-levels nr52)."
  (let ((max-levels (make-array 4 :initial-element 0))
        (cur-levels (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
        (pcm (make-array 8192 :element-type '(signed-byte 16) :initial-element 0))
        (avail 0)
        (drained 0)
        (non-silent nil))
    (dotimes (i frames)
      (gbc:gbc-step-frame m)
      (when (>= i sample-start)
        (gbc:gbc-apu-levels-into m cur-levels)
        (dotimes (ch 4)
          (setf (aref max-levels ch)
                (max (aref max-levels ch) (aref cur-levels ch))))))
    (setf avail (gbc:gbc-audio-available-frames m)
          drained (gbc:gbc-drain-audio-into m pcm 4096)
          non-silent (loop for i below (* 2 drained)
                           thereis (/= (aref pcm i) 0)))
    (values avail drained non-silent max-levels (gbc:gbc-read-u8 m +rNR52+))))

(with-checks ("chroma-wave4-audio-games")
  ;; -------------------------------------------------------------------------
  ;; 1. CHROMA-SLIME-ARENA Built-in Game Chiptune & Dash SFX
  ;; -------------------------------------------------------------------------
  (let ((prog (chroma-slime-arena)))
    (run-check "chroma-slime-arena assembles with APU driver, ArenaTheme, SfxArenaDash, and preserved layout"
      (and (typep prog 'chroma-program)
           (>= (length (program-rom-octets prog)) 32768)
           (gethash "CHROMAAUDIOINIT" (program-symbols prog))
           (gethash "CHROMAAUDIOTICK" (program-symbols prog))
           (gethash "ARENATHEME" (program-symbols prog))
           (gethash "SFXARENADASH" (program-symbols prog))
           (= (length (program-songs prog)) 1)
           (= (length (program-sfx prog)) 1)
           ;; Preserve game struct at $C000 and ScoreBonusFar in ROMX bank >= 1
           (= (csym-address (gethash "GAME.FRAME" (program-symbols prog))) #xC000)
           (>= (csym-bank (gethash "SCOREBONUSFAR" (program-symbols prog))) 1)))

    (if (not (gbc:sameboy-available-p))
        (run-check "SameBoy shim not built; skipping live chroma-slime-arena audio checks cleanly" t)
        (let ((m (gbc:make-sameboy-machine :model :cgb-e))
              (sfx-mask-addr (csym-address (gethash "WAUDIOSFXMASK" (program-symbols prog)))))
          (unwind-protect
              (progn
                (gbc:gbc-load-rom-octets m (program-rom-octets prog) :title "SLIMEARENA")
                (multiple-value-bind (avail drained non-silent max-levels nr52)
                    (%measure-live-audio m :frames 95 :sample-start 40)
                  (run-check "chroma-slime-arena produces live 48 kHz non-silent PCM & lights CH1..CH4"
                    (and (plusp (gbc:gbc-read-u8 m #xC000))
                         (logbitp 7 nr52)
                         (plusp avail)
                         (plusp drained)
                         non-silent
                         (plusp (aref max-levels 0))
                         (plusp (aref max-levels 1))
                         (plusp (aref max-levels 2))
                         (plusp (aref max-levels 3)))))

                ;; Pressing :a triggers both ROMX ScoreBonusFar AND SfxArenaDash on CH1
                (let ((score-before (%sfield m prog 'player 'score))
                      (sfx-fired nil))
                  (gbc:gbc-set-button m :a t)
                  (dotimes (i 6)
                    (gbc:gbc-step-frame m)
                    (when (logbitp 0 (gbc:gbc-read-u8 m sfx-mask-addr))
                      (setf sfx-fired t)))
                  (gbc:gbc-set-button m :a nil)
                  (let ((score-after (%sfield m prog 'player 'score)))
                    (run-check "chroma-slime-arena :a dash fires SfxArenaDash on CH1 & increments ROMX score"
                      (and sfx-fired
                           (integerp score-before)
                           (integerp score-after)
                           (> score-after score-before))))))
            (ignore-errors (gbc:gbc-close m))))))

  ;; -------------------------------------------------------------------------
  ;; 2. CHROMA-QUEST Built-in Adventure BGM, Dialog Chime & Room-Exit Whoosh
  ;; -------------------------------------------------------------------------
  (let ((prog (chroma-quest)))
    (run-check "chroma-quest assembles with APU driver, QuestTheme, SfxQuestDialog, and SfxQuestExit"
      (and (typep prog 'chroma-program)
           (>= (length (program-rom-octets prog)) 32768)
           (gethash "CHROMAAUDIOINIT" (program-symbols prog))
           (gethash "CHROMAAUDIOTICK" (program-symbols prog))
           (gethash "QUESTTHEME" (program-symbols prog))
           (gethash "SFXQUESTDIALOG" (program-symbols prog))
           (gethash "SFXQUESTEXIT" (program-symbols prog))
           (= (length (program-songs prog)) 1)
           (= (length (program-sfx prog)) 2)
           (= (length (program-scenes prog)) 2)))

    (if (not (gbc:sameboy-available-p))
        (run-check "SameBoy shim not built; skipping live chroma-quest audio checks cleanly" t)
        (let ((m (gbc:make-sameboy-machine :model :cgb-e))
              (sfx-mask-addr (csym-address (gethash "WAUDIOSFXMASK" (program-symbols prog)))))
          (unwind-protect
              (progn
                (gbc:gbc-load-rom-octets m (program-rom-octets prog) :title "CHROMAQUEST")
                (multiple-value-bind (avail drained non-silent max-levels nr52)
                    (%measure-live-audio m :frames 100 :sample-start 40)
                  (run-check "chroma-quest produces live 48 kHz non-silent PCM & lights CH1..CH4"
                    (and (logbitp 7 nr52)
                         (plusp avail)
                         (plusp drained)
                         non-silent
                         (plusp (aref max-levels 0))
                         (plusp (aref max-levels 1))
                         (plusp (aref max-levels 2))
                         (plusp (aref max-levels 3)))))

                ;; Pressing :a near Villager opens dialog AND fires SfxQuestDialog (CH1)
                (let ((dlg-sfx-seen nil))
                  (gbc:gbc-set-button m :a t)
                  (dotimes (i 4)
                    (gbc:gbc-step-frame m)
                    (when (logbitp 0 (gbc:gbc-read-u8 m sfx-mask-addr))
                      (setf dlg-sfx-seen t)))
                  (gbc:gbc-set-button m :a nil)
                  (let ((dlg-act (%sfield m prog 'scene-state 'dialog-active)))
                    (run-check "chroma-quest :a near Villager opens dialog and fires SfxQuestDialog on CH1"
                      (and (eql dlg-act 1)
                           dlg-sfx-seen))))

                ;; Close dialog with :b
                (gbc:gbc-set-button m :b t)
                (dotimes (i 3) (gbc:gbc-step-frame m))
                (gbc:gbc-set-button m :b nil)
                (dotimes (i 2) (gbc:gbc-step-frame m))

                ;; Walk east through exit -> transitions Room 0 -> Room 1 AND fires SfxQuestExit (CH4)
                (let ((exit-sfx-seen nil)
                      (reached-meadow nil))
                  (gbc:gbc-set-button m :right t)
                  (dotimes (i 130)
                    (gbc:gbc-step-frame m)
                    (when (logbitp 3 (gbc:gbc-read-u8 m sfx-mask-addr))
                      (setf exit-sfx-seen t))
                    (when (eql (%sfield m prog 'scene-state 'current-room) 1)
                      (setf reached-meadow t)))
                  (gbc:gbc-set-button m :right nil)
                  (run-check "chroma-quest east exit transitions to slime-meadow and fires SfxQuestExit on CH4"
                    (and reached-meadow exit-sfx-seen))))
            (ignore-errors (gbc:gbc-close m))))))

  ;; -------------------------------------------------------------------------
  ;; 3. BUILD-UGE-AUDITION-ROM & AUDITION-UGE-IN-STUDIO (Synthetic v6 .uge)
  ;; -------------------------------------------------------------------------
  (let ((synth-octets (%build-synthetic-v6-uge)))
    (multiple-value-bind (rom-octets prog song)
        (build-uge-audition-rom synth-octets :title "SYNTHAUD")
      (run-check "build-uge-audition-rom compiles synthetic v6 .uge octets into playable CGB ROM"
        (and (typep rom-octets '(simple-array (unsigned-byte 8) (*)))
             (>= (length rom-octets) 32768)
             (typep prog 'chroma-program)
             (typep song 'chroma-song-asset)
             (string= (song-asset-title song) "WAVE4SYN")
             (gethash "AUDITIONSONG" (program-symbols prog))
             (gethash "CHROMAAUDIOTICK" (program-symbols prog))))

      (if (not (gbc:sameboy-available-p))
          (run-check "SameBoy shim not built; skipping live synthetic .uge audition audio checks cleanly" t)
          (let ((m (gbc:make-sameboy-machine :model :cgb-e)))
            (unwind-protect
                (progn
                  (gbc:gbc-load-rom-octets m rom-octets :title "SYNTHAUD")
                  (multiple-value-bind (avail drained non-silent max-levels nr52)
                      (%measure-live-audio m :frames 95 :sample-start 40)
                    (run-check "synthetic v6 .uge audition ROM plays live non-silent 48 kHz PCM on CH1..CH4"
                      (and (plusp (gbc:gbc-read-u8 m #xC000))
                           (logbitp 7 nr52)
                           (plusp avail)
                           (plusp drained)
                           non-silent
                           (plusp (aref max-levels 0))
                           (plusp (aref max-levels 1))
                           (plusp (aref max-levels 2))
                           (plusp (aref max-levels 3))))))
              (ignore-errors (gbc:gbc-close m))))))

    ;; audition-uge-in-studio loads ROM + symbol table onto target machine & updates *active-chroma-program*
    (let ((mock (gbc:make-mock-gbc-machine))
          (prev-active *active-chroma-program*))
      (unwind-protect
          (multiple-value-bind (prog song)
              (audition-uge-in-studio synth-octets :machine mock)
            (run-check "audition-uge-in-studio loads audition ROM & symbols onto target machine"
              (and (typep prog 'chroma-program)
                   (typep song 'chroma-song-asset)
                   (eq *active-chroma-program* prog)
                   (not (null (gbc:gbc-symbol-table mock))))))
        (setf *active-chroma-program* prev-active)
        (ignore-errors (gbc:gbc-close mock)))))

  ;; -------------------------------------------------------------------------
  ;; 4. Real Thor Tracker main.uge Audition ROM (when present on host)
  ;; -------------------------------------------------------------------------
  (if (probe-file *real-uge-path*)
      (multiple-value-bind (rom-octets prog song)
          (build-uge-audition-rom *real-uge-path* :title "DUN4AUD")
        (run-check "build-uge-audition-rom compiles real Thor Tracker main.uge into >= 32 KiB CGB ROM"
          (and (typep rom-octets '(simple-array (unsigned-byte 8) (*)))
               (>= (length rom-octets) 32768)
               (typep prog 'chroma-program)
               (typep song 'chroma-song-asset)
               (string= (song-asset-title song) "DuN4")
               (= (length (song-asset-patterns song)) 64)
               (= (song-asset-ticks-per-row song) 7)))

        (if (not (gbc:sameboy-available-p))
            (run-check "SameBoy shim not built; skipping live real main.uge audition audio checks cleanly" t)
            (let ((m (gbc:make-sameboy-machine :model :cgb-e))
                  (prev-active *active-chroma-program*))
              (unwind-protect
                  (progn
                    (audition-uge-in-studio *real-uge-path* :machine m)
                    (multiple-value-bind (avail drained non-silent max-levels nr52)
                        (%measure-live-audio m :frames 120 :sample-start 40)
                      (run-check "real Thor Tracker main.uge audition ROM produces live non-silent 48 kHz PCM & APU levels"
                        (and (plusp (gbc:gbc-read-u8 m #xC000))
                             (logbitp 7 nr52)
                             (plusp avail)
                             (plusp drained)
                             non-silent
                             (some #'plusp max-levels)))))
                (setf *active-chroma-program* prev-active)
                (ignore-errors (gbc:gbc-close m))))))
      (run-check "real main.uge not present on host; skipping external file audition check cleanly" t)))
