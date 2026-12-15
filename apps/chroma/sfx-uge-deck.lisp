;;;; CHROMA Wave 5 Track 2: 4-Channel GBC Hardware SFX Lab & External Thor Tracker .uge Deck.
;;;;
;;;; Provides:
;;;;   - CHROMA-SFX-PATCH + MAKE-CHROMA-SFX-PATCH: 4-channel GBC APU patch model
;;;;   - SFX-PATCH->NR-REGS: exact 5-byte hardware register encoder (CH1..CH4)
;;;;   - EXPORT-SFX-LISP: valid parseable (DEF-SFX ...) CHROMA Lisp generator
;;;;   - AUDITION-SFX-PATCH: direct real-hardware APU audition on SameBoy or mock
;;;;     (auto-booting a cached minimal SFX host ROM when no ROM is loaded)
;;;;   - UI-CHROMA-SFX-LAB: native Motif 4-ch SFX Lab widget (presets, sliders,
;;;;     CH3 wave preview, AUDITION button, live DEF-SFX source, 0 B idle)
;;;;   - UI-CHROMA-UGE-DECK: native Motif external Thor Tracker .uge deck widget
;;;;     (slot list, AUDITION via AUDITION-UGE-IN-STUDIO, CH1..CH4 NR51 mute/solo,
;;;;     live 4-ch APU level meters, IMPORT-UGE-SONG preview, 0 B idle)

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Hardware SFX Patch Model & Register Encoding
;;; ---------------------------------------------------------------------------

(defparameter *%sfx-default-wave*
  (make-array 16 :element-type '(unsigned-byte 8)
                 :initial-contents '(#x01 #x23 #x45 #x67 #x89 #xAB #xCD #xEF
                                     #xFE #xDC #xBA #x98 #x76 #x54 #x32 #x10))
  "Default 32-sample 4-bit triangle waveform for CH3 Wave RAM ($FF30..$FF3F).")

(defun %normalize-sfx-channel (ch)
  "Normalize channel specifier (1..4 or :ch1..:ch4) to integer 1..4."
  (cond
    ((and (integerp ch) (<= 1 ch 4)) ch)
    ((eq ch :ch1) 1)
    ((eq ch :ch2) 2)
    ((eq ch :ch3) 3)
    ((eq ch :ch4) 4)
    (t (error 'chroma-error
              :format-control "SFX channel must be 1..4 or :ch1..:ch4, got ~S."
              :format-arguments (list ch)))))

(defun %normalize-sfx-wave (wave)
  "Coerce WAVE to a fresh 16-byte (unsigned-byte 8) Wave RAM array."
  (let ((out (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
    (if (and wave (= (length wave) 16))
        (dotimes (i 16 out)
          (setf (aref out i) (logand (elt wave i) #xFF)))
        (progn
          (replace out *%sfx-default-wave*)
          out))))

(defstruct (chroma-sfx-patch
            (:conc-name sfx-patch-)
            (:constructor %make-chroma-sfx-patch))
  "4-channel Game Boy Color hardware SFX patch parameters."
  (name "SFX_CUSTOM" :type string)
  (channel 1 :type (integer 1 4))
  (period 1546 :type (integer 0 2047))
  (sweep 0 :type (integer -7 7))
  (duty 2 :type (integer 0 3))
  (volume 14 :type (integer 0 15))
  (env-dir 0 :type (integer 0 1))
  (env-pace 2 :type (integer 0 7))
  (noise-poly #x44 :type (unsigned-byte 8))
  (length-frames 16 :type (integer 0 255))
  (wave (copy-seq *%sfx-default-wave*) :type (simple-array (unsigned-byte 8) (16))))

(defun make-chroma-sfx-patch (&key (name "SFX_CUSTOM")
                                   (channel 1)
                                   (period 1546)
                                   (sweep 0)
                                   (duty 2)
                                   (volume 14)
                                   (env-dir 0)
                                   (env-pace 2)
                                   (noise-poly #x44)
                                   (length-frames 16)
                                   wave)
  "Construct a validated CHROMA-SFX-PATCH for GBC hardware APU channels 1..4."
  (%make-chroma-sfx-patch
   :name (normalize-symbol-name name)
   :channel (%normalize-sfx-channel channel)
   :period (max 0 (min 2047 (truncate period)))
   :sweep (max -7 (min 7 (truncate sweep)))
   :duty (max 0 (min 3 (truncate duty)))
   :volume (max 0 (min 15 (truncate volume)))
   :env-dir (if (zerop (truncate env-dir)) 0 1)
   :env-pace (max 0 (min 7 (truncate env-pace)))
   :noise-poly (logand (truncate noise-poly) #xFF)
   :length-frames (max 0 (min 255 (truncate length-frames)))
   :wave (%normalize-sfx-wave wave)))

(defun sfx-patch->nr-regs (patch)
  "Encode CHROMA-SFX-PATCH into its 5 real Game Boy Color hardware APU register
bytes (R0 R1 R2 R3 R4) corresponding to:
  CH1: (NR10 NR11 NR12 NR13 NR14)
  CH2: (0    NR21 NR22 NR23 NR24)
  CH3: (NR30 NR31 NR32 NR33 NR34)
  CH4: (0    NR41 NR42 NR43 NR44)"
  (check-type patch chroma-sfx-patch)
  (let* ((ch (sfx-patch-channel patch))
         (period (logand (sfx-patch-period patch) #x7FF))
         (sweep (max -7 (min 7 (sfx-patch-sweep patch))))
         (duty (logand (sfx-patch-duty patch) 3))
         (vol (logand (sfx-patch-volume patch) #x0F))
         (edir (if (zerop (sfx-patch-env-dir patch)) 0 1))
         (epace (logand (sfx-patch-env-pace patch) 7))
         (poly (logand (sfx-patch-noise-poly patch) #xFF))
         (lframes (max 0 (min 255 (sfx-patch-length-frames patch))))
         (env-byte (logior (ash vol 4) (ash edir 3) epace))
         ;; Hardware length counter runs at 256 Hz (~4 ticks per 60 Hz frame).
         ;; For CH1/2/4 max is 64 ticks (~15 frames); above that let envelope govern tail.
         (short-len-p (and (plusp lframes) (< lframes 16)))
         (len-en (if short-len-p #x40 0))
         (len6 (if short-len-p (logand (- 64 (* lframes 4)) #x3F) 0)))
    (ecase ch
      (1
       (let* ((nr10 (if (zerop sweep)
                        #x00
                        (logior #x20
                                (if (minusp sweep) #x08 #x00)
                                (logand (abs sweep) 7))))
              (nr11 (logior (ash duty 6) len6))
              (nr12 env-byte)
              (nr13 (logand period #xFF))
              (nr14 (logior #x80 len-en (logand (ash period -8) #x07))))
         (list nr10 nr11 nr12 nr13 nr14)))
      (2
       (let* ((nr21 (logior (ash duty 6) len6))
              (nr22 env-byte)
              (nr23 (logand period #xFF))
              (nr24 (logior #x80 len-en (logand (ash period -8) #x07))))
         (list #x00 nr21 nr22 nr23 nr24)))
      (3
       (let* ((ch3-len-p (and (plusp lframes) (<= lframes 60)))
              (ch3-en (if ch3-len-p #x40 0))
              (nr30 #x80)
              (nr31 (if ch3-len-p (logand (- 256 (min 255 (* lframes 4))) #xFF) #x00))
              (nr32 (cond
                      ((zerop vol) #x00)
                      ((>= vol 11) #x20) ; 100%
                      ((>= vol 5)  #x40) ; 50%
                      (t           #x60))) ; 25%
              (nr33 (logand period #xFF))
              (nr34 (logior #x80 ch3-en (logand (ash period -8) #x07))))
         (list nr30 nr31 nr32 nr33 nr34)))
      (4
       (let* ((nr41 len6)
              (nr42 env-byte)
              (nr43 poly)
              (nr44 (logior #x80 len-en)))
         (list #x00 nr41 nr42 nr43 nr44))))))

(defparameter *%sfx-lab-preset-order*
  #(:laser :boom :shield :trade :jump :coin))

(defparameter *%sfx-lab-preset-labels*
  #("LASER" "BOOM" "SHIELD" "TRADE" "JUMP" "COIN"))

(defparameter *%sfx-lab-channel-labels*
  #("CH1" "CH2" "CH3" "CH4"))

(defparameter *%sfx-lab-duty-names*
  #("12%" "25%" "50%" "75%"))

(defun %make-sfx-preset-patch (preset-kw)
  (ecase preset-kw
    (:laser
     (make-chroma-sfx-patch :name "SFX_LASER" :channel 1 :period 1860 :sweep -4
                            :duty 1 :volume 15 :env-dir 0 :env-pace 2 :length-frames 14))
    (:boom
     (make-chroma-sfx-patch :name "SFX_BOOM" :channel 4 :period 1024 :sweep 0
                            :duty 2 :volume 15 :env-dir 0 :env-pace 4 :noise-poly #x64
                            :length-frames 24))
    (:shield
     (make-chroma-sfx-patch :name "SFX_SHIELD" :channel 3 :period 1380 :sweep 0
                            :duty 2 :volume 14 :env-dir 0 :env-pace 0 :length-frames 20
                            :wave #(#x02 #x46 #x8A #xCE #xFF #xEC #xA8 #x64
                                    #x20 #x13 #x57 #x9B #xDF #xDB #x97 #x53)))
    (:trade
     (make-chroma-sfx-patch :name "SFX_TRADE" :channel 2 :period 1694 :sweep 0
                            :duty 2 :volume 14 :env-dir 0 :env-pace 2 :length-frames 12))
    (:jump
     (make-chroma-sfx-patch :name "SFX_JUMP" :channel 1 :period 1417 :sweep 4
                            :duty 2 :volume 14 :env-dir 0 :env-pace 2 :length-frames 12))
    (:coin
     (make-chroma-sfx-patch :name "SFX_COIN" :channel 1 :period 1907 :sweep 2
                            :duty 1 :volume 15 :env-dir 0 :env-pace 3 :length-frames 16))))

(defclass ui-chroma-sfx-lab (generix.ui:ui-node)
  ((app           :initarg :app           :initform nil :accessor sfx-lab-app)
   (machine       :initarg :machine       :initform nil :accessor sfx-lab-machine)
   (patch         :initarg :patch         :initform (%make-sfx-preset-patch :laser)
                  :accessor sfx-lab-patch)
   (active-preset :initarg :active-preset :initform :laser :accessor sfx-lab-active-preset)
   (last-regs     :initform nil           :accessor sfx-lab-last-regs)
   (on-change     :initarg :on-change     :initform nil :accessor sfx-lab-on-change))
  (:default-initargs :focusable-p t :min-w 360 :min-h 310 :weight 1)
  (:documentation "Interactive Motif 4-channel GBC hardware SFX synthesizer lab (0-B idle)."))

(defun export-sfx-lisp (patch-or-lab)
  "Export a CHROMA-SFX-PATCH (or UI-CHROMA-SFX-LAB) as a valid, parseable
CHROMA (DEF-SFX ...) Lisp source string whose compiled bytes match SFX-PATCH->NR-REGS."
  (let* ((patch (etypecase patch-or-lab
                  (chroma-sfx-patch patch-or-lab)
                  (ui-chroma-sfx-lab (sfx-lab-patch patch-or-lab))))
         (ch (sfx-patch-channel patch))
         (ch-kw (svref #(:ch1 :ch2 :ch3 :ch4) (1- ch)))
         (dur (max 1 (min 255 (sfx-patch-length-frames patch))))
         (sname (normalize-symbol-name (sfx-patch-name patch))))
    (destructuring-bind (r0 r1 r2 r3 r4) (sfx-patch->nr-regs patch)
      (ecase ch
        (1
         (format nil "(def-sfx ~A (:channel ~S :duration ~D :bank :rom0)~%  :nr10 #x~2,'0X :nr11 #x~2,'0X :nr12 #x~2,'0X :nr13 #x~2,'0X :nr14 #x~2,'0X)"
                 sname ch-kw dur r0 r1 r2 r3 r4))
        (2
         (format nil "(def-sfx ~A (:channel ~S :duration ~D :bank :rom0)~%  :nr21 #x~2,'0X :nr22 #x~2,'0X :nr23 #x~2,'0X :nr24 #x~2,'0X)"
                 sname ch-kw dur r1 r2 r3 r4))
        (3
         (format nil "(def-sfx ~A (:channel ~S :duration ~D :bank :rom0)~%  :nr30 #x~2,'0X :nr31 #x~2,'0X :nr32 #x~2,'0X :nr33 #x~2,'0X :nr34 #x~2,'0X)"
                 sname ch-kw dur r0 r1 r2 r3 r4))
        (4
         (format nil "(def-sfx ~A (:channel ~S :duration ~D :bank :rom0)~%  :nr41 #x~2,'0X :nr42 #x~2,'0X :nr43 #x~2,'0X :nr44 #x~2,'0X)"
                 sname ch-kw dur r1 r2 r3 r4))))))

;;; ---------------------------------------------------------------------------
;;; 2. Minimal Cached SFX Host ROM & Live Hardware Audition
;;; ---------------------------------------------------------------------------

(defvar *%sfx-host-rom-octets* nil
  "Cached minimal 32 KiB CGB host ROM used by AUDITION-SFX-PATCH when no ROM is loaded.")

(defun %ensure-sfx-host-rom-octets ()
  "Compile (once) and return a tiny HALT-paced CGB ROM that boots cleanly past
the CGB boot ROM, enables the APU master mixer, marks $C000 = #x42, and leaves
CH1..CH4 registers untouched for live SFX auditioning."
  (or *%sfx-host-rom-octets*
      (let ((prog
              (with-chroma-program (p 'ChromaSfxHost
                                      :title "SFXHOST"
                                      :cgb-mode :cgb-only
                                      :mbc :mbc5
                                      :ram-size 0)
                (defwram-var wSfxHostReady 1 :bank 0 :fixed-address #xC000)
                (defwram-var wSfxHostVbl   1 :bank 0 :fixed-address #xC001)

                (definterrupt +vec-vblank+ SfxHostVblVec
                  (jp SfxHostVbl))

                (defproc SfxHostEntry (:bank :rom0 :fixed-address #x0100)
                  (nop)
                  (jp SfxHostStart))

                (defproc SfxHostStart (:bank :rom0 :fixed-address #x0150)
                  (di)
                  (ld :sp #xFFFE)
                  (lcd-off-safe)
                  ;; Power on APU master mixer & pan all 4 channels L+R
                  (ld :a #x80)
                  (ldh (:ff00+ +rNR52+) :a)
                  (ld :a #x77)
                  (ldh (:ff00+ +rNR50+) :a)
                  (ld :a #xFF)
                  (ldh (:ff00+ +rNR51+) :a)
                  ;; Mark host ready at $C000
                  (ld :a #x42)
                  (ld (:@ wSfxHostReady) :a)
                  (xor-a :a)
                  (ld (:@ wSfxHostVbl) :a)
                  (lcd-on #x91)
                  (xor-a :a)
                  (ldh (:ff00+ +rIF+) :a)
                  (ld :a #x01)
                  (ldh (:ff00+ +rIE+) :a)
                  (ei)
                  (jp SfxHostLoop))

                (defproc SfxHostLoop (:bank :rom0)
                  (halt)
                  (nop)
                  (jp SfxHostLoop))

                (defproc SfxHostVbl (:bank :rom0)
                  (with-saved-regs (:af)
                    (ld :a 1)
                    (ld (:@ wSfxHostVbl) :a))
                  (reti)))))
        (let ((assembled (assemble-program prog)))
          (setf *%sfx-host-rom-octets* (program-rom-octets assembled))))))

(defun %sfx-deck-resolve-machine (explicit-machine &optional app)
  "Resolve EXPLICIT-MACHINE, APP's studio machine, or GBC:*ACTIVE-GBC-STUDIO*'s machine."
  (or explicit-machine
      (and app
           (fboundp 'gbc:studio-machine)
           (gbc:studio-machine app))
      (and (boundp 'gbc:*active-gbc-studio*)
           gbc:*active-gbc-studio*
           (fboundp 'gbc:studio-machine)
           (gbc:studio-machine gbc:*active-gbc-studio*))))

(defun %sfx-deck-notify-studio (machine status-msg)
  (let ((st (and (boundp 'gbc:*active-gbc-studio*) gbc:*active-gbc-studio*)))
    (when (and st (fboundp 'gbc:studio-machine) (eq machine (gbc:studio-machine st)))
      (when (fboundp '%refresh-studio-ui)
        (%refresh-studio-ui st status-msg)))))

(defun %sameboy-needs-sfx-host-rom-p (m)
  "Return true when M is a SAMEBOY-MACHINE with no ROM loaded yet."
  (and (typep m 'gbc:sameboy-machine)
       (zerop (gbc:gbc-rom-crc32 m))))

(defun %boot-sfx-host-rom-if-needed (m)
  "If M is a SameBoy machine without a ROM loaded, load and boot the cached
minimal SFX host ROM so APU hardware writes immediately synthesize 48 kHz PCM."
  (when (%sameboy-needs-sfx-host-rom-p m)
    (gbc:gbc-load-rom-octets m (%ensure-sfx-host-rom-octets) :title "SFXHOST")
    (dotimes (i 60)
      (gbc:gbc-step-frame m)
      (when (= (gbc:gbc-read-u8 m #xC000) #x42)
        (return)))
    (when (fboundp 'gbc:gbc-clear-audio)
      (ignore-errors (gbc:gbc-clear-audio m)))))

(defun audition-sfx-patch (patch-or-lab &key machine)
  "Trigger PATCH-OR-LAB on real Game Boy Color APU hardware via MACHINE (or
GBC:*ACTIVE-GBC-STUDIO*). Enables NR52=#x80, NR50=#x77, NR51=#xFF, loads CH3
Wave RAM when channel 3 is selected, and writes the channel's hardware NR
registers directly. Auto-boots a minimal cached SFX host ROM if MACHINE is a
SameBoy instance with no ROM loaded. Returns the 5-element register byte list."
  (let* ((patch (etypecase patch-or-lab
                  (chroma-sfx-patch patch-or-lab)
                  (ui-chroma-sfx-lab (sfx-lab-patch patch-or-lab))))
         (m (or (%sfx-deck-resolve-machine
                 (or machine
                     (when (typep patch-or-lab 'ui-chroma-sfx-lab)
                       (sfx-lab-machine patch-or-lab)))
                 (when (typep patch-or-lab 'ui-chroma-sfx-lab)
                   (sfx-lab-app patch-or-lab)))
                (error 'chroma-error
                       :format-control "AUDITION-SFX-PATCH: no target GBC machine attached or active.")))
         (ch (sfx-patch-channel patch))
         (regs (sfx-patch->nr-regs patch)))
    (%boot-sfx-host-rom-if-needed m)
    ;; Ensure APU power, full master volume, and stereo channel panning
    (unless (logbitp 7 (gbc:gbc-read-u8 m +rNR52+))
      (gbc:gbc-write-u8 m +rNR52+ #x80))
    (gbc:gbc-write-u8 m +rNR50+ #x77)
    (gbc:gbc-write-u8 m +rNR51+ #xFF)
    (destructuring-bind (r0 r1 r2 r3 r4) regs
      (ecase ch
        (1
         (gbc:gbc-write-u8 m +rNR10+ r0)
         (gbc:gbc-write-u8 m +rNR11+ r1)
         (gbc:gbc-write-u8 m +rNR12+ r2)
         (gbc:gbc-write-u8 m +rNR13+ r3)
         (gbc:gbc-write-u8 m +rNR14+ r4))
        (2
         (gbc:gbc-write-u8 m +rNR21+ r1)
         (gbc:gbc-write-u8 m +rNR22+ r2)
         (gbc:gbc-write-u8 m +rNR23+ r3)
         (gbc:gbc-write-u8 m +rNR24+ r4))
        (3
         ;; Disable CH3 DAC while updating Wave RAM ($FF30..$FF3F)
         (gbc:gbc-write-u8 m +rNR30+ #x00)
         (let ((wave (sfx-patch-wave patch)))
           (dotimes (i 16)
             (gbc:gbc-write-u8 m (+ #xFF30 i) (aref wave i))))
         (gbc:gbc-write-u8 m +rNR30+ r0)
         (gbc:gbc-write-u8 m +rNR31+ r1)
         (gbc:gbc-write-u8 m +rNR32+ r2)
         (gbc:gbc-write-u8 m +rNR33+ r3)
         (gbc:gbc-write-u8 m +rNR34+ r4))
        (4
         (gbc:gbc-write-u8 m +rNR41+ r1)
         (gbc:gbc-write-u8 m +rNR42+ r2)
         (gbc:gbc-write-u8 m +rNR43+ r3)
         (gbc:gbc-write-u8 m +rNR44+ r4))))
    ;; Mock machine does not synthesize read-only NR52 status bits; set active bit for meters
    (when (typep m 'gbc:mock-gbc-machine)
      (gbc:gbc-write-u8 m +rNR52+
                        (logior #x80 (gbc:gbc-read-u8 m +rNR52+) (ash 1 (1- ch)))))
    (when (typep patch-or-lab 'ui-chroma-sfx-lab)
      (setf (sfx-lab-last-regs patch-or-lab) regs))
    (%sfx-deck-notify-studio
     m
     (format nil "Auditioned ~A on CH~D" (sfx-patch-name patch) ch))
    regs))

;;; ---------------------------------------------------------------------------
;;; 3. UI-CHROMA-SFX-LAB Methods (0-B Idle Motif Widget)
;;; ---------------------------------------------------------------------------

(defun %sfx-lab-target-machine (node)
  (%sfx-deck-resolve-machine (sfx-lab-machine node) (sfx-lab-app node)))

(defun %sfx-lab-notify-change (node)
  (when (sfx-lab-on-change node)
    (funcall (sfx-lab-on-change node) node))
  (generix.ui:ui-invalidate node)
  node)

(defun %sfx-lab-select-preset (node preset-kw &key (audition-p nil))
  (setf (sfx-lab-patch node) (%make-sfx-preset-patch preset-kw)
        (sfx-lab-active-preset node) preset-kw)
  (when (and audition-p (%sfx-lab-target-machine node))
    (ignore-errors (audition-sfx-patch node)))
  (%sfx-lab-notify-change node))

;; Pure layout geometry helpers shared by UI-RENDER and UI-HANDLE-POINTER

(defun %sfx-lab-preset-rect (node idx)
  (let* ((pad 10)
         (gap 4)
         (avail (max 240 (- (generix.ui:ui-w node) (* 2 pad) (* 5 gap))))
         (pw (max 38 (floor avail 6))))
    (values (+ pad (* idx (+ pw gap))) 26 pw 22)))

(defun %sfx-lab-channel-rect (node ch-idx)
  "CH-IDX is 0..3 for CH1..CH4."
  (let* ((pad 10)
         (gap 6)
         (cw 48))
    (values (+ pad (* ch-idx (+ cw gap))) 54 cw 22)))

(defun %sfx-lab-audition-rect (node)
  (let ((w (max 92 (min 120 (- (generix.ui:ui-w node) 236)))))
    (values (- (generix.ui:ui-w node) 10 w) 54 w 22)))

(defun %sfx-lab-slider-rect (node row-idx)
  "ROW-IDX 0..4 = Pitch/Poly, Sweep, Volume, Duty, Decay/Len."
  (let* ((pad 10)
         (lbl-w 58)
         (val-w 52)
         (bar-w (max 100 (- (generix.ui:ui-w node) (* 2 pad) lbl-w val-w))))
    (values (+ pad lbl-w) (+ 86 (* row-idx 24)) bar-w 16)))

(defun %sfx-lab-wave-rect (node)
  (values 10 208 (max 160 (- (generix.ui:ui-w node) 20)) 34))

(defun %sfx-lab-slider-fraction (patch row-idx)
  (let ((ch (sfx-patch-channel patch)))
    (case row-idx
      (0 (if (= ch 4)
             (/ (sfx-patch-noise-poly patch) 255.0)
             (/ (sfx-patch-period patch) 2047.0)))
      (1 (/ (+ (sfx-patch-sweep patch) 7) 14.0))
      (2 (/ (sfx-patch-volume patch) 15.0))
      (3 (/ (sfx-patch-duty patch) 3.0))
      (4 (if (= ch 3)
             (/ (min 60 (sfx-patch-length-frames patch)) 60.0)
             (/ (sfx-patch-env-pace patch) 7.0)))
      (otherwise 0.0))))

(defun %sfx-lab-apply-slider (node row-idx ratio)
  (let* ((p (sfx-lab-patch node))
         (ch (sfx-patch-channel p))
         (r (max 0.0 (min 1.0 (float ratio 1.0)))))
    (case row-idx
      (0 (if (= ch 4)
             (setf (sfx-patch-noise-poly p) (round (* r 255)))
             (setf (sfx-patch-period p) (round (* r 2047)))))
      (1 (setf (sfx-patch-sweep p) (- (round (* r 14)) 7)))
      (2 (setf (sfx-patch-volume p) (round (* r 15))))
      (3 (setf (sfx-patch-duty p) (round (* r 3))))
      (4 (if (= ch 3)
             (setf (sfx-patch-length-frames p) (max 1 (round (* r 60))))
             (setf (sfx-patch-env-pace p) (round (* r 7))))))
    (setf (sfx-lab-active-preset node) nil)
    (%sfx-lab-notify-change node)))

(defmethod generix.ui:ui-render ((node ui-chroma-sfx-lab) canvas theme root)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (p (sfx-lab-patch node))
         (ch (sfx-patch-channel p))
         (regs (sfx-patch->nr-regs p)))
    ;; Outer sunken well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
     :bevel 2 :sunken-p t)
    ;; Title line
    (generix.canvas:canvas-draw-text
     canvas
     (format nil "SFX LAB: ~A  [CH~D]  NR: ~{~2,'0X~^ ~}"
             (sfx-patch-name p) ch regs)
     (+ dx 10) (+ dy 8) (generix.theme:theme-syn-def theme) :font :mono-small)
    ;; 6 Preset pills
    (dotimes (i 6)
      (multiple-value-bind (px py pw ph) (%sfx-lab-preset-rect node i)
        (let* ((kw (svref *%sfx-lab-preset-order* i))
               (sel-p (eq kw (sfx-lab-active-preset node)))
               (bg (if sel-p #x2C5470FF #x202A38FF)))
          (generix.canvas:canvas-fill-bevel-rect
           canvas (+ dx px) (+ dy py) pw ph bg
           (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
           :bevel 1 :sunken-p sel-p)
          (generix.canvas:canvas-draw-text
           canvas (svref *%sfx-lab-preset-labels* i)
           (+ dx px 6) (+ dy py 5)
           (if sel-p #xF8F8FFFF (generix.theme:theme-well-fg theme))
           :font :mono-small))))
    ;; 4 Channel selector pills (CH1..CH4)
    (let ((ch-cols #(#xD8A828FF #x28A8D8FF #x28B868FF #xC848B8FF)))
      (dotimes (i 4)
        (multiple-value-bind (cx cy cw chh) (%sfx-lab-channel-rect node i)
          (let ((sel-p (= (1+ i) ch)))
            (generix.canvas:canvas-fill-bevel-rect
             canvas (+ dx cx) (+ dy cy) cw chh
             (if sel-p (svref ch-cols i) #x202A38FF)
             (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
             :bevel 1 :sunken-p sel-p)
            (generix.canvas:canvas-draw-text
             canvas (svref *%sfx-lab-channel-labels* i)
             (+ dx cx 10) (+ dy cy 5)
             (if sel-p #x10141CFF (generix.theme:theme-well-fg theme))
             :font :mono-bold)))))
    ;; AUDITION button
    (multiple-value-bind (ax ay aw ah) (%sfx-lab-audition-rect node)
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx ax) (+ dy ay) aw ah #x286848FF
       (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
       :bevel 2)
      (generix.canvas:canvas-draw-text
       canvas "AUDITION" (+ dx ax 14) (+ dy ay 5) #xF8FFF8FF :font :mono-bold))
    ;; 5 Interactive sliders
    (let ((lbls (vector (if (= ch 4) "POLY:" "PITCH:")
                        "SWEEP:"
                        "VOL:"
                        "DUTY:"
                        (if (= ch 3) "LEN:" "DECAY:")))
          (vals (vector (if (= ch 4)
                            (format nil "$~2,'0X" (sfx-patch-noise-poly p))
                            (format nil "~4D" (sfx-patch-period p)))
                        (format nil "~@D" (sfx-patch-sweep p))
                        (format nil "~2D" (sfx-patch-volume p))
                        (svref *%sfx-lab-duty-names* (sfx-patch-duty p))
                        (if (= ch 3)
                            (format nil "~2DF" (sfx-patch-length-frames p))
                            (format nil "~D" (sfx-patch-env-pace p)))))
          (cols #(#x48B8F8FF #xF0B040FF #x40D870FF #xC080F8FF #xF06880FF)))
      (dotimes (r 5)
        (multiple-value-bind (bx by bw bh) (%sfx-lab-slider-rect node r)
          (let* ((frac (%sfx-lab-slider-fraction p r))
                 (fill-w (round (* bw frac))))
            (generix.canvas:canvas-draw-text
             canvas (svref lbls r) (+ dx 10) (+ dy by 2)
             (generix.theme:theme-well-fg theme) :font :mono-small)
            (generix.canvas:canvas-fill-bevel-rect
             canvas (+ dx bx) (+ dy by) bw bh #x161D28FF
             (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
             :bevel 1 :sunken-p t)
            (when (plusp fill-w)
              (generix.canvas:canvas-fill-rect
               canvas (+ dx bx 1) (+ dy by 1) (max 1 (- fill-w 2)) (max 1 (- bh 2))
               (svref cols r)))
            (generix.canvas:canvas-draw-text
             canvas (svref vals r) (+ dx bx bw 6) (+ dy by 2)
             (generix.theme:theme-syn-num theme) :font :mono-small)))))
    ;; CH3 Wave RAM preview strip (32 4-bit samples)
    (multiple-value-bind (wx wy ww wh) (%sfx-lab-wave-rect node)
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx wx) (+ dy wy) ww wh #x121822FF
       (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
       :bevel 1 :sunken-p t)
      (let* ((wave (sfx-patch-wave p))
             (step-w (max 2 (floor (- ww 8) 32)))
             (bar-col (if (= ch 3) #x40E880FF #x486878FF)))
        (dotimes (s 32)
          (let* ((byte (aref wave (ash s -1)))
                 (nib (if (evenp s) (ash byte -4) (logand byte #x0F)))
                 (bh (max 2 (floor (* (- wh 6) nib) 15)))
                 (sx (+ dx wx 4 (* s step-w)))
                 (sy (+ dy wy wh -3 (- bh))))
            (generix.canvas:canvas-fill-rect
             canvas sx sy (max 1 (1- step-w)) bh bar-col)))))
    ;; Live (def-sfx ...) preview footer
    (when (> h 262)
      (let* ((src (export-sfx-lisp p))
             (nl (position #\Newline src))
             (line1 (if nl (subseq src 0 nl) src))
             (line2 (if nl (subseq src (1+ nl)) "")))
        (generix.canvas:canvas-draw-text
         canvas line1 (+ dx 10) (+ dy 250) (generix.theme:theme-syn-str theme) :font :mono-small)
        (when (plusp (length line2))
          (generix.canvas:canvas-draw-text
           canvas line2 (+ dx 10) (+ dy 266) (generix.theme:theme-syn-num theme) :font :mono-small))))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-sfx-lab) (button (eql 272)))
  (values :edit "Click preset, CH1..CH4, parameter slider, or AUDITION to play on GBC APU"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-sfx-lab) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; 1. Preset pills
      (dotimes (i 6)
        (multiple-value-bind (px py pw ph) (%sfx-lab-preset-rect node i)
          (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
            (%sfx-lab-select-preset node (svref *%sfx-lab-preset-order* i) :audition-p t)
            (return-from generix.ui:ui-handle-pointer t))))
      ;; 2. Channel selector pills
      (dotimes (i 4)
        (multiple-value-bind (cx cy cw chh) (%sfx-lab-channel-rect node i)
          (when (and (<= cx lx) (< lx (+ cx cw)) (<= cy ly) (< ly (+ cy chh)))
            (setf (sfx-patch-channel (sfx-lab-patch node)) (1+ i)
                  (sfx-lab-active-preset node) nil)
            (%sfx-lab-notify-change node)
            (return-from generix.ui:ui-handle-pointer t))))
      ;; 3. AUDITION button
      (multiple-value-bind (ax ay aw ah) (%sfx-lab-audition-rect node)
        (when (and (<= ax lx) (< lx (+ ax aw)) (<= ay ly) (< ly (+ ay ah)))
          (when (%sfx-lab-target-machine node)
            (ignore-errors (audition-sfx-patch node)))
          (generix.ui:ui-invalidate node)
          (return-from generix.ui:ui-handle-pointer t)))
      ;; 4. 5 Interactive sliders
      (dotimes (r 5)
        (multiple-value-bind (bx by bw bh) (%sfx-lab-slider-rect node r)
          (when (and (<= bx lx) (<= lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (%sfx-lab-apply-slider node r (/ (float (- lx bx)) (max 1.0 (float bw))))
            (return-from generix.ui:ui-handle-pointer t)))))))

;;; ---------------------------------------------------------------------------
;;; 4. UI-CHROMA-UGE-DECK (External Thor Tracker .uge Deck + NR51 Mute/Solo)
;;; ---------------------------------------------------------------------------

(defclass ui-chroma-uge-deck (generix.ui:ui-node)
  ((app            :initarg :app       :initform nil :accessor uge-deck-app)
   (machine        :initarg :machine   :initform nil :accessor uge-deck-machine)
   (slots          :initform nil       :accessor %uge-deck-slots-list)
   (selected-index :initform 0         :accessor uge-deck-selected-index)
   (playing-index  :initform nil       :accessor uge-deck-playing-index)
   (muted          :initform (make-array 4 :initial-element nil) :reader %uge-deck-muted)
   (solo-channel   :initform nil       :accessor uge-deck-solo-channel)
   (level-buf      :initform (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)
                   :reader %uge-deck-level-buf)
   (import-preview :initform "(import-uge-song 'MainTheme \"music/main.uge\" :bank :auto)"
                   :accessor uge-deck-import-preview)
   (on-change      :initarg :on-change :initform nil :accessor uge-deck-on-change))
  (:default-initargs :focusable-p t :min-w 360 :min-h 290 :weight 1)
  (:documentation "External Thor Tracker .uge song deck with live CH1..CH4 NR51 mute/solo & APU meters (0-B idle)."))

(defun %uge-deck-target-machine (deck)
  (%sfx-deck-resolve-machine (uge-deck-machine deck) (uge-deck-app deck)))

(defun uge-deck-slots (deck)
  "Return the list of external Thor Tracker .uge song slot plists on DECK."
  (check-type deck ui-chroma-uge-deck)
  (%uge-deck-slots-list deck))

(defun %uge-slot-import-form (slot)
  (format nil "(import-uge-song '~A ~S :bank :auto)"
          (or (getf slot :name) "UgeSong")
          (or (getf slot :path) "<in-memory-uge>")))

(defun uge-deck-add-slot (deck path-or-octets &key name title)
  "Register an external Thor Tracker / hUGE .uge song (file path, raw octet
vector, or CHROMA-SONG-ASSET) as a playable slot in DECK. Returns the slot plist."
  (check-type deck ui-chroma-uge-deck)
  (let* ((idx (length (%uge-deck-slots-list deck)))
         (path-str (cond
                     ((pathnamep path-or-octets) (namestring path-or-octets))
                     ((stringp path-or-octets) path-or-octets)
                     (t nil)))
         (base-name (or name
                        (and path-str (pathname-name (pathname path-str)))
                        (and (typep path-or-octets 'chroma-song-asset)
                             (song-asset-name path-or-octets))
                        (format nil "UGE_SLOT_~D" idx)))
         (clean-name (normalize-symbol-name base-name))
         (song (cond
                 ((typep path-or-octets 'chroma-song-asset) path-or-octets)
                 ((and (vectorp path-or-octets) (not (stringp path-or-octets)))
                  (parse-uge-octets path-or-octets :name clean-name))
                 ((and path-str (probe-file path-str))
                  (%load-uge-song-source path-str :song-name clean-name))
                 (t nil)))
         (slot (list :index idx
                     :name clean-name
                     :path path-str
                     :source path-or-octets
                     :title (or title
                                (and song (song-asset-title song))
                                clean-name)
                     :artist (or (and song (song-asset-artist song)) "")
                     :patterns (if song (length (song-asset-patterns song)) 0)
                     :ticks-per-row (if song (song-asset-ticks-per-row song) 0)
                     :missing-p (and path-str (null song) t))))
    (setf (%uge-deck-slots-list deck)
          (append (%uge-deck-slots-list deck) (list slot))
          (uge-deck-import-preview deck) (%uge-slot-import-form slot))
    (when (uge-deck-on-change deck)
      (funcall (uge-deck-on-change deck) deck))
    (generix.ui:ui-invalidate deck)
    slot))

(defun %uge-deck-effective-nr51 (deck)
  "Compute the GBC NR51 ($FF25) stereo panning mask for DECK's CH1..CH4 mute/solo state.
Bit i = CH(i+1) Right, Bit (i+4) = CH(i+1) Left."
  (let ((mask #xFF)
        (solo (uge-deck-solo-channel deck))
        (muted (%uge-deck-muted deck)))
    (dotimes (i 4 mask)
      (let* ((ch (1+ i))
             (is-muted (if solo (/= ch solo) (not (null (aref muted i))))))
        (when is-muted
          (setf mask (logand mask (lognot (ash #x11 i)))))))))

(defun %uge-deck-apply-nr51 (deck &optional machine)
  "Write DECK's effective CH1..CH4 mute/solo mask to live hardware NR51 ($FF25)."
  (let ((mask (%uge-deck-effective-nr51 deck))
        (m (or machine (%uge-deck-target-machine deck))))
    (when (and m (gbc:gbc-open-p m))
      (gbc:gbc-write-u8 m +rNR51+ mask))
    mask))

(defun uge-deck-channel-muted-p (deck channel)
  "Return T if CHANNEL (1..4 or :ch1..:ch4) is muted on DECK (respecting solo)."
  (check-type deck ui-chroma-uge-deck)
  (let ((ch (%normalize-sfx-channel channel))
        (solo (uge-deck-solo-channel deck)))
    (if solo
        (/= ch solo)
        (not (null (aref (%uge-deck-muted deck) (1- ch)))))))

(defun (setf uge-deck-channel-muted-p) (muted-p deck channel)
  "Mute or unmute CHANNEL (1..4 or :ch1..:ch4) on DECK and immediately mask live NR51."
  (check-type deck ui-chroma-uge-deck)
  (let ((ch (%normalize-sfx-channel channel)))
    (setf (uge-deck-solo-channel deck) nil
          (aref (%uge-deck-muted deck) (1- ch)) (and muted-p t))
    (%uge-deck-apply-nr51 deck)
    (when (uge-deck-on-change deck)
      (funcall (uge-deck-on-change deck) deck))
    (generix.ui:ui-invalidate deck)
    (and muted-p t)))

(defun %uge-deck-toggle-solo (deck channel)
  (let ((ch (%normalize-sfx-channel channel)))
    (setf (uge-deck-solo-channel deck)
          (if (eql (uge-deck-solo-channel deck) ch) nil ch))
    (%uge-deck-apply-nr51 deck)
    (when (uge-deck-on-change deck)
      (funcall (uge-deck-on-change deck) deck))
    (generix.ui:ui-invalidate deck)
    (uge-deck-solo-channel deck)))

(defun %uge-deck-find-slot (deck index-or-name)
  (let ((slots (%uge-deck-slots-list deck)))
    (cond
      ((integerp index-or-name)
       (when (<= 0 index-or-name (1- (length slots)))
         (nth index-or-name slots)))
      ((or (stringp index-or-name) (symbolp index-or-name))
       (let ((target (normalize-symbol-name index-or-name)))
         (or (find target slots :key (lambda (s) (getf s :name)) :test #'string-equal)
             (find target slots :key (lambda (s) (getf s :title)) :test #'string-equal))))
      (t nil))))

(defun uge-deck-audition-slot (deck index-or-name &key machine)
  "Compile and audition slot INDEX-OR-NAME in GBC Studio via AUDITION-UGE-IN-STUDIO,
preserving DECK's live CH1..CH4 NR51 mute/solo mask. Returns (values program song-asset)."
  (check-type deck ui-chroma-uge-deck)
  (let ((slot (%uge-deck-find-slot deck index-or-name)))
    (unless slot
      (error 'chroma-error
             :format-control "UGE deck slot not found: ~S"
             :format-arguments (list index-or-name)))
    (let ((target-m (or machine (%uge-deck-target-machine deck))))
      (multiple-value-bind (prog song)
          (audition-uge-in-studio (getf slot :source) :machine target-m)
        (setf (uge-deck-selected-index deck) (getf slot :index)
              (uge-deck-playing-index deck) (getf slot :index)
              (uge-deck-import-preview deck) (%uge-slot-import-form slot))
        (%uge-deck-apply-nr51 deck target-m)
        (when (uge-deck-on-change deck)
          (funcall (uge-deck-on-change deck) deck))
        (generix.ui:ui-invalidate deck)
        (values prog song)))))

;; Layout geometry helpers shared by UI-RENDER and UI-HANDLE-POINTER

(defun %uge-deck-play-rect (node)
  (values (- (generix.ui:ui-w node) 86) 6 76 18))

(defun %uge-deck-slot-rect (node row-idx)
  (values 10 (+ 28 (* row-idx 22)) (max 180 (- (generix.ui:ui-w node) 20)) 20))

(defun %uge-deck-channel-col-rect (node ch-idx)
  "Return (values x y w h) for mixer column CH-IDX (0..3)."
  (let* ((pad 10)
         (gap 8)
         (avail (max 240 (- (generix.ui:ui-w node) (* 2 pad) (* 3 gap))))
         (cw (max 56 (floor avail 4))))
    (values (+ pad (* ch-idx (+ cw gap))) 146 cw 92)))

(defun %uge-deck-mute-rect (node ch-idx)
  (multiple-value-bind (cx cy cw chh) (%uge-deck-channel-col-rect node ch-idx)
    (declare (ignore chh))
    (let ((bw (max 22 (floor (- cw 12) 2))))
      (values (+ cx 4) (+ cy 66) bw 20))))

(defun %uge-deck-solo-rect (node ch-idx)
  (multiple-value-bind (cx cy cw chh) (%uge-deck-channel-col-rect node ch-idx)
    (declare (ignore chh))
    (let ((bw (max 22 (floor (- cw 12) 2))))
      (values (+ cx 8 bw) (+ cy 66) bw 20))))

(defmethod generix.ui:ui-render ((node ui-chroma-uge-deck) canvas theme root)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (slots (%uge-deck-slots-list node))
         (nr51 (%uge-deck-effective-nr51 node))
         (m (%uge-deck-target-machine node))
         (levels (%uge-deck-level-buf node)))
    ;; Read live 4-channel APU levels into pre-allocated buffer (0 B consed)
    (if (and m (gbc:gbc-open-p m))
        (gbc:gbc-apu-levels-into m levels)
        (fill levels 0))
    ;; Outer sunken well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
     :bevel 2 :sunken-p t)
    ;; Header
    (generix.canvas:canvas-draw-text
     canvas
     (format nil "THOR .UGE DECK (~D)  NR51:$~2,'0X" (length slots) nr51)
     (+ dx 10) (+ dy 8) (generix.theme:theme-syn-def theme) :font :mono-small)
    ;; PLAY selected slot button
    (multiple-value-bind (px py pw ph) (%uge-deck-play-rect node)
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx px) (+ dy py) pw ph #x286848FF
       (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
       :bevel 1)
      (generix.canvas:canvas-draw-text
       canvas "PLAY .UGE" (+ dx px 8) (+ dy py 4) #xF8FFF8FF :font :mono-small))
    ;; Up to 5 external .uge slot rows
    (if (null slots)
        (generix.canvas:canvas-draw-text
         canvas "No .uge slots loaded (use uge-deck-add-slot)"
         (+ dx 14) (+ dy 34) (generix.theme:theme-well-fg theme) :font :mono-small)
        (loop for slot in slots
              for row from 0 below 5
              do (multiple-value-bind (sx sy sw sh) (%uge-deck-slot-rect node row)
                   (let* ((sel-p (eql row (uge-deck-selected-index node)))
                          (play-p (eql row (uge-deck-playing-index node)))
                          (bg (cond (play-p #x22483CFF) (sel-p #x283850FF) (t #x18202CFF))))
                     (generix.canvas:canvas-fill-bevel-rect
                      canvas (+ dx sx) (+ dy sy) sw sh bg
                      (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
                      :bevel 1 :sunken-p sel-p)
                     (generix.canvas:canvas-draw-text
                      canvas
                      (format nil "~A~D: ~A  (~Dp TPR:~D)"
                              (if play-p "> " "  ")
                              row
                              (getf slot :title)
                              (getf slot :patterns)
                              (getf slot :ticks-per-row))
                      (+ dx sx 6) (+ dy sy 4)
                      (if play-p #x90FFA8FF (generix.theme:theme-well-fg theme))
                      :font :mono-small)))))
    ;; 4-Channel APU level meters + Mute/Solo controls
    (let ((ch-cols #(#xE8C038FF #x38C8F8FF #x40E078FF #xE060D8FF)))
      (dotimes (i 4)
        (multiple-value-bind (cx cy cw chh) (%uge-deck-channel-col-rect node i)
          (let* ((ch (1+ i))
                 (muted-p (uge-deck-channel-muted-p node ch))
                 (solo-p (eql (uge-deck-solo-channel node) ch))
                 (lvl (if muted-p 0 (aref levels i)))
                 (bar-max-h 38)
                 (bar-h (floor (* bar-max-h lvl) 255)))
            (generix.canvas:canvas-fill-bevel-rect
             canvas (+ dx cx) (+ dy cy) cw chh #x141A24FF
             (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
             :bevel 1 :sunken-p t)
            (generix.canvas:canvas-draw-text
             canvas (svref *%sfx-lab-channel-labels* i)
             (+ dx cx 6) (+ dy cy 4)
             (if muted-p #x687080FF (svref ch-cols i))
             :font :mono-bold)
            ;; Vertical APU level meter well
            (let ((mx (+ dx cx 6))
                  (my (+ dy cy 20))
                  (mw (- cw 12)))
              (generix.canvas:canvas-fill-rect canvas mx my mw bar-max-h #x0C1018FF)
              (when (plusp bar-h)
                (generix.canvas:canvas-fill-rect
                 canvas (+ mx 1) (+ my (- bar-max-h bar-h))
                 (max 1 (- mw 2)) bar-h (svref ch-cols i))))
            ;; [M] Mute button
            (multiple-value-bind (bx by bw bh) (%uge-deck-mute-rect node i)
              (generix.canvas:canvas-fill-bevel-rect
               canvas (+ dx bx) (+ dy by) bw bh
               (if muted-p #xA83038FF #x222C3AFF)
               (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
               :bevel 1 :sunken-p muted-p)
              (generix.canvas:canvas-draw-text
               canvas "M" (+ dx bx (max 4 (floor (- bw 8) 2))) (+ dy by 4)
               #xF8F8FFFF :font :mono-bold))
            ;; [S] Solo button
            (multiple-value-bind (bx by bw bh) (%uge-deck-solo-rect node i)
              (generix.canvas:canvas-fill-bevel-rect
               canvas (+ dx bx) (+ dy by) bw bh
               (if solo-p #xC89020FF #x222C3AFF)
               (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
               :bevel 1 :sunken-p solo-p)
              (generix.canvas:canvas-draw-text
               canvas "S" (+ dx bx (max 4 (floor (- bw 8) 2))) (+ dy by 4)
               (if solo-p #x10141CFF #xF8F8FFFF) :font :mono-bold))))))
    ;; (import-uge-song ...) preview footer
    (when (> h 254)
      (generix.canvas:canvas-draw-text
       canvas (uge-deck-import-preview node)
       (+ dx 10) (+ dy 250) (generix.theme:theme-syn-str theme) :font :mono-small))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-uge-deck) (button (eql 272)))
  (values :edit "Click .uge slot to select, PLAY .UGE to audition, or M/S to mask live NR51"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-uge-deck) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; 1. PLAY button
      (multiple-value-bind (px py pw ph) (%uge-deck-play-rect node)
        (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
          (let ((sel (uge-deck-selected-index node)))
            (when (< sel (length (%uge-deck-slots-list node)))
              (ignore-errors (uge-deck-audition-slot node sel))))
          (return-from generix.ui:ui-handle-pointer t)))
      ;; 2. Slot rows (click selects and updates preview)
      (dotimes (row (min 5 (length (%uge-deck-slots-list node))))
        (multiple-value-bind (sx sy sw sh) (%uge-deck-slot-rect node row)
          (when (and (<= sx lx) (< lx (+ sx sw)) (<= sy ly) (< ly (+ sy sh)))
            (let ((slot (nth row (%uge-deck-slots-list node))))
              (setf (uge-deck-selected-index node) row
                    (uge-deck-import-preview node) (%uge-slot-import-form slot))
              (generix.ui:ui-invalidate node)
              (return-from generix.ui:ui-handle-pointer t)))))
      ;; 3. Per-channel M (Mute) and S (Solo) buttons
      (dotimes (i 4)
        (multiple-value-bind (bx by bw bh) (%uge-deck-mute-rect node i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (let ((ch (1+ i)))
              (setf (uge-deck-channel-muted-p node ch)
                    (not (uge-deck-channel-muted-p node ch))))
            (return-from generix.ui:ui-handle-pointer t)))
        (multiple-value-bind (bx by bw bh) (%uge-deck-solo-rect node i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (%uge-deck-toggle-solo node (1+ i))
            (return-from generix.ui:ui-handle-pointer t)))))))
