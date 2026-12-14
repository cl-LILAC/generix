;;;; CHROMA Wave 3 Track 1: Chiptune Audio DSL, Thor Tracker / hUGE .uge Importer,
;;;; and Pure-SM83 4-Channel Game Boy Color APU Music & SFX Driver.
;;;;
;;;; Provides:
;;;;   - NOTE->GB-PERIOD: exact 72-note (C-3..B-8) 11-bit Game Boy frequency table
;;;;   - DEF-SFX: declarative hardware APU SFX compiler (CH1/CH2/CH3/CH4)
;;;;   - DEF-SONG: declarative 4-channel pattern song compiler
;;;;   - PARSE-UGE-OCTETS / IMPORT-UGE-SONG: pure-CL binary parser for hUGETracker /
;;;;     Thor Tracker .uge v5 & v6 files emitting playable ROM song tables
;;;;   - EMIT-AUDIO-DRIVER: compact pure-SM83 4-channel APU driver (ChromaAudioInit,
;;;;     ChromaAudioPlaySong, ChromaAudioPlaySfx, ChromaAudioTick) with SFX priority
;;;;     override and MBC5 ROMX bank switching support
;;;;   - EMIT-PLAY-SFX / EMIT-PLAY-SONG / EMIT-AUDIO-TICK convenience emitters

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Game Boy 11-bit Note Frequency Table (C-3 = 0 .. B-8 = 71)
;;; ---------------------------------------------------------------------------

(defparameter +gb-note-periods+
  ;; Exact official hUGETracker / devrs.com 72-entry 11-bit GB period table
  ;; (C-3 = 44 .. A-4 = 1452 .. A-5 = 1750 [440 Hz] .. B-8 = 2015).
  #(  44  156  262  363  457  547  631  710  786  854  923  986
    1046 1102 1155 1205 1253 1297 1339 1379 1417 1452 1486 1517
    1546 1575 1602 1627 1650 1673 1694 1714 1732 1750 1767 1783
    1798 1812 1825 1837 1849 1860 1871 1881 1890 1899 1907 1915
    1923 1930 1936 1943 1949 1954 1959 1964 1969 1974 1978 1982
    1985 1988 1992 1995 1998 2001 2004 2006 2009 2011 2013 2015))

(defparameter +gb-noise-periods+
  ;; 72-entry NR43 base table (clock shift [7:4] | divisor [2:0], bit 3 left 0 for instrument width).
  ;; Low notes -> deep kick/rumble; mid notes -> snare; high notes -> crisp hi-hat.
  #(#x77 #x76 #x75 #x74 #x73 #x72 #x71 #x70 #x67 #x66 #x65 #x64
    #x63 #x62 #x61 #x60 #x57 #x56 #x55 #x54 #x53 #x52 #x51 #x50
    #x47 #x46 #x45 #x44 #x43 #x42 #x41 #x40 #x37 #x36 #x35 #x34
    #x33 #x32 #x31 #x30 #x27 #x26 #x25 #x24 #x23 #x22 #x21 #x20
    #x17 #x16 #x15 #x14 #x13 #x12 #x11 #x10 #x07 #x06 #x05 #x04
    #x03 #x02 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00))

(defconstant +audio-row-empty+ #xFF)
(defconstant +audio-row-cut+   #xFE)
(defconstant +uge-empty-note+  90)

(defun %parse-note-index (note-spec)
  "Parse NOTE-SPEC into a hUGE note index 0..71 (C-3=0..B-8=71), or NIL for rest,
or :CUT for note-cut. Signals CHROMA-ERROR on invalid note syntax."
  (cond
    ((or (null note-spec)
         (eql note-spec +uge-empty-note+)
         (member note-spec '(:rest :r :--- :___ :-)))
     nil)
    ((member note-spec '(:cut :off :===))
     :cut)
    ((integerp note-spec)
     (unless (<= 0 note-spec 71)
       (error 'chroma-error
              :format-control "GB note index ~D out of range (0..71 for C-3..B-8)."
              :format-arguments (list note-spec)))
     note-spec)
    ((or (symbolp note-spec) (stringp note-spec))
     (let* ((raw (string-trim '(#\Space #\Tab)
                              (string-upcase (if (symbolp note-spec)
                                                 (symbol-name note-spec)
                                                 note-spec))))
            (len (length raw)))
       (when (member raw '("" "---" "___" "REST" "R" "-") :test #'string=)
         (return-from %parse-note-index nil))
       (when (member raw '("CUT" "OFF" "===") :test #'string=)
         (return-from %parse-note-index :cut))
       (unless (>= len 2)
         (error 'chroma-error
                :format-control "Invalid GB note specification: ~S"
                :format-arguments (list note-spec)))
       (let* ((letter (char raw 0))
              (base (case letter
                      (#\C 0) (#\D 2) (#\E 4) (#\F 5) (#\G 7) (#\A 9) (#\B 11)
                      (otherwise
                       (error 'chroma-error
                              :format-control "Invalid note letter ~S in ~S"
                              :format-arguments (list letter note-spec)))))
              (pos 1)
              (acc 0))
         (when (< pos len)
           (let ((ch (char raw pos)))
             (cond
               ((or (char= ch #\#) (char= ch #\S))
                (setf acc 1)
                (incf pos))
               ((char= ch #\B)
                (setf acc -1)
                (incf pos)))))
         (when (and (< pos len) (member (char raw pos) '(#\- #\_)))
           (incf pos))
         (unless (< pos len)
           (error 'chroma-error
                  :format-control "Missing octave digit in GB note: ~S"
                  :format-arguments (list note-spec)))
         (let ((oct (parse-integer raw :start pos :junk-allowed nil)))
           (let ((idx (+ (* (- oct 3) 12) base acc)))
             (unless (<= 0 idx 71)
               (error 'chroma-error
                      :format-control "GB note ~S (index ~D) out of playable range C-3..B-8."
                      :format-arguments (list note-spec idx)))
             idx)))))
    (t
     (error 'chroma-error
            :format-control "Unsupported GB note specification: ~S"
            :format-arguments (list note-spec)))))

(defun note->gb-period (note-spec)
  "Convert NOTE-SPEC (:c4, :a4, :f#5, \"C-4\", or integer 0..71 where C-3=0..B-8=71)
into its 11-bit Game Boy APU frequency period (0..2047)."
  (let ((idx (%parse-note-index note-spec)))
    (unless (integerp idx)
      (error 'chroma-error
             :format-control "note->gb-period expects a playable note, got ~S."
             :format-arguments (list note-spec)))
    (svref +gb-note-periods+ idx)))

;;; ---------------------------------------------------------------------------
;;; 2. Hardware APU SFX Compiler (DEF-SFX)
;;; ---------------------------------------------------------------------------

(defun %channel-keyword->id (channel)
  (ecase channel
    ((:ch1 0) 0)
    ((:ch2 1) 1)
    ((:ch3 2) 2)
    ((:ch4 3) 3)))

(defun %compile-sfx-step (channel-id spec default-duration)
  "Compile a single SFX step spec plist into a 6-byte list (dur r0 r1 r2 r3 r4)."
  (let ((dur default-duration)
        (r0 0) (r1 0) (r2 0) (r3 0) (r4 0)
        (period nil)
        (trigger t))
    (cond
      ;; Raw 5-byte register list (r0 r1 r2 r3 r4)
      ((and (listp spec) (= (length spec) 5) (every #'integerp spec))
       (destructuring-bind (b0 b1 b2 b3 b4) spec
         (setf r0 b0 r1 b1 r2 b2 r3 b3 r4 b4 trigger nil)))
      ;; Keyword plist
      ((and (listp spec) (keywordp (first spec)))
       (loop for (k v) on spec by #'cddr do
         (case k
           ((:frames :duration :dur) (setf dur v))
           ((:sweep :nr10 :nr30) (setf r0 v))
           ((:nr11 :nr21 :nr31 :nr41) (setf r1 v))
           (:duty (setf r1 (logior (ash (logand v 3) 6) (logand r1 #x3F))))
           (:length (setf r1 (logior (logand r1 #xC0) (logand v #x3F))))
           ((:env :nr12 :nr22 :nr32 :nr42) (setf r2 v))
           ((:nr13 :nr23 :nr33 :nr43 :poly) (setf r3 v))
           ((:nr14 :nr24 :nr34 :nr44) (setf r4 v trigger nil))
           (:note (setf period (note->gb-period v)))
           (:period (setf period (logand v #x7FF)))
           (:trigger (setf trigger (and v t))))))
      (t
       (error 'chroma-error
              :format-control "Invalid DEF-SFX step spec: ~S"
              :format-arguments (list spec))))
    (when (and (= channel-id 2) (zerop r0))
      (setf r0 #x80))
    (when (and (= channel-id 2) (zerop r2))
      (setf r2 #x20))
    (when period
      (setf r3 (logand period #xFF)
            r4 (logior (logand r4 #xC0) (logand (ash period -8) #x07))))
    (when trigger
      (setf r4 (logior r4 #x80)))
    (list (max 1 (min 255 dur))
          (logand r0 #xFF)
          (logand r1 #xFF)
          (logand r2 #xFF)
          (logand r3 #xFF)
          (logand r4 #xFF))))

(defun %define-sfx-asset (name channel duration bank specs)
  (let* ((lbl (normalize-symbol-name name))
         (ch-id (%channel-keyword->id channel))
         (ch-kw (svref #(:ch1 :ch2 :ch3 :ch4) ch-id))
         (step-list
           (cond
             ((null specs)
              ;; Default crisp blip if no body provided
              (list (%compile-sfx-step ch-id
                                       (case ch-id
                                         (3 '(:env #xF2 :poly #x44))
                                         (2 '(:nr30 #x80 :nr32 #x20 :note :c5))
                                         (otherwise '(:duty 2 :env #xF3 :note :c5)))
                                       duration)))
             ;; Flat plist directly in body: (def-sfx foo (:channel :ch1) :duty 2 :env #xF3 :note :c5)
             ((keywordp (first specs))
              (list (%compile-sfx-step ch-id specs duration)))
             ;; Raw 5 integers directly in body
             ((and (= (length specs) 5) (every #'integerp specs))
              (list (%compile-sfx-step ch-id specs duration)))
             ;; List of step forms
             (t
              (mapcar (lambda (st) (%compile-sfx-step ch-id st duration)) specs))))
         (bytes (make-array (+ 2 (* 6 (length step-list)))
                            :element-type '(unsigned-byte 8)
                            :initial-element 0)))
    (setf (aref bytes 0) ch-id)
    (let ((pos 1))
      (dolist (st step-list)
        (dolist (b st)
          (setf (aref bytes pos) b)
          (incf pos)))
      (setf (aref bytes pos) 0))
    (let ((asset (make-instance 'chroma-sfx-asset
                                :name lbl
                                :channel ch-kw
                                :regs bytes
                                :label lbl)))
      (when *current-program*
        (multiple-value-bind (sec-kind sec-bank) (%asset-section-placement bank)
          (with-section (lbl :kind sec-kind :bank sec-bank
                             :metadata (list :asset :sfx :channel ch-kw))
            (emit-item (make-chroma-label :name lbl))
            (emit-item (make-chroma-bytes :data bytes))))
        (setf (program-sfx *current-program*)
              (append (remove lbl (program-sfx *current-program*)
                              :key #'sfx-asset-name :test #'string-equal)
                      (list asset))))
      asset)))

(defmacro def-sfx (name (&key (channel :ch1) (duration 8) (bank :rom0)) &body specs)
  "Define a hardware APU SFX asset NAME on CHANNEL (:ch1..:ch4), emit its compact ROM
register sequence, and register a CHROMA-SFX-ASSET on *CURRENT-PROGRAM*."
  `(%define-sfx-asset ',name ,channel ,duration ,bank ',specs))

;;; ---------------------------------------------------------------------------
;;; 3. Default Instruments, Wavetables & Unified ROM Song Emitter
;;; ---------------------------------------------------------------------------

(defun %default-wave-bank ()
  "Return a 16-entry vector of 16-byte packed GBC Wave RAM waveforms."
  (let ((waves (make-array 16))
        ;; 0: rich triangle, 1: 50% square, 2: sawtooth, 3: 25% pulse
        (presets
          (list
           #(#x01 #x23 #x45 #x67 #x89 #xAB #xCD #xEF #xFE #xDC #xBA #x98 #x76 #x54 #x32 #x10)
           #(#xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)
           #(#x01 #x12 #x23 #x34 #x45 #x56 #x67 #x78 #x89 #x9A #xAB #xBC #xCD #xDE #xEF #xFF)
           #(#xFF #xFF #xFF #xFF #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00))))
    (dotimes (i 16 waves)
      (let* ((src (nth (mod i (length presets)) presets))
             (arr (make-array 16 :element-type '(unsigned-byte 8))))
        (replace arr src)
        (setf (aref waves i) arr)))))

(defun %default-instruments ()
  "Return 45 default instrument plists (15 duty, 15 wave, 15 noise)."
  (append
   ;; 0..14: Duty instruments (CH1/CH2)
   (loop for i from 0 below 15
         for duty = (case (mod i 4) (0 2) (1 1) (2 0) (otherwise 3))
         collect (list :type :duty :name (format nil "Duty ~D" (1+ i))
                       :duty duty :length 0 :length-enabled nil
                       :initial-volume 12 :volume-sweep-dir 1 :volume-sweep-change 3
                       :freq-sweep-time 0 :freq-sweep-dir 0 :freq-sweep-shift 0))
   ;; 15..29: Wave instruments (CH3)
   (loop for i from 0 below 15
         collect (list :type :wave :name (format nil "Wave ~D" (1+ i))
                       :length 0 :length-enabled nil
                       :wave-output-level 1 :wave-index (mod i 4)))
   ;; 30..44: Noise instruments (CH4)
   (loop for i from 0 below 15
         collect (list :type :noise :name (format nil "Noise ~D" (1+ i))
                       :length 0 :length-enabled nil
                       :initial-volume 13 :volume-sweep-dir 1 :volume-sweep-change 2
                       :noise-counter-step (if (oddp i) 1 0)))))

(defun %encode-instrument-4bytes (inst)
  "Pack an instrument plist into 4 ROM bytes for ChromaAudioTick."
  (let ((type (getf inst :type :duty)))
    (ecase type
      (:duty
       (let* ((st (logand (or (getf inst :freq-sweep-time) 0) 7))
              (sd (if (zerop (or (getf inst :freq-sweep-dir) 0)) 0 1))
              (ss (logand (or (getf inst :freq-sweep-shift) 0) 7))
              (nrx0 (logior (ash st 4) (ash sd 3) ss))
              (duty (logand (or (getf inst :duty) 2) 3))
              (len  (logand (or (getf inst :length) 0) #x3F))
              (nrx1 (logior (ash duty 6) len))
              (vol  (logand (or (getf inst :initial-volume) 12) #x0F))
              ;; In hUGETracker .uge: vol_sweep_dir 0 = up (GB bit3=1), 1 = down (GB bit3=0)
              (vdir (if (zerop (or (getf inst :volume-sweep-dir) 1)) 1 0))
              (vchg (logand (or (getf inst :volume-sweep-change) 0) 7))
              (nrx2 (logior (ash vol 4) (ash vdir 3) vchg))
              (nrx4 (logior #x80 (if (getf inst :length-enabled) #x40 0))))
         (list nrx0 nrx1 nrx2 nrx4)))
      (:wave
       (let* ((widx (logand (or (getf inst :wave-index) 0) #x0F))
              (nr31 (logand (or (getf inst :length) 0) #xFF))
              (wvol (logand (or (getf inst :wave-output-level) 1) 3))
              (nr32 (ash wvol 5))
              (nr34 (logior #x80 (if (getf inst :length-enabled) #x40 0))))
         (list widx nr31 nr32 nr34)))
      (:noise
       (let* ((w7   (if (zerop (or (getf inst :noise-counter-step) 0)) 0 #x08))
              (nr41 (logand (or (getf inst :length) 0) #x3F))
              (vol  (logand (or (getf inst :initial-volume) 13) #x0F))
              (vdir (if (zerop (or (getf inst :volume-sweep-dir) 1)) 1 0))
              (vchg (logand (or (getf inst :volume-sweep-change) 0) 7))
              (nr42 (logior (ash vol 4) (ash vdir 3) vchg))
              (nr44 (logior #x80 (if (getf inst :length-enabled) #x40 0))))
         (list w7 nr41 nr42 nr44))))))

(defun %encode-pattern-rows (rows rows-per-pattern)
  "Encode pattern row list into a 2*ROWS-PER-PATTERN byte vector."
  (let ((out (make-array (* 2 rows-per-pattern)
                         :element-type '(unsigned-byte 8)
                         :initial-element +audio-row-empty+)))
    (dotimes (r rows-per-pattern out)
      (let* ((row (when (< r (length rows)) (elt rows r)))
             (note-byte +audio-row-empty+)
             (inst 0)
             (vol 0))
        (cond
          ((null row)
           (setf note-byte +audio-row-empty+))
          ((consp row)
           (let ((n (first row))
                 (rest-row (rest row)))
             (let ((idx (%parse-note-index n)))
               (setf note-byte (cond ((integerp idx) idx)
                                     ((eq idx :cut) +audio-row-cut+)
                                     (t +audio-row-empty+))))
             (cond
               ((and rest-row (keywordp (first rest-row)))
                (setf inst (or (getf rest-row :inst) (getf rest-row :instrument) 0)
                      vol  (or (getf rest-row :vol) (getf rest-row :volume) 0)))
               ((and rest-row (integerp (first rest-row)))
                ;; Tuple from .uge parser: (note inst eff-code eff-param)
                (setf inst (first rest-row))
                (let ((ec (or (second rest-row) 0))
                      (ep (or (third rest-row) 0)))
                  ;; Effect 0xC = set volume (0..15)
                  (when (= ec #x0C)
                    (setf vol (logand ep #x0F)))
                  ;; Effect 0xE = note cut if param == 0
                  (when (and (= ec #x0E) (zerop ep) (= note-byte +audio-row-empty+))
                    (setf note-byte +audio-row-cut+)))))))
          (t
           (let ((idx (%parse-note-index row)))
             (setf note-byte (cond ((integerp idx) idx)
                                   ((eq idx :cut) +audio-row-cut+)
                                   (t +audio-row-empty+))))))
        (setf (aref out (* r 2)) note-byte
              (aref out (1+ (* r 2))) (logior (ash (logand vol #x0F) 4)
                                              (logand inst #x0F)))))))

(defun %emit-song-rom-tables (song &key (bank :auto))
  "Emit the unified ROM song header, order tables, instruments, waves, and patterns into *CURRENT-PROGRAM*."
  (when *current-program*
    (let* ((lbl (song-asset-label song))
           (pats (song-asset-patterns song))
           (orders (song-asset-orders song))
           (tpr (max 1 (min 255 (song-asset-ticks-per-row song))))
           (order-len (max 1 (min 255 (reduce #'max (mapcar #'length orders) :initial-value 1))))
           (rows-per-pat (max 1 (min 64 (or (loop for pair in pats
                                                  maximize (length (cdr pair)))
                                            16))))
           (insts (or (song-asset-instruments song) (%default-instruments)))
           (waves (or (song-asset-waves song) (%default-wave-bank)))
           (ord-labels (loop for ch from 0 below 4 collect (format nil "~A_ORD~D" lbl ch)))
           (inst-lbl (format nil "~A_INST" lbl))
           (wave-lbl (format nil "~A_WAVES" lbl))
           (empty-pat-lbl (format nil "~A_PAT_EMPTY" lbl))
           (pat-label-map (make-hash-table :test #'eql)))
      (multiple-value-bind (sec-kind sec-bank) (%asset-section-placement bank)
        (with-section (lbl :kind sec-kind :bank sec-bank
                           :metadata (list :asset :song :title (song-asset-title song)))
          ;; 15-byte song header at <LBL>
          (emit-item (make-chroma-label :name lbl))
          (emit-bytes tpr order-len rows-per-pat)
          (dolist (ol ord-labels) (emit-word ol))
          (emit-word inst-lbl)
          (emit-word wave-lbl)

          ;; Pre-assign labels for all patterns
          (dolist (pair pats)
            (let ((pid (car pair)))
              (setf (gethash pid pat-label-map) (format nil "~A_PAT_~D" lbl pid))))

          ;; 4 order tables (each order-len 16-bit pointers to pattern labels)
          (loop for ch from 0 below 4
                for ol in ord-labels
                for ch-ord = (or (nth ch orders) '(0))
                do (emit-item (make-chroma-label :name ol))
                   (dotimes (oi order-len)
                     (let* ((pid (nth (mod oi (max 1 (length ch-ord))) ch-ord))
                            (plbl (or (gethash pid pat-label-map) empty-pat-lbl)))
                       (emit-word plbl))))

          ;; 45-entry instrument table (180 bytes)
          (emit-item (make-chroma-label :name inst-lbl))
          (let ((inst-bytes (make-array (* 45 4) :element-type '(unsigned-byte 8) :initial-element 0)))
            (dotimes (i 45)
              (let* ((inst (if (< i (length insts))
                               (elt insts i)
                               (elt (%default-instruments) i)))
                     (packed (%encode-instrument-4bytes inst)))
                (loop for b in packed for k from 0
                      do (setf (aref inst-bytes (+ (* i 4) k)) b))))
            (emit-item (make-chroma-bytes :data inst-bytes)))

          ;; 16-entry wavetable bank (256 bytes)
          (emit-item (make-chroma-label :name wave-lbl))
          (let ((wave-bytes (make-array (* 16 16) :element-type '(unsigned-byte 8) :initial-element 0))
                (defaults (%default-wave-bank)))
            (dotimes (w 16)
              (let ((src (if (and waves (< w (length waves)) (elt waves w))
                             (elt waves w)
                             (aref defaults w))))
                (dotimes (b 16)
                  (setf (aref wave-bytes (+ (* w 16) b))
                        (if (< b (length src)) (logand (elt src b) #xFF) 0)))))
            (emit-item (make-chroma-bytes :data wave-bytes)))

          ;; Shared empty pattern fallback
          (emit-item (make-chroma-label :name empty-pat-lbl))
          (emit-item (make-chroma-bytes :data (%encode-pattern-rows nil rows-per-pat)))

          ;; All song patterns
          (dolist (pair pats)
            (let ((plbl (gethash (car pair) pat-label-map)))
              (emit-item (make-chroma-label :name plbl))
              (emit-item (make-chroma-bytes
                          :data (%encode-pattern-rows (cdr pair) rows-per-pat)))))))
      (setf (program-songs *current-program*)
            (append (remove lbl (program-songs *current-program*)
                            :key #'song-asset-name :test #'string-equal)
                    (list song)))))
  song)

;;; ---------------------------------------------------------------------------
;;; 4. Declarative Song Macro (DEF-SONG)
;;; ---------------------------------------------------------------------------

(defun %define-song-asset (name &key (ticks-per-row 6) title artist (bank :rom0)
                                     instruments waves clauses)
  (let* ((lbl (normalize-symbol-name name))
         (ch-rows (make-array 4 :initial-element nil))
         (explicit-pats nil)
         (explicit-orders nil))
    (dolist (cl clauses)
      (when (consp cl)
        (case (first cl)
          (:ch1 (setf (aref ch-rows 0) (append (aref ch-rows 0) (rest cl))))
          (:ch2 (setf (aref ch-rows 1) (append (aref ch-rows 1) (rest cl))))
          (:ch3 (setf (aref ch-rows 2) (append (aref ch-rows 2) (rest cl))))
          (:ch4 (setf (aref ch-rows 3) (append (aref ch-rows 3) (rest cl))))
          (:pattern
           (push (cons (second cl) (cddr cl)) explicit-pats))
          (:orders
           (let ((ords (make-array 4 :initial-element nil)))
             (dolist (oc (rest cl))
               (case (first oc)
                 (:ch1 (setf (aref ords 0) (rest oc)))
                 (:ch2 (setf (aref ords 1) (rest oc)))
                 (:ch3 (setf (aref ords 2) (rest oc)))
                 (:ch4 (setf (aref ords 3) (rest oc)))))
             (setf explicit-orders (coerce ords 'list)))))))
    (multiple-value-bind (pats orders)
        (if explicit-pats
            (values (nreverse explicit-pats)
                    (or explicit-orders '((0) (1) (2) (3))))
            (let* ((max-len (max 1 (loop for ch from 0 below 4 maximize (length (aref ch-rows ch)))))
                   (chunk (min 64 max-len))
                   (num-orders (ceiling max-len chunk))
                   (pat-alist nil)
                   (ord-vecs (make-array 4 :initial-element nil))
                   (next-pid 0))
              (dotimes (oi num-orders)
                (let ((start (* oi chunk)))
                  (dotimes (ch 4)
                    (let* ((src (aref ch-rows ch))
                           (slice (loop for r from 0 below chunk
                                        for idx = (+ start r)
                                        collect (if (< idx (length src)) (nth idx src) nil)))
                           (pid next-pid))
                      (incf next-pid)
                      (push (cons pid slice) pat-alist)
                      (push pid (aref ord-vecs ch))))))
              (values (nreverse pat-alist)
                      (loop for ch from 0 below 4 collect (nreverse (aref ord-vecs ch))))))
      (let ((song (make-instance 'chroma-song-asset
                                 :name lbl
                                 :title (or title lbl)
                                 :artist (or artist "")
                                 :ticks-per-row ticks-per-row
                                 :patterns pats
                                 :orders orders
                                 :instruments (or instruments (%default-instruments))
                                 :waves (or waves (%default-wave-bank))
                                 :label lbl)))
        (%emit-song-rom-tables song :bank bank)))))

(defmacro def-song (name (&key (ticks-per-row 6) title artist (bank :rom0)
                               instruments waves)
                    &body clauses)
  "Declare a 4-channel CHROMA pattern song, emit its ROM tables, and register a
CHROMA-SONG-ASSET on *CURRENT-PROGRAM*."
  `(%define-song-asset ',name
                       :ticks-per-row ,ticks-per-row
                       :title ,title
                       :artist ,artist
                       :bank ,bank
                       :instruments ,instruments
                       :waves ,waves
                       :clauses ',clauses))

;;; ---------------------------------------------------------------------------
;;; 5. Pure-CL hUGETracker / Thor Tracker .uge (v5 & v6) Binary Parser
;;; ---------------------------------------------------------------------------

(defun %uge-u8 (octets pos)
  (when (>= pos (length octets))
    (error 'chroma-error :format-control "Unexpected EOF reading .uge u8 at offset ~D."
                         :format-arguments (list pos)))
  (values (aref octets pos) (1+ pos)))

(defun %uge-u32 (octets pos)
  (when (> (+ pos 4) (length octets))
    (error 'chroma-error :format-control "Unexpected EOF reading .uge u32 at offset ~D."
                         :format-arguments (list pos)))
  (values (logior (aref octets pos)
                  (ash (aref octets (+ pos 1)) 8)
                  (ash (aref octets (+ pos 2)) 16)
                  (ash (aref octets (+ pos 3)) 24))
          (+ pos 4)))

(defun %uge-shortstring (octets pos)
  "Read a 256-byte Pascal shortstring (1-byte length + 255-byte payload)."
  (when (> (+ pos 256) (length octets))
    (error 'chroma-error :format-control "Unexpected EOF reading .uge shortstring at offset ~D."
                         :format-arguments (list pos)))
  (let* ((slen (min 255 (aref octets pos)))
         (str (make-string slen)))
    (dotimes (i slen)
      (setf (char str i) (code-char (aref octets (+ pos 1 i)))))
    (values str (+ pos 256))))

(defun %uge-detect-v5-inst-extra (octets pos)
  "Detect whether a v5 .uge file appends 6-byte noise_macro to instruments."
  (cond
    ((and (<= (+ pos 302 4) (length octets))
          (member (nth-value 0 (%uge-u32 octets (+ pos 302))) '(0 1 2)))
     6)
    (t 0)))

(defun parse-uge-octets (octets &key (name "UGE_SONG"))
  "Parse a binary hUGETracker / Thor Tracker .uge (v5 or v6) byte vector into a CHROMA-SONG-ASSET."
  (let* ((buf (%coerce-octets octets))
         (len (length buf))
         (pos 0))
    (multiple-value-bind (version p1) (%uge-u32 buf pos)
      (setf pos p1)
      (unless (<= 3 version 6)
        (error 'chroma-error
               :format-control "Unsupported .uge format version ~D (expected v5 or v6)."
               :format-arguments (list version)))
      (multiple-value-bind (title p2) (%uge-shortstring buf pos)
        (multiple-value-bind (artist p3) (%uge-shortstring buf p2)
          (multiple-value-bind (comment p4) (%uge-shortstring buf p3)
            (declare (ignore comment))
            (setf pos p4)
            ;; 1. Parse 45 instruments (15 duty, 15 wave, 15 noise)
            (let* ((v5-extra (if (= version 5) (%uge-detect-v5-inst-extra buf pos) 0))
                   (instruments
                     (loop for idx from 0 below 45
                           collect
                           (let ((itype 0) (iname "") (ilen 0) (ilen-en 0)
                                 (ivol 12) (ivdir 1) (ivchg 0)
                                 (ftime 0) (fdir 0) (fshift 0)
                                 (duty 2) (wvol 1) (widx 0) (nstep 0)
                                 (sub-en 0))
                             (multiple-value-setq (itype pos) (%uge-u32 buf pos))
                             (multiple-value-setq (iname pos) (%uge-shortstring buf pos))
                             (multiple-value-setq (ilen pos) (%uge-u32 buf pos))
                             (multiple-value-setq (ilen-en pos) (%uge-u8 buf pos))
                             (multiple-value-setq (ivol pos) (%uge-u8 buf pos))
                             (multiple-value-setq (ivdir pos) (%uge-u32 buf pos))
                             (multiple-value-setq (ivchg pos) (%uge-u8 buf pos))
                             (multiple-value-setq (ftime pos) (%uge-u32 buf pos))
                             (multiple-value-setq (fdir pos) (%uge-u32 buf pos))
                             (multiple-value-setq (fshift pos) (%uge-u32 buf pos))
                             (multiple-value-setq (duty pos) (%uge-u8 buf pos))
                             (multiple-value-setq (wvol pos) (%uge-u32 buf pos))
                             (multiple-value-setq (widx pos) (%uge-u32 buf pos))
                             (multiple-value-setq (nstep pos) (%uge-u32 buf pos))
                             (cond
                               ((>= version 6)
                                (multiple-value-setq (sub-en pos) (%uge-u8 buf pos))
                                ;; 64 subpattern rows * 17 bytes (note u32, unused u32, jump u32, eff u32, param u8)
                                (incf pos (* 64 17)))
                               ((plusp v5-extra)
                                (incf pos v5-extra)))
                             (list :type (case itype
                                           (0 :duty)
                                           (1 :wave)
                                           (2 :noise)
                                           (otherwise (cond ((< idx 15) :duty)
                                                            ((< idx 30) :wave)
                                                            (t :noise))))
                                   :name iname
                                   :length ilen
                                   :length-enabled (not (zerop ilen-en))
                                   :initial-volume ivol
                                   :volume-sweep-dir ivdir
                                   :volume-sweep-change ivchg
                                   :freq-sweep-time ftime
                                   :freq-sweep-dir fdir
                                   :freq-sweep-shift fshift
                                   :duty duty
                                   :wave-output-level wvol
                                   :wave-index widx
                                   :noise-counter-step nstep
                                   :subpattern-enabled (not (zerop sub-en)))))))

              ;; 2. Parse 16 wavetables (16 * 32 uncompressed nibbles -> 16 * 16 packed GBC Wave RAM bytes)
              (when (> (+ pos 512) len)
                (error 'chroma-error :format-control "Unexpected EOF in .uge wavetables."))
              (let ((waves (make-array 16)))
                (dotimes (w 16)
                  (let ((packed (make-array 16 :element-type '(unsigned-byte 8))))
                    (dotimes (b 16)
                      (let ((hi (logand (aref buf (+ pos (* w 32) (* b 2))) #x0F))
                            (lo (logand (aref buf (+ pos (* w 32) (* b 2) 1)) #x0F)))
                        (setf (aref packed b) (logior (ash hi 4) lo))))
                    (setf (aref waves w) packed)))
                (incf pos 512)

                ;; 3. Ticks per row + optional v6 timer fields + pattern count
                (let ((tpr 6) (timer-en 0) (timer-div 0) (pat-count 0))
                  (declare (ignore timer-en timer-div))
                  (multiple-value-setq (tpr pos) (%uge-u32 buf pos))
                  (when (>= version 6)
                    (multiple-value-setq (timer-en pos) (%uge-u8 buf pos))
                    (multiple-value-setq (timer-div pos) (%uge-u32 buf pos)))
                  (multiple-value-setq (pat-count pos) (%uge-u32 buf pos))

                  ;; 4. Parse patterns (each: u32 index + 64 rows; 17B/row in v6, 13B/row in v5)
                  (let ((patterns
                          (loop repeat pat-count
                                collect
                                (let ((pidx 0) (rows nil))
                                  (multiple-value-setq (pidx pos) (%uge-u32 buf pos))
                                  (setf rows
                                        (loop repeat 64
                                              collect
                                              (let ((note 90) (inst 0) (unused 0) (ec 0) (ep 0))
                                                (declare (ignore unused))
                                                (multiple-value-setq (note pos) (%uge-u32 buf pos))
                                                (multiple-value-setq (inst pos) (%uge-u32 buf pos))
                                                (when (>= version 6)
                                                  (multiple-value-setq (unused pos) (%uge-u32 buf pos)))
                                                (multiple-value-setq (ec pos) (%uge-u32 buf pos))
                                                (multiple-value-setq (ep pos) (%uge-u8 buf pos))
                                                (list (if (= note +uge-empty-note+) nil note)
                                                      inst ec ep))))
                                  (cons pidx rows)))))

                    ;; 5. Parse 4 order lists (strip trailing hUGETracker dummy entry when olen > 1)
                    (let ((orders
                            (loop repeat 4
                                  collect
                                  (let ((olen 0))
                                    (multiple-value-setq (olen pos) (%uge-u32 buf pos))
                                    (let ((vals (loop repeat olen
                                                      collect (let ((v 0))
                                                                (multiple-value-setq (v pos) (%uge-u32 buf pos))
                                                                v))))
                                      (if (> olen 1)
                                          (butlast vals)
                                          vals))))))
                      ;; 6. Skip optional 16 trailing routines if present
                      (loop repeat 16
                            while (<= (+ pos 4) len)
                            do (let ((rlen 0))
                                 (multiple-value-setq (rlen pos) (%uge-u32 buf pos))
                                 (incf pos rlen)))
                      (let ((sname (normalize-symbol-name name)))
                        (make-instance 'chroma-song-asset
                                       :name sname
                                       :title (if (plusp (length title)) title sname)
                                       :artist artist
                                       :ticks-per-row (max 1 tpr)
                                       :patterns patterns
                                       :orders orders
                                       :instruments instruments
                                       :waves waves
                                       :label sname)))))))))))))

(defun import-uge-song (name path &key (bank :auto))
  "Read a Thor Tracker / hUGETracker .uge file at PATH, parse it with PARSE-UGE-OCTETS,
emit playable ROM song tables at BANK, and register a CHROMA-SONG-ASSET on *CURRENT-PROGRAM*."
  (let* ((tru (or (probe-file path)
                  (error 'chroma-error
                         :format-control "UGE song file not found: ~A"
                         :format-arguments (list path))))
         (octets (with-open-file (in tru :element-type '(unsigned-byte 8))
                   (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
                     (read-sequence buf in)
                     buf)))
         (song (parse-uge-octets octets :name name)))
    (%emit-song-rom-tables song :bank bank)))

;;; ---------------------------------------------------------------------------
;;; 6. Compact Pure-SM83 4-Channel GBC APU Driver
;;; ---------------------------------------------------------------------------

(defun %emit-audio-tables (bank)
  "Emit the 72-entry 16-bit period table and 72-entry noise table into ROM."
  (defdata ChromaNoteTable (:bank bank)
    (loop for p across +gb-note-periods+
          do (emit-bytes (logand p #xFF) (logand (ash p -8) #xFF))))
  (defdata ChromaNoiseTable (:bank bank)
    (emit-bytes +gb-noise-periods+))
  (defdata ChromaDefaultWave (:bank bank)
    (emit-bytes #x01 #x23 #x45 #x67 #x89 #xAB #xCD #xEF
                #xFE #xDC #xBA #x98 #x76 #x54 #x32 #x10)))

(defun %emit-audio-wram (wram-bank)
  "Allocate 32 bytes of WRAM state for the CHROMA 4-channel APU driver."
  (defwram-var wAudioEnabled     1 :bank wram-bank)
  (defwram-var wAudioSongBank    1 :bank wram-bank)
  (defwram-var wAudioSongPtr     2 :bank wram-bank)
  (defwram-var wAudioTicksPerRow 1 :bank wram-bank)
  (defwram-var wAudioOrderLen    1 :bank wram-bank)
  (defwram-var wAudioRowsPerPat  1 :bank wram-bank)
  (defwram-var wAudioTick        1 :bank wram-bank)
  (defwram-var wAudioRow         1 :bank wram-bank)
  (defwram-var wAudioOrder       1 :bank wram-bank)
  (defwram-var wAudioOrdPtrs     8 :bank wram-bank)
  (defwram-var wAudioInstPtr     2 :bank wram-bank)
  (defwram-var wAudioWavePtr     2 :bank wram-bank)
  (defwram-var wAudioCurWave     1 :bank wram-bank)
  (defwram-var wAudioChInst      4 :bank wram-bank)
  (defwram-var wAudioSfxMask     1 :bank wram-bank)
  (defwram-var wAudioSfxBank     1 :bank wram-bank)
  (defwram-var wAudioSfxChan     1 :bank wram-bank)
  (defwram-var wAudioSfxTimer    1 :bank wram-bank)
  (defwram-var wAudioSfxPtr      2 :bank wram-bank)
  ;; Scratch bytes for per-channel decoding (keeps stack & registers crystal clear)
  (defwram-var wAudioTmpChan     1 :bank wram-bank)
  (defwram-var wAudioTmpNote     1 :bank wram-bank)
  (defwram-var wAudioTmpInstVol  1 :bank wram-bank)
  (defwram-var wAudioTmpI0       1 :bank wram-bank)
  (defwram-var wAudioTmpI1       1 :bank wram-bank)
  (defwram-var wAudioTmpI2       1 :bank wram-bank)
  (defwram-var wAudioTmpI3       1 :bank wram-bank))

(defun emit-audio-driver (&key (bank :rom0) (wram-bank 0))
  "Emit the complete pure-SM83 4-channel GBC APU music & SFX driver:
  - ChromaAudioInit     (turns on NR52/NR51/NR50, initializes wave RAM & driver WRAM)
  - ChromaAudioPlaySong (A = song ROM bank, HL = song header pointer)
  - ChromaAudioPlaySfx  (A = SFX ROM bank, HL = SFX data pointer)
  - ChromaAudioTick     (advances SFX + 4-channel song sequencer once per frame)"
  (unless *current-program*
    (%asm-error "EMIT-AUDIO-DRIVER requires an active *CURRENT-PROGRAM*."))
  (%emit-audio-wram wram-bank)
  (%emit-audio-tables bank)

  ;; Helper: write 5 consecutive APU registers from [HL+] to $FF10 + (A * 5)
  ;; Preserves nothing except returns updated HL pointing after the 5 bytes.
  (defproc ChromaAudioWrite5Regs (:bank bank)
    (ld :b :a)
    (add :a :a)
    (add :a :a)
    (add :a :b)
    (add :a #x10)
    (ld :c :a)
    (ld :b 5)
    (local-label .wr5Loop)
    (ld :a (:hl+))
    (ldh (:c) :a)
    (inc :c)
    (dec :b)
    (jr :nz .wr5Loop)
    (ret))

  ;; Helper: copy 16 bytes from [HL+] into Wave RAM ($FF30..$FF3F) safely
  (defproc ChromaAudioLoadWaveRam (:bank bank)
    (xor-a :a)
    (ldh (:ff00+ +rNR30+) :a)
    (ld :c #x30)
    (ld :b 16)
    (local-label .wvLoop)
    (ld :a (:hl+))
    (ldh (:c) :a)
    (inc :c)
    (dec :b)
    (jr :nz .wvLoop)
    (ld :a #x80)
    (ldh (:ff00+ +rNR30+) :a)
    (ret))

  ;; -------------------------------------------------------------------------
  ;; ChromaAudioInit — enables APU master power, panning, volume, default wave
  ;; -------------------------------------------------------------------------
  (defproc ChromaAudioInit (:bank bank)
    (with-saved-regs (:af :bc :de :hl)
      ;; Enable APU master power first (NR52 bit 7 = 1)
      (ld :a #x80)
      (ldh (:ff00+ +rNR52+) :a)
      ;; Full L/R master volume & all 4 channels routed L+R
      (ld :a #x77)
      (ldh (:ff00+ +rNR50+) :a)
      (ld :a #xFF)
      (ldh (:ff00+ +rNR51+) :a)
      ;; Silence envelopes before playback
      (xor-a :a)
      (ldh (:ff00+ +rNR12+) :a)
      (ldh (:ff00+ +rNR22+) :a)
      (ldh (:ff00+ +rNR32+) :a)
      (ldh (:ff00+ +rNR42+) :a)
      ;; Load default triangle waveform into Wave RAM ($FF30..$FF3F)
      (ld :hl ChromaDefaultWave)
      (call-sub ChromaAudioLoadWaveRam)
      ;; Reset driver WRAM state
      (xor-a :a)
      (ld (:@ wAudioEnabled) :a)
      (ld (:@ wAudioSongBank) :a)
      (ld (:@ wAudioTick) :a)
      (ld (:@ wAudioRow) :a)
      (ld (:@ wAudioOrder) :a)
      (ld (:@ wAudioSfxMask) :a)
      (ld (:@ wAudioSfxBank) :a)
      (ld (:@ wAudioSfxTimer) :a)
      (ld :a #xFF)
      (ld (:@ wAudioCurWave) :a)
      (ld :a 1)
      (ld :hl wAudioChInst)
      (ld (:hl+) :a)
      (ld (:hl+) :a)
      (ld (:hl+) :a)
      (ld (:hl) :a))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; ChromaAudioPlaySong — A = ROM bank (0 = ROM0), HL = song header address
  ;; -------------------------------------------------------------------------
  (defproc ChromaAudioPlaySong (:bank bank)
    (with-saved-regs (:af :bc :de :hl)
      (ld (:@ wAudioSongBank) :a)
      (ld :d :a)
      (ld :a :l)
      (ld (:@ wAudioSongPtr) :a)
      (ld :a :h)
      (ld (:@ (+ wAudioSongPtr 1)) :a)
      ;; Switch MBC5 ROMX bank if non-zero
      (ld :a :d)
      (or-a :a)
      (jr :z .noSwitch)
      (ld (:@ +mbc5-rom-bank-lo+) :a)
      (local-label .noSwitch)
      ;; Read 15-byte song header: tpr, order_len, rows_per_pat, 4x ord ptrs, inst ptr, wave ptr
      (ld :a (:hl+))
      (ld (:@ wAudioTicksPerRow) :a)
      (ld :a (:hl+))
      (ld (:@ wAudioOrderLen) :a)
      (ld :a (:hl+))
      (ld (:@ wAudioRowsPerPat) :a)
      ;; Copy 12 pointer bytes into wAudioOrdPtrs(8) + wAudioInstPtr(2) + wAudioWavePtr(2)
      (ld :de wAudioOrdPtrs)
      (ld :b 8)
      (local-label .copyOrd)
      (ld :a (:hl+))
      (ld (:de) :a)
      (inc :de)
      (dec :b)
      (jr :nz .copyOrd)
      (ld :a (:hl+))
      (ld (:@ wAudioInstPtr) :a)
      (ld :a (:hl+))
      (ld (:@ (+ wAudioInstPtr 1)) :a)
      (ld :a (:hl+))
      (ld (:@ wAudioWavePtr) :a)
      (ld :a (:hl+))
      (ld (:@ (+ wAudioWavePtr 1)) :a)
      ;; Restore bank 1 if we switched
      (ld :a (:@ wAudioSongBank))
      (or-a :a)
      (jr :z .noRestore)
      (ld :a 1)
      (ld (:@ +mbc5-rom-bank-lo+) :a)
      (local-label .noRestore)
      ;; Reset sequencer cursors and start playback
      (xor-a :a)
      (ld (:@ wAudioTick) :a)
      (ld (:@ wAudioRow) :a)
      (ld (:@ wAudioOrder) :a)
      (ld :a #xFF)
      (ld (:@ wAudioCurWave) :a)
      (ld :a 1)
      (ld :hl wAudioChInst)
      (ld (:hl+) :a)
      (ld (:hl+) :a)
      (ld (:hl+) :a)
      (ld (:hl) :a)
      (ld (:@ wAudioEnabled) :a))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; ChromaAudioPlaySfx — A = ROM bank (0 = ROM0), HL = SFX data address
  ;; -------------------------------------------------------------------------
  (defproc ChromaAudioPlaySfx (:bank bank)
    (with-saved-regs (:af :bc :de :hl)
      (ld (:@ wAudioSfxBank) :a)
      (or-a :a)
      (jr :z .sfxNoSw)
      (ld (:@ +mbc5-rom-bank-lo+) :a)
      (local-label .sfxNoSw)
      ;; Byte 0: channel_id (0..3)
      (ld :a (:hl+))
      (and-a #x03)
      (ld (:@ wAudioSfxChan) :a)
      ;; Compute bitmask (1 << ch) into wAudioSfxMask
      (ld :b :a)
      (ld :a 1)
      (inc :b)
      (local-label .maskLoop)
      (dec :b)
      (jr :z .maskDone)
      (add :a :a)
      (jr .maskLoop)
      (local-label .maskDone)
      (ld (:@ wAudioSfxMask) :a)
      ;; Byte 1: first step duration (0 = empty)
      (ld :a (:hl+))
      (or-a :a)
      (jr :nz .sfxStart)
      (xor-a :a)
      (ld (:@ wAudioSfxMask) :a)
      (ld (:@ wAudioSfxTimer) :a)
      (jr .sfxDone)
      (local-label .sfxStart)
      (ld (:@ wAudioSfxTimer) :a)
      (ld :a (:@ wAudioSfxChan))
      (call-sub ChromaAudioWrite5Regs)
      (ld :a :l)
      (ld (:@ wAudioSfxPtr) :a)
      (ld :a :h)
      (ld (:@ (+ wAudioSfxPtr 1)) :a)
      (local-label .sfxDone)
      (ld :a (:@ wAudioSfxBank))
      (or-a :a)
      (jr :z .sfxNoRest)
      (ld :a 1)
      (ld (:@ +mbc5-rom-bank-lo+) :a)
      (local-label .sfxNoRest))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; ChromaAudioTick — call once per VBlank; drives SFX + 4-channel sequencer
  ;; -------------------------------------------------------------------------
  (defproc ChromaAudioTick (:bank bank)
    (with-saved-regs (:af :bc :de :hl)
      ;; === Part 1: Advance active SFX step timer ===
      (ld :a (:@ wAudioSfxTimer))
      (or-a :a)
      (jp :z .songTick)
      (dec :a)
      (ld (:@ wAudioSfxTimer) :a)
      (jp :nz .songTick)
      ;; SFX step expired -> fetch next step (or terminate if duration == 0)
      (ld :a (:@ wAudioSfxBank))
      (or-a :a)
      (jr :z .sfxTickNoSw)
      (ld (:@ +mbc5-rom-bank-lo+) :a)
      (local-label .sfxTickNoSw)
      (ld :a (:@ wAudioSfxPtr))
      (ld :l :a)
      (ld :a (:@ (+ wAudioSfxPtr 1)))
      (ld :h :a)
      (ld :a (:hl+))
      (or-a :a)
      (jr :nz .sfxNextStep)
      ;; End of SFX: release channel lock so song resumes on this channel
      (xor-a :a)
      (ld (:@ wAudioSfxMask) :a)
      (ld (:@ wAudioSfxTimer) :a)
      (jr .sfxTickRest)
      (local-label .sfxNextStep)
      (ld (:@ wAudioSfxTimer) :a)
      (ld :a (:@ wAudioSfxChan))
      (call-sub ChromaAudioWrite5Regs)
      (ld :a :l)
      (ld (:@ wAudioSfxPtr) :a)
      (ld :a :h)
      (ld (:@ (+ wAudioSfxPtr 1)) :a)
      (local-label .sfxTickRest)
      (ld :a (:@ wAudioSfxBank))
      (or-a :a)
      (jr :z .songTick)
      (ld :a 1)
      (ld (:@ +mbc5-rom-bank-lo+) :a)

      ;; === Part 2: Advance active 4-channel song sequencer ===
      (local-label .songTick)
      (ld :a (:@ wAudioEnabled))
      (or-a :a)
      (jp :z .tickExit)
      (ld :a (:@ wAudioTick))
      (or-a :a)
      (jr :z .triggerRow)
      (dec :a)
      (ld (:@ wAudioTick) :a)
      (jp .tickExit)

      (local-label .triggerRow)
      ;; Reload tick countdown = max(0, ticks_per_row - 1)
      (ld :a (:@ wAudioTicksPerRow))
      (or-a :a)
      (jr :z .storeTick)
      (dec :a)
      (local-label .storeTick)
      (ld (:@ wAudioTick) :a)

      ;; Switch to song ROM bank if ROMX
      (ld :a (:@ wAudioSongBank))
      (or-a :a)
      (jr :z .songNoSw)
      (ld (:@ +mbc5-rom-bank-lo+) :a)
      (local-label .songNoSw)

      ;; Process channels 0, 1, 2, 3
      (xor-a :a)
      (ld (:@ wAudioTmpChan) :a)

      (local-label .chLoop)
      ;; Check SFX override lock bit for this channel
      (ld :a (:@ wAudioTmpChan))
      (ld :b :a)
      (ld :a 1)
      (inc :b)
      (local-label .chMaskLoop)
      (dec :b)
      (jr :z .chMaskDone)
      (add :a :a)
      (jr .chMaskLoop)
      (local-label .chMaskDone)
      (ld :b :a)
      (ld :a (:@ wAudioSfxMask))
      (and-a :b)
      (jp :nz .nextChan)

      ;; Fetch order table pointer: HL = wAudioOrdPtrs[ch * 2]
      (ld :a (:@ wAudioTmpChan))
      (add :a :a)
      (ld :e :a)
      (ld :d 0)
      (ld :hl wAudioOrdPtrs)
      (add :hl :de)
      (ld :a (:hl+))
      (ld :h (:hl))
      (ld :l :a)
      ;; Index order table by wAudioOrder * 2 -> HL = pattern pointer
      (ld :a (:@ wAudioOrder))
      (ld :e :a)
      (ld :d 0)
      (add :hl :de)
      (add :hl :de)
      (ld :a (:hl+))
      (ld :h (:hl))
      (ld :l :a)
      ;; Index pattern by wAudioRow * 2 -> note in A, inst_vol in B
      (ld :a (:@ wAudioRow))
      (ld :e :a)
      (ld :d 0)
      (add :hl :de)
      (add :hl :de)
      (ld :a (:hl+))
      (ld (:@ wAudioTmpNote) :a)
      (ld :b (:hl))
      (ld :a :b)
      (ld (:@ wAudioTmpInstVol) :a)

      ;; Empty row ($FF)? Skip!
      (ld :a (:@ wAudioTmpNote))
      (cp-a +audio-row-empty+)
      (jp :z .nextChan)

      ;; Note cut ($FE)? Silence channel volume!
      (cp-a +audio-row-cut+)
      (jp :nz .playNote)
      (ld :a (:@ wAudioTmpChan))
      (ld :b :a)
      (add :a :a)
      (add :a :a)
      (add :a :b)
      (add :a #x12)         ; NR12=$12, NR22=$17, NR32=$1C, NR42=$21!
      (ld :c :a)
      (xor-a :a)
      (ldh (:c) :a)
      (jp .nextChan)

      (local-label .playNote)
      ;; Update active instrument for channel if low nibble of inst_vol != 0
      (ld :a (:@ wAudioTmpInstVol))
      (and-a #x0F)
      (jr :z .keepInst)
      (ld :b :a)
      (ld :a (:@ wAudioTmpChan))
      (ld :e :a)
      (ld :d 0)
      (ld :hl wAudioChInst)
      (add :hl :de)
      (ld (:hl) :b)
      (local-label .keepInst)

      ;; Read current 1-based instrument index (1..15) for this channel
      (ld :a (:@ wAudioTmpChan))
      (ld :e :a)
      (ld :d 0)
      (ld :hl wAudioChInst)
      (add :hl :de)
      (ld :a (:hl))
      (or-a :a)
      (jr :nz .instDec)
      (ld :a 1)
      (local-label .instDec)
      (dec :a)              ; 0..14
      ;; Add group base: CH1/CH2 -> +0, CH3 -> +15, CH4 -> +30
      (ld :b :a)
      (ld :a (:@ wAudioTmpChan))
      (cp-a 2)
      (jr :c .instBaseDone)
      (jr :nz .instNoiseBase)
      (ld :a :b)
      (add :a 15)
      (ld :b :a)
      (jr .instBaseDone)
      (local-label .instNoiseBase)
      (ld :a :b)
      (add :a 30)
      (ld :b :a)
      (local-label .instBaseDone)
      ;; HL = wAudioInstPtr + (B * 4)
      (ld :a (:@ wAudioInstPtr))
      (ld :l :a)
      (ld :a (:@ (+ wAudioInstPtr 1)))
      (ld :h :a)
      (ld :e :b)
      (ld :d 0)
      (add :hl :de)
      (add :hl :de)
      (add :hl :de)
      (add :hl :de)
      (ld :a (:hl+))
      (ld (:@ wAudioTmpI0) :a)
      (ld :a (:hl+))
      (ld (:@ wAudioTmpI1) :a)
      (ld :a (:hl+))
      (ld (:@ wAudioTmpI2) :a)
      (ld :a (:hl))
      (ld (:@ wAudioTmpI3) :a)

      ;; Apply volume override (high nibble of wAudioTmpInstVol) on CH1/CH2/CH4
      (ld :a (:@ wAudioTmpInstVol))
      (and-a #xF0)
      (jr :z .noVolOverride)
      (ld :b :a)
      (ld :a (:@ wAudioTmpChan))
      (cp-a 2)
      (jr :z .noVolOverride)
      (ld :a (:@ wAudioTmpI2))
      (and-a #x0F)
      (or-a :b)
      (ld (:@ wAudioTmpI2) :a)
      (local-label .noVolOverride)

      ;; Dispatch by channel 0/1/2/3
      (ld :a (:@ wAudioTmpChan))
      (cp-a 1)
      (jp :z .doCh2)
      (cp-a 2)
      (jp :z .doCh3)
      (cp-a 3)
      (jp :z .doCh4)

      ;; --- CH1 (Pulse 1) ---
      (ld :a (:@ wAudioTmpNote))
      (ld :e :a)
      (ld :d 0)
      (ld :hl ChromaNoteTable)
      (add :hl :de)
      (add :hl :de)
      (ld :e (:hl))
      (inc :hl)
      (ld :d (:hl))         ; E = period lo, D = period hi
      (ld :a (:@ wAudioTmpI0))
      (ldh (:ff00+ +rNR10+) :a)
      (ld :a (:@ wAudioTmpI1))
      (ldh (:ff00+ +rNR11+) :a)
      (ld :a (:@ wAudioTmpI2))
      (ldh (:ff00+ +rNR12+) :a)
      (ld :a :e)
      (ldh (:ff00+ +rNR13+) :a)
      (ld :a (:@ wAudioTmpI3))
      (or-a :d)
      (or-a #x80)
      (ldh (:ff00+ +rNR14+) :a)
      (jp .nextChan)

      ;; --- CH2 (Pulse 2) ---
      (local-label .doCh2)
      (ld :a (:@ wAudioTmpNote))
      (ld :e :a)
      (ld :d 0)
      (ld :hl ChromaNoteTable)
      (add :hl :de)
      (add :hl :de)
      (ld :e (:hl))
      (inc :hl)
      (ld :d (:hl))
      (ld :a (:@ wAudioTmpI1))
      (ldh (:ff00+ +rNR21+) :a)
      (ld :a (:@ wAudioTmpI2))
      (ldh (:ff00+ +rNR22+) :a)
      (ld :a :e)
      (ldh (:ff00+ +rNR23+) :a)
      (ld :a (:@ wAudioTmpI3))
      (or-a :d)
      (or-a #x80)
      (ldh (:ff00+ +rNR24+) :a)
      (jp .nextChan)

      ;; --- CH3 (Wave) ---
      (local-label .doCh3)
      (ld :a (:@ wAudioTmpI0))
      (ld :b :a)
      (ld :a (:@ wAudioCurWave))
      (cp-a :b)
      (jr :z .waveReady)
      (ld :a :b)
      (ld (:@ wAudioCurWave) :a)
      ;; HL = wAudioWavePtr + (wave_idx * 16)
      (swap :a)
      (and-a #xF0)
      (ld :e :a)
      (ld :d 0)
      (ld :a (:@ wAudioWavePtr))
      (ld :l :a)
      (ld :a (:@ (+ wAudioWavePtr 1)))
      (ld :h :a)
      (add :hl :de)
      (call-sub ChromaAudioLoadWaveRam)
      (local-label .waveReady)
      (ld :a #x80)
      (ldh (:ff00+ +rNR30+) :a)
      (ld :a (:@ wAudioTmpNote))
      (ld :e :a)
      (ld :d 0)
      (ld :hl ChromaNoteTable)
      (add :hl :de)
      (add :hl :de)
      (ld :e (:hl))
      (inc :hl)
      (ld :d (:hl))
      (ld :a (:@ wAudioTmpI1))
      (ldh (:ff00+ +rNR31+) :a)
      (ld :a (:@ wAudioTmpI2))
      (ldh (:ff00+ +rNR32+) :a)
      (ld :a :e)
      (ldh (:ff00+ +rNR33+) :a)
      (ld :a (:@ wAudioTmpI3))
      (or-a :d)
      (or-a #x80)
      (ldh (:ff00+ +rNR34+) :a)
      (jp .nextChan)

      ;; --- CH4 (Noise) ---
      (local-label .doCh4)
      (ld :a (:@ wAudioTmpNote))
      (ld :e :a)
      (ld :d 0)
      (ld :hl ChromaNoiseTable)
      (add :hl :de)
      (ld :b (:hl))
      (ld :a (:@ wAudioTmpI0))
      (or-a :b)
      (ld :d :a)            ; D = NR43 polynomial byte
      (ld :a (:@ wAudioTmpI1))
      (ldh (:ff00+ +rNR41+) :a)
      (ld :a (:@ wAudioTmpI2))
      (ldh (:ff00+ +rNR42+) :a)
      (ld :a :d)
      (ldh (:ff00+ +rNR43+) :a)
      (ld :a (:@ wAudioTmpI3))
      (or-a #x80)
      (ldh (:ff00+ +rNR44+) :a)

      ;; Next channel
      (local-label .nextChan)
      (ld :a (:@ wAudioTmpChan))
      (inc :a)
      (ld (:@ wAudioTmpChan) :a)
      (cp-a 4)
      (jp :c .chLoop)

      ;; Advance row & order cursors with seamless wrap-around
      (ld :a (:@ wAudioRow))
      (inc :a)
      (ld :b :a)
      (ld :a (:@ wAudioRowsPerPat))
      (cp-a :b)
      (jr :z .wrapRow)
      (jr :c .wrapRow)
      (ld :a :b)
      (ld (:@ wAudioRow) :a)
      (jr .songRestore)
      (local-label .wrapRow)
      (xor-a :a)
      (ld (:@ wAudioRow) :a)
      (ld :a (:@ wAudioOrder))
      (inc :a)
      (ld :b :a)
      (ld :a (:@ wAudioOrderLen))
      (cp-a :b)
      (jr :z .wrapOrder)
      (jr :c .wrapOrder)
      (ld :a :b)
      (ld (:@ wAudioOrder) :a)
      (jr .songRestore)
      (local-label .wrapOrder)
      (xor-a :a)
      (ld (:@ wAudioOrder) :a)

      ;; Restore MBC5 bank 1 if song lived in ROMX
      (local-label .songRestore)
      (ld :a (:@ wAudioSongBank))
      (or-a :a)
      (jr :z .tickExit)
      (ld :a 1)
      (ld (:@ +mbc5-rom-bank-lo+) :a)

      (local-label .tickExit))
    (ret))
  t)

;;; -------------------------------------------------------------------------
;;; 7. Convenience Code Emitters (Play SFX, Play Song, Audio Tick)
;;; -------------------------------------------------------------------------

(defun %resolve-sfx-label (sfx-name)
  (let* ((key (normalize-symbol-name sfx-name))
         (asset (and *current-program*
                     (find key (program-sfx *current-program*)
                           :key #'sfx-asset-name :test #'string-equal))))
    (if asset (sfx-asset-label asset) key)))

(defun %resolve-song-label (song-name)
  (let* ((key (normalize-symbol-name song-name))
         (asset (and *current-program*
                     (find key (program-songs *current-program*)
                           :key #'song-asset-name :test #'string-equal))))
    (if asset (song-asset-label asset) key)))

(defun emit-play-sfx (sfx-name)
  "Emit SM83 code to trigger SFX-NAME via ChromaAudioPlaySfx. Preserves BC and DE (uses A, HL)."
  (let ((lbl (%resolve-sfx-label sfx-name)))
    (emit-asm :ld :a (list 'bank lbl))
    (emit-asm :ld :hl lbl)
    (emit-asm :call "ChromaAudioPlaySfx")))

(defun emit-play-song (song-name)
  "Emit SM83 code to start SONG-NAME via ChromaAudioPlaySong. Preserves BC and DE (uses A, HL)."
  (let ((lbl (%resolve-song-label song-name)))
    (emit-asm :ld :a (list 'bank lbl))
    (emit-asm :ld :hl lbl)
    (emit-asm :call "ChromaAudioPlaySong")))

(defun emit-audio-tick ()
  "Emit SM83 code calling ChromaAudioTick (call once per VBlank)."
  (emit-asm :call "ChromaAudioTick"))
