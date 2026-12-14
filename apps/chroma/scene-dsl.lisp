;;;; CHROMA Phase 3 — Layer 3 Declarative Scene & Dialog DSL + Pure-Lisp
;;;; 2-Room CGB Mini-Adventure ("CHROMA Quest").
;;;;
;;;; Compiles declarative rooms (DEFSCENE: 20x18 tilemap, '#' collision map,
;;;; actors, exit triggers, dialog triggers) and dialogs (DEFDIALOG) cleanly
;;;; down to Layer 2 GOAL structs/expressions and Layer 1 SM83 assembly with
;;;; zero external tools.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Default Tile & Collision Encoding Helpers
;;; ---------------------------------------------------------------------------

(defparameter *default-scene-tile-legend*
  '((#\. . 0)   ; floor / grass
    (#\  . 0)   ; space -> floor
    (#\# . 3)   ; solid brick wall / tree border
    (#\+ . 4)   ; cobblestone path / doorway
    (#\~ . 5)   ; flower / water / accent
    (#\T . 6)   ; pillar / tree trunk
    (#\E . 4)   ; exit doorway path
    (#\> . 4)   ; east exit path
    (#\< . 4))  ; west exit path
  "Default ASCII-to-tile-index mapping used by DEFSCENE :TILES row strings.")

(defun %scene-char->tile (ch legend)
  (let ((pair (or (assoc ch legend :test #'char=)
                  (assoc ch *default-scene-tile-legend* :test #'char=))))
    (cond
      (pair (cdr pair))
      ((and (char>= ch #\0) (char<= ch #\9))
       (- (char-code ch) (char-code #\0)))
      (t 0))))

(defun %parse-scene-tiles (spec width height legend)
  "Convert a :TILES clause (list of row strings or flat integer sequence) into a
(SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)) of length WIDTH * HEIGHT."
  (let* ((total (* width height))
         (out (make-array total :element-type '(unsigned-byte 8) :initial-element 0)))
    (cond
      ((and (vectorp spec) (not (stringp spec)) (= (length spec) total)
            (every #'integerp spec))
       (dotimes (i total out)
         (setf (aref out i) (logand (aref spec i) #xFF))))
      ((and (listp spec) (= (length spec) total) (every #'integerp spec))
       (loop for v in spec for i from 0
             do (setf (aref out i) (logand v #xFF)))
       out)
      (t
       (let ((rows (if (and (consp spec) (consp (first spec)) (stringp (caar spec)))
                       (first spec)
                       spec)))
         (unless (and (listp rows) (= (length rows) height) (every #'stringp rows))
           (error 'chroma-error
                  :format-control "DEFSCENE :TILES expects ~D row strings of length ~D (or ~D ints), got ~S."
                  :format-arguments (list height width total spec)))
         (loop for row in rows for y from 0 do
           (unless (>= (length row) width)
             (error 'chroma-error
                    :format-control "DEFSCENE :TILES row ~D has length ~D (expected ~D): ~S."
                    :format-arguments (list y (length row) width row)))
           (dotimes (x width)
             (setf (aref out (+ (* y width) x))
                   (logand (%scene-char->tile (char row x) legend) #xFF))))
         out)))))

(defun %parse-scene-collision (spec tiles width height)
  "Convert a :COLLISION clause (list of row strings with '#' solid, '.' walkable,
or flat integer sequence) into a WIDTH * HEIGHT collision byte array (0 or 1).
When SPEC is NIL, derives collision from TILES (tiles 3 and 6 are solid)."
  (let* ((total (* width height))
         (out (make-array total :element-type '(unsigned-byte 8) :initial-element 0)))
    (cond
      ((null spec)
       (dotimes (i total out)
         (let ((tid (aref tiles i)))
           (setf (aref out i) (if (or (= tid 3) (= tid 6)) 1 0)))))
      ((and (vectorp spec) (not (stringp spec)) (= (length spec) total)
            (every #'integerp spec))
       (dotimes (i total out)
         (setf (aref out i) (if (zerop (aref spec i)) 0 1))))
      ((and (listp spec) (= (length spec) total) (every #'integerp spec))
       (loop for v in spec for i from 0
             do (setf (aref out i) (if (zerop v) 0 1)))
       out)
      (t
       (let ((rows (if (and (consp spec) (consp (first spec)) (stringp (caar spec)))
                       (first spec)
                       spec)))
         (unless (and (listp rows) (= (length rows) height) (every #'stringp rows))
           (error 'chroma-error
                  :format-control "DEFSCENE :COLLISION expects ~D row strings of length ~D, got ~S."
                  :format-arguments (list height width spec)))
         (loop for row in rows for y from 0 do
           (unless (>= (length row) width)
             (error 'chroma-error
                    :format-control "DEFSCENE :COLLISION row ~D has length ~D (expected ~D)."
                    :format-arguments (list y (length row) width)))
           (dotimes (x width)
             (let ((ch (char row x)))
               (setf (aref out (+ (* y width) x))
                     (if (member ch '(#\# #\1 #\X #\x)) 1 0)))))
         out)))))

;;; ---------------------------------------------------------------------------
;;; 2. Dialog & Scene Declarative Forms (DEFDIALOG & DEFSCENE)
;;; ---------------------------------------------------------------------------

(defun %define-dialog (name lines &key (bank :auto))
  (let* ((lbl (normalize-symbol-name name))
         (text (format nil "~{~A~^~%~}"
                       (mapcar (lambda (s) (string-upcase (princ-to-string s))) lines)))
         (len (length text))
         (octets (make-array (1+ len) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i len)
      (setf (aref octets i) (logand (char-code (char text i)) #x7F)))
    (setf (aref octets len) 0)
    (when *current-program*
      (multiple-value-bind (sec-kind sec-bank) (%asset-section-placement bank)
        (with-section (lbl :kind sec-kind :bank sec-bank
                           :metadata (list :asset :dialog :lines lines :text text))
          (emit-item (make-chroma-label :name lbl))
          (emit-item (make-chroma-bytes :data octets)))))
    (list :name lbl :lines lines :bytes octets)))

(defmacro defdialog (name &rest lines)
  "Define a 0-terminated uppercase ASCII/tilemap dialog string emitted into ROMX."
  (let ((clean-name (if (and (consp name) (eq (car name) 'quote)) (second name) name)))
    `(%define-dialog ',clean-name (list ,@lines))))

(defun %define-scene (name &key (width 20) (height 18) (bank :auto) (bg-palette 0)
                                tile-legend clauses)
  (let* ((sname (normalize-symbol-name name))
         (tiles-lbl (format nil "SCENE_~A_TILES" sname))
         (coll-lbl  (format nil "SCENE_~A_COLL"  sname))
         (tiles-spec nil)
         (coll-spec nil)
         (actors nil)
         (triggers nil)
         (exits nil)
         (dialogs nil))
    (dolist (clause clauses)
      (unless (and (consp clause) (keywordp (car clause)))
        (error 'chroma-error
               :format-control "Invalid DEFSCENE clause in ~A: ~S"
               :format-arguments (list sname clause)))
      (case (car clause)
        (:tiles
         (setf tiles-spec (if (= (length (cdr clause)) 1) (second clause) (cdr clause))))
        (:collision
         (setf coll-spec (if (= (length (cdr clause)) 1) (second clause) (cdr clause))))
        (:actor
         (let* ((aname (normalize-symbol-name (second clause)))
                (plist (cddr clause))
                (dlg (getf plist :dialog)))
           (when dlg
             (pushnew (normalize-symbol-name dlg) dialogs :test #'string-equal))
           (push (list :name aname
                       :x (or (getf plist :x) 64)
                       :y (or (getf plist :y) 64)
                       :tile (or (getf plist :tile) 2)
                       :palette (or (getf plist :palette) 1)
                       :dialog (and dlg (normalize-symbol-name dlg))
                       :behavior (or (getf plist :behavior) :idle))
                 actors)))
        (:trigger
         (let* ((plist (cdr clause))
                (tx (or (getf plist :x) 0))
                (ty (or (getf plist :y) 0))
                (exit-target (getf plist :exit))
                (dlg (getf plist :dialog)))
           (cond
             (exit-target
              (let ((ex (list :kind :exit
                              :x tx :y ty
                              :exit (normalize-symbol-name exit-target)
                              :spawn-x (or (getf plist :spawn-x) 40)
                              :spawn-y (or (getf plist :spawn-y) 64))))
                (push ex exits)
                (push ex triggers)))
             (dlg
              (let ((dname (normalize-symbol-name dlg)))
                (pushnew dname dialogs :test #'string-equal)
                (push (list :kind :dialog :x tx :y ty :dialog dname) triggers)))
             (t
              (push (list :kind :custom :x tx :y ty :data plist) triggers)))))
        (otherwise
         (error 'chroma-error
                :format-control "Unknown DEFSCENE clause ~S in scene ~A."
                :format-arguments (list (car clause) sname)))))
    (let* ((tiles-arr (if tiles-spec
                          (%parse-scene-tiles tiles-spec width height tile-legend)
                          (make-array (* width height) :element-type '(unsigned-byte 8)
                                                       :initial-element 0)))
           (coll-arr (%parse-scene-collision coll-spec tiles-arr width height))
           (scene (make-instance 'chroma-scene-asset
                                 :name sname
                                 :width width
                                 :height height
                                 :tiles tiles-arr
                                 :collision coll-arr
                                 :actors (nreverse actors)
                                 :triggers (nreverse triggers)
                                 :dialogs (nreverse dialogs)
                                 :exits (nreverse exits)
                                 :label tiles-lbl
                                 :collision-label coll-lbl)))
      (when *current-program*
        (multiple-value-bind (sec-kind sec-bank) (%asset-section-placement bank)
          (with-section (tiles-lbl :kind sec-kind :bank sec-bank
                                   :metadata (list :asset :scene :scene-name sname
                                                   :bg-palette (logand bg-palette 7)))
            (emit-item (make-chroma-label :name tiles-lbl))
            (emit-item (make-chroma-bytes :data tiles-arr))
            (emit-item (make-chroma-label :name coll-lbl))
            (emit-item (make-chroma-bytes :data coll-arr))))
        (setf (program-scenes *current-program*)
              (append (remove sname (program-scenes *current-program*)
                              :key #'scene-name :test #'string-equal)
                      (list scene))))
      scene)))

(defmacro defscene (name (&key (width 20) (height 18) (bank :auto) (bg-palette 0) tile-legend)
                    &body clauses)
  "Define a declarative Layer 3 Game Boy Color room scene (tilemap, '#' collision,
actors, exit triggers, and dialog triggers), registering a CHROMA-SCENE-ASSET in
(PROGRAM-SCENES *CURRENT-PROGRAM*) and emitting ROMX tilemap/collision data."
  (let ((clean-name (if (and (consp name) (eq (car name) 'quote)) (second name) name)))
    `(%define-scene ',clean-name
                    :width ,width
                    :height ,height
                    :bank ,bank
                    :bg-palette ,bg-palette
                    :tile-legend ,tile-legend
                    :clauses ',clauses)))

;;; ---------------------------------------------------------------------------
;;; 3. Layer 3 -> Layer 2 GOAL / Layer 1 SM83 Scene Runtime Compiler
;;; ---------------------------------------------------------------------------

(defun %scene-index (program scene-name)
  (let* ((target (normalize-symbol-name scene-name))
         (idx (position target (program-scenes program)
                        :key #'scene-name :test #'string-equal)))
    (unless idx
      (error 'chroma-error
             :format-control "Unknown scene ~S referenced in program ~A."
             :format-arguments (list scene-name (program-name program))))
    idx))

(defun %scene-dialog-id-table (program)
  "Assign 1-based integer dialog IDs to every dialog referenced in PROGRAM."
  (let ((names nil))
    (dolist (sec (program-sections program))
      (let ((meta (section-metadata sec)))
        (when (and (listp meta) (eq (getf meta :asset) :dialog))
          (pushnew (section-name sec) names :test #'string-equal))))
    (dolist (sc (program-scenes program))
      (dolist (d (scene-dialogs sc))
        (pushnew d names :test #'string-equal)))
    (setf names (nreverse names))
    (loop for d in names for id from 1 collect (cons d id))))

(defun %dialog-id-for (dlg-name dlg-table)
  (if (null dlg-name)
      0
      (or (cdr (assoc (normalize-symbol-name dlg-name) dlg-table :test #'string-equal))
          0)))

(defun %scene-bg-palette (program scene)
  (let ((sec (find (scene-label scene) (program-sections program)
                   :key #'section-name :test #'string=)))
    (or (and sec (listp (section-metadata sec)) (getf (section-metadata sec) :bg-palette))
        0)))

(defun %emit-scene-metadata-tables (program)
  "Emit ROM0 descriptor tables (SceneTable + per-scene actors/exits/triggers)."
  (let ((scenes (program-scenes program))
        (dlg-table (%scene-dialog-id-table program)))
    (with-section ("CHROMA_SCENE_TABLES" :kind :rom0)
      ;; 1. Master SceneTable: 16 bytes per scene
      (emit-label "ChromaSceneTable")
      (dolist (sc scenes)
        (let* ((sname (scene-name sc))
               (tiles-lbl (scene-label sc))
               (coll-lbl (scene-collision-label sc))
               (actors-lbl (format nil "SCENE_~A_ACTORS" sname))
               (exits-lbl (format nil "SCENE_~A_EXITS" sname))
               (trigs-lbl (format nil "SCENE_~A_TRIGGERS" sname))
               (bg-pal (%scene-bg-palette program sc)))
          (emit-word (list 'bank tiles-lbl))
          (emit-word tiles-lbl)
          (emit-word coll-lbl)
          (emit-word actors-lbl)
          (emit-word exits-lbl)
          (emit-word trigs-lbl)
          (emit-bytes (vector (logand bg-pal 7) 0 0 0))))
      ;; 2. Per-scene actor, exit, and dialog trigger tables
      (dolist (sc scenes)
        (let* ((sname (scene-name sc))
               (actors (subseq (scene-actors sc) 0 (min 8 (length (scene-actors sc)))))
               (exits  (subseq (scene-exits sc)  0 (min 8 (length (scene-exits sc)))))
               (dtrigs (let ((all (remove-if-not (lambda (tr) (eq (getf tr :kind) :dialog))
                                                 (scene-triggers sc))))
                         (subseq all 0 (min 8 (length all))))))
          ;; Actors: count + N * (x, y, tile, palette, dialog-id, flags)
          (emit-label (format nil "SCENE_~A_ACTORS" sname))
          (emit-bytes (vector (length actors)))
          (dolist (a actors)
            (emit-bytes (vector (logand (getf a :x) #xFF)
                                (logand (getf a :y) #xFF)
                                (logand (getf a :tile) #xFF)
                                (logand (getf a :palette) #x07)
                                (logand (%dialog-id-for (getf a :dialog) dlg-table) #xFF)
                                0)))
          ;; Exits: count + M * (tx, ty, target-scene-id, spawn-x, spawn-y)
          (emit-label (format nil "SCENE_~A_EXITS" sname))
          (emit-bytes (vector (length exits)))
          (dolist (ex exits)
            (let ((tid (%scene-index program (getf ex :exit))))
              (emit-bytes (vector (logand (getf ex :x) #xFF)
                                  (logand (getf ex :y) #xFF)
                                  (logand tid #xFF)
                                  (logand (getf ex :spawn-x) #xFF)
                                  (logand (getf ex :spawn-y) #xFF)))))
          ;; Dialog triggers: count + K * (tx, ty, dialog-id)
          (emit-label (format nil "SCENE_~A_TRIGGERS" sname))
          (emit-bytes (vector (length dtrigs)))
          (dolist (tr dtrigs)
            (emit-bytes (vector (logand (getf tr :x) #xFF)
                                (logand (getf tr :y) #xFF)
                                (logand (%dialog-id-for (getf tr :dialog) dlg-table) #xFF)))))))))

(defun %field-lbl (struct-sym field-sym)
  (field-label (find-field-schema (find-struct-schema struct-sym) field-sym)))

(defun emit-scene-runtime (&key (bank :rom0) (hero-init-x 40) (hero-init-y 64)
                                (hero-tile 1) (hero-palette 0)
                                dialog-sfx exit-sfx)
  "Emit the Layer 3 Scene Runtime into *CURRENT-PROGRAM*:
  - Typed WRAM structs SCENE-STATE and HERO (inspectable via CHROMA-READ-STRUCT)
  - WRAM0 active collision/actor/exit/trigger caches (bank-safe at runtime)
  - ROM0 SceneTable + per-scene actor/exit/trigger descriptors
  - ChromaLoadScene (A = scene ID), ChromaCheckPixelSolid (B=px, C=py -> A=0/1),
    ChromaSceneSyncOam, and ChromaSceneTick (movement, collision, exits, dialog).
  Optional DIALOG-SFX and EXIT-SFX name CHROMA SFX assets to trigger on dialog
  open and room exit transitions."
  (unless *current-program*
    (error 'chroma-error :format-control "EMIT-SCENE-RUNTIME requires an active *CURRENT-PROGRAM*."))
  (let* ((prog *current-program*)
         (n-scenes (length (program-scenes prog))))
    ;; 1. Typed WRAM structs (Layer 2 GOAL) + WRAM0 caches + HRAM temps
    (unless (find-struct-schema 'scene-state prog)
      (%define-wram-struct 'scene-state :bank 0
        :field-specs
        (list (list 'current-room        :u8 :init 0)
              (list 'room-count          :u8 :init (max 1 n-scenes))
              (list 'dialog-active       :u8 :init 0)
              (list 'dialog-id           :u8 :init 0)
              (list 'actor-count         :u8 :init 0)
              (list 'exit-count          :u8 :init 0)
              (list 'trigger-count       :u8 :init 0)
              (list 'transition-cooldown :u8 :init 0)
              (list 'frame               :u8 :init 0)
              (list 'joypad              :u8 :init 0)
              (list 'prev-joypad         :u8 :init 0)
              (list 'vblank-flag         :u8 :init 0))))
    (unless (find-struct-schema 'hero prog)
      (%define-wram-struct 'hero :bank 0
        :field-specs
        (list (list 'x       :u8 :init hero-init-x)
              (list 'y       :u8 :init hero-init-y)
              (list 'facing  '(:enum :down :up :left :right) :init :right)
              (list 'tile    :u8 :init hero-tile)
              (list 'palette :u8 :init hero-palette))))

    (with-section ("WRAM_SCENE_BUFFERS" :kind :wram0)
      (emit-label "wSceneCollBuf")     (emit-space 360 0)
      (emit-label "wSceneActorsBuf")   (emit-space 48 0)
      (emit-label "wSceneExitsBuf")    (emit-space 40 0)
      (emit-label "wSceneTriggersBuf") (emit-space 24 0))

    (with-section ("HRAM_SCENE_SCRATCH" :kind :hram)
      (emit-label "hSceneBank")       (emit-space 1 0)
      (emit-label "hSceneBgPal")      (emit-space 1 0)
      (emit-label "hSceneLcdWasOn")   (emit-space 1 0)
      (emit-label "hScenePtrLo")      (emit-space 1 0)
      (emit-label "hScenePtrHi")      (emit-space 1 0)
      (emit-label "hSceneCollLo")     (emit-space 1 0)
      (emit-label "hSceneCollHi")     (emit-space 1 0)
      (emit-label "hSceneActorsLo")   (emit-space 1 0)
      (emit-label "hSceneActorsHi")   (emit-space 1 0)
      (emit-label "hSceneExitsLo")    (emit-space 1 0)
      (emit-label "hSceneExitsHi")    (emit-space 1 0)
      (emit-label "hSceneTrigsLo")    (emit-space 1 0)
      (emit-label "hSceneTrigsHi")    (emit-space 1 0)
      (emit-label "hScenePressed")    (emit-space 1 0)
      (emit-label "hSceneCand")       (emit-space 1 0)
      (emit-label "hSceneHeroTx")     (emit-space 1 0)
      (emit-label "hSceneHeroTy")     (emit-space 1 0))

    ;; 2. Emit ROM0 SceneTable & per-scene actor/exit/trigger tables
    (%emit-scene-metadata-tables prog)

    ;; 3. Emit Runtime Procedures in ROM0 (bank-safe across ROMX switches!)
    (let ((sec-kind (if (or (eq bank :rom0) (eql bank 0)) :rom0 :romx))
          (sec-bank (if (integerp bank) bank (when (eq bank :auto) :auto)))
          (lbl-room    (%field-lbl 'scene-state 'current-room))
          (lbl-dlg-act (%field-lbl 'scene-state 'dialog-active))
          (lbl-dlg-id  (%field-lbl 'scene-state 'dialog-id))
          (lbl-acount  (%field-lbl 'scene-state 'actor-count))
          (lbl-ecount  (%field-lbl 'scene-state 'exit-count))
          (lbl-tcount  (%field-lbl 'scene-state 'trigger-count))
          (lbl-cool    (%field-lbl 'scene-state 'transition-cooldown))
          (lbl-joy     (%field-lbl 'scene-state 'joypad))
          (lbl-pjoy    (%field-lbl 'scene-state 'prev-joypad))
          (lbl-hx      (%field-lbl 'hero 'x))
          (lbl-hy      (%field-lbl 'hero 'y))
          (lbl-hface   (%field-lbl 'hero 'facing))
          (lbl-htile   (%field-lbl 'hero 'tile))
          (lbl-hpal    (%field-lbl 'hero 'palette)))

      ;; --- 3A. ChromaCheckPixelSolid (B=px, C=py -> A=0 walkable, 1 solid; preserves BC) ---
      (with-section ("ChromaCheckPixelSolid" :kind sec-kind :bank sec-bank)
        (emit-label "ChromaCheckPixelSolid")
        (emit-asm :push :bc)
        ;; ty = py >> 3
        (emit-asm :ld :a :c)
        (emit-asm :srl :a)
        (emit-asm :srl :a)
        (emit-asm :srl :a)
        (emit-asm :cp 18)
        (emit-asm :jr :nc ".solid")
        ;; hl = ty * 20 = ty*16 + ty*4
        (emit-asm :ld :l :a)
        (emit-asm :ld :h 0)
        (emit-asm :add :hl :hl)
        (emit-asm :add :hl :hl)
        (emit-asm :ld :d :h)
        (emit-asm :ld :e :l)
        (emit-asm :add :hl :hl)
        (emit-asm :add :hl :hl)
        (emit-asm :add :hl :de)
        ;; tx = px >> 3
        (emit-asm :ld :a :b)
        (emit-asm :srl :a)
        (emit-asm :srl :a)
        (emit-asm :srl :a)
        (emit-asm :cp 20)
        (emit-asm :jr :nc ".solid")
        (emit-asm :ld :e :a)
        (emit-asm :ld :d 0)
        (emit-asm :add :hl :de)
        (emit-asm :ld :de "wSceneCollBuf")
        (emit-asm :add :hl :de)
        (emit-asm :ld :a '(:hl))
        (emit-asm :pop :bc)
        (emit-asm :ret)
        (emit-local-label ".solid")
        (emit-asm :ld :a 1)
        (emit-asm :pop :bc)
        (emit-asm :ret))

      ;; --- 3B. ChromaLoadScene (A = scene index 0..N-1) ---
      (with-section ("ChromaLoadScene" :kind sec-kind :bank sec-bank)
        (emit-label "ChromaLoadScene")
        (emit-asm :ld (list :@ lbl-room) :a)
        ;; Clear dialog, set transition cooldown = 8
        (emit-asm :push :af)
        (emit-asm :xor :a)
        (emit-asm :ld (list :@ lbl-dlg-act) :a)
        (emit-asm :ld (list :@ lbl-dlg-id) :a)
        (emit-asm :ld :a 8)
        (emit-asm :ld (list :@ lbl-cool) :a)
        (emit-asm :pop :af)

        ;; HL = ChromaSceneTable + A * 16
        (emit-asm :ld :l :a)
        (emit-asm :ld :h 0)
        (emit-asm :add :hl :hl)
        (emit-asm :add :hl :hl)
        (emit-asm :add :hl :hl)
        (emit-asm :add :hl :hl)
        (emit-asm :ld :de "ChromaSceneTable")
        (emit-asm :add :hl :de)

        ;; Unpack 16-byte SceneTable entry into HRAM scratch
        (emit-asm :ld :a '(:hl+))             ; +0: bank
        (emit-asm :ldh '(:ff00+ "hSceneBank") :a)
        (emit-asm :inc :hl)                   ; +1: skip bank hi
        (emit-asm :ld :a '(:hl+))             ; +2: tiles lo
        (emit-asm :ldh '(:ff00+ "hScenePtrLo") :a)
        (emit-asm :ld :a '(:hl+))             ; +3: tiles hi
        (emit-asm :ldh '(:ff00+ "hScenePtrHi") :a)
        (emit-asm :ld :a '(:hl+))             ; +4: coll lo
        (emit-asm :ldh '(:ff00+ "hSceneCollLo") :a)
        (emit-asm :ld :a '(:hl+))             ; +5: coll hi
        (emit-asm :ldh '(:ff00+ "hSceneCollHi") :a)
        (emit-asm :ld :a '(:hl+))             ; +6: actors lo
        (emit-asm :ldh '(:ff00+ "hSceneActorsLo") :a)
        (emit-asm :ld :a '(:hl+))             ; +7: actors hi
        (emit-asm :ldh '(:ff00+ "hSceneActorsHi") :a)
        (emit-asm :ld :a '(:hl+))             ; +8: exits lo
        (emit-asm :ldh '(:ff00+ "hSceneExitsLo") :a)
        (emit-asm :ld :a '(:hl+))             ; +9: exits hi
        (emit-asm :ldh '(:ff00+ "hSceneExitsHi") :a)
        (emit-asm :ld :a '(:hl+))             ; +10: triggers lo
        (emit-asm :ldh '(:ff00+ "hSceneTrigsLo") :a)
        (emit-asm :ld :a '(:hl+))             ; +11: triggers hi
        (emit-asm :ldh '(:ff00+ "hSceneTrigsHi") :a)
        (emit-asm :ld :a '(:hl+))             ; +12: bg palette
        (emit-asm :ldh '(:ff00+ "hSceneBgPal") :a)

        ;; Remember if LCD was enabled, disable interrupts & turn LCD off safely
        (emit-asm :ldh :a (list :ff00+ +rLCDC+))
        (emit-asm :and #x80)
        (emit-asm :ldh '(:ff00+ "hSceneLcdWasOn") :a)
        (emit-asm :di)
        (lcd-off-safe)

        ;; Switch MBC5 ROMX bank if scene bank >= 1
        (emit-asm :ldh :a '(:ff00+ "hSceneBank"))
        (emit-asm :or :a)
        (emit-asm :jr :z ".noBankSw")
        (emit-asm :ld (list :@ +mbc5-rom-bank-lo+) :a)
        (emit-local-label ".noBankSw")

        ;; Copy 20x18 tilemap from ROMX -> VRAM bank 0 ($9800, stride 32)
        (emit-asm :xor :a)
        (emit-asm :ldh (list :ff00+ +rVBK+) :a)
        (emit-asm :ldh :a '(:ff00+ "hScenePtrLo"))
        (emit-asm :ld :l :a)
        (emit-asm :ldh :a '(:ff00+ "hScenePtrHi"))
        (emit-asm :ld :h :a)
        (emit-asm :ld :de +vram-map0+)
        (emit-asm :ld :b 18)
        (emit-local-label ".rowLoop")
        (emit-asm :ld :c 20)
        (emit-local-label ".colLoop")
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :dec :c)
        (emit-asm :jr :nz ".colLoop")
        ;; Advance DE by 12 bytes to reach next 32-byte VRAM row
        (emit-asm :ld :a :e)
        (emit-asm :add :a 12)
        (emit-asm :ld :e :a)
        (emit-asm :jr :nc ".rowNoCarry")
        (emit-asm :inc :d)
        (emit-local-label ".rowNoCarry")
        (emit-asm :dec :b)
        (emit-asm :jr :nz ".rowLoop")

        ;; Write CGB VRAM bank 1 BG attributes (tile 3/6 -> pal 2 wall, else hSceneBgPal)
        (emit-asm :ld :a 1)
        (emit-asm :ldh (list :ff00+ +rVBK+) :a)
        (emit-asm :ldh :a '(:ff00+ "hScenePtrLo"))
        (emit-asm :ld :l :a)
        (emit-asm :ldh :a '(:ff00+ "hScenePtrHi"))
        (emit-asm :ld :h :a)
        (emit-asm :ld :de +vram-map0+)
        (emit-asm :ld :b 18)
        (emit-local-label ".attrRowLoop")
        (emit-asm :ld :c 20)
        (emit-local-label ".attrColLoop")
        (emit-asm :ld :a '(:hl+))
        (emit-asm :cp 3)
        (emit-asm :jr :z ".wallAttr")
        (emit-asm :cp 6)
        (emit-asm :jr :z ".wallAttr")
        (emit-asm :ldh :a '(:ff00+ "hSceneBgPal"))
        (emit-asm :jr ".writeAttr")
        (emit-local-label ".wallAttr")
        (emit-asm :ld :a 2)
        (emit-local-label ".writeAttr")
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :dec :c)
        (emit-asm :jr :nz ".attrColLoop")
        (emit-asm :ld :a :e)
        (emit-asm :add :a 12)
        (emit-asm :ld :e :a)
        (emit-asm :jr :nc ".attrNoCarry")
        (emit-asm :inc :d)
        (emit-local-label ".attrNoCarry")
        (emit-asm :dec :b)
        (emit-asm :jr :nz ".attrRowLoop")

        ;; Restore VRAM bank 0
        (emit-asm :xor :a)
        (emit-asm :ldh (list :ff00+ +rVBK+) :a)

        ;; Copy 360-byte collision map from ROMX -> wSceneCollBuf
        (emit-asm :ldh :a '(:ff00+ "hSceneCollLo"))
        (emit-asm :ld :l :a)
        (emit-asm :ldh :a '(:ff00+ "hSceneCollHi"))
        (emit-asm :ld :h :a)
        (emit-asm :ld :de "wSceneCollBuf")
        (emit-asm :ld :bc 360)
        (emit-local-label ".collLoop")
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :dec :bc)
        (emit-asm :ld :a :b)
        (emit-asm :or :c)
        (emit-asm :jr :nz ".collLoop")

        ;; Restore MBC5 bank 1 (all descriptor tables are in ROM0)
        (emit-asm :ld :a 1)
        (emit-asm :ld (list :@ +mbc5-rom-bank-lo+) :a)

        ;; Copy actors table -> wSceneActorsBuf (count + count * 6 bytes)
        (emit-asm :ldh :a '(:ff00+ "hSceneActorsLo"))
        (emit-asm :ld :l :a)
        (emit-asm :ldh :a '(:ff00+ "hSceneActorsHi"))
        (emit-asm :ld :h :a)
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld (list :@ lbl-acount) :a)
        (emit-asm :or :a)
        (emit-asm :jr :z ".doneActors")
        ;; B = count * 6
        (emit-asm :ld :b :a)
        (emit-asm :add :a :a)     ; *2
        (emit-asm :add :a :b)     ; *3
        (emit-asm :add :a :a)     ; *6
        (emit-asm :ld :b :a)
        (emit-asm :ld :de "wSceneActorsBuf")
        (emit-local-label ".copyActors")
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :dec :b)
        (emit-asm :jr :nz ".copyActors")
        (emit-local-label ".doneActors")

        ;; Copy exits table -> wSceneExitsBuf (count + count * 5 bytes)
        (emit-asm :ldh :a '(:ff00+ "hSceneExitsLo"))
        (emit-asm :ld :l :a)
        (emit-asm :ldh :a '(:ff00+ "hSceneExitsHi"))
        (emit-asm :ld :h :a)
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld (list :@ lbl-ecount) :a)
        (emit-asm :or :a)
        (emit-asm :jr :z ".doneExits")
        ;; B = count * 5
        (emit-asm :ld :b :a)
        (emit-asm :add :a :a)     ; *2
        (emit-asm :add :a :a)     ; *4
        (emit-asm :add :a :b)     ; *5
        (emit-asm :ld :b :a)
        (emit-asm :ld :de "wSceneExitsBuf")
        (emit-local-label ".copyExits")
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :dec :b)
        (emit-asm :jr :nz ".copyExits")
        (emit-local-label ".doneExits")

        ;; Copy dialog triggers -> wSceneTriggersBuf (count + count * 3 bytes)
        (emit-asm :ldh :a '(:ff00+ "hSceneTrigsLo"))
        (emit-asm :ld :l :a)
        (emit-asm :ldh :a '(:ff00+ "hSceneTrigsHi"))
        (emit-asm :ld :h :a)
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld (list :@ lbl-tcount) :a)
        (emit-asm :or :a)
        (emit-asm :jr :z ".doneTrigs")
        ;; B = count * 3
        (emit-asm :ld :b :a)
        (emit-asm :add :a :a)     ; *2
        (emit-asm :add :a :b)     ; *3
        (emit-asm :ld :b :a)
        (emit-asm :ld :de "wSceneTriggersBuf")
        (emit-local-label ".copyTrigs")
        (emit-asm :ld :a '(:hl+))
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :dec :b)
        (emit-asm :jr :nz ".copyTrigs")
        (emit-local-label ".doneTrigs")

        ;; Refresh OAM sprites immediately while LCD is off
        (emit-asm :call "ChromaSceneSyncOam")

        ;; Re-enable LCD and interrupts if LCD was active before load
        (emit-asm :ldh :a '(:ff00+ "hSceneLcdWasOn"))
        (emit-asm :or :a)
        (emit-asm :jr :z ".leaveLcdOff")
        (lcd-on #x93)
        (emit-asm :xor :a)
        (emit-asm :ldh (list :ff00+ +rIF+) :a)
        (emit-asm :ei)
        (emit-local-label ".leaveLcdOff")
        (emit-asm :ret))

      ;; --- 3C. ChromaSceneSyncOam (Hero Sprite 0 + Room Actors 1..8 + Dialog Badge 9) ---
      (with-section ("ChromaSceneSyncOam" :kind sec-kind :bank sec-bank)
        (emit-label "ChromaSceneSyncOam")
        ;; Sprite 0: Hero
        (emit-asm :ld :a (list :@ lbl-hy))
        (emit-asm :add :a 16)
        (emit-asm :ld '(:@ #xFE00) :a)
        (emit-asm :ld :a (list :@ lbl-hx))
        (emit-asm :add :a 8)
        (emit-asm :ld '(:@ #xFE01) :a)
        (emit-asm :ld :a (list :@ lbl-htile))
        (emit-asm :ld '(:@ #xFE02) :a)
        ;; Palette | X-flip when facing == :left (2)
        (emit-asm :ld :a (list :@ lbl-hpal))
        (emit-asm :ld :b :a)
        (emit-asm :ld :a (list :@ lbl-hface))
        (emit-asm :cp 2)
        (emit-asm :jr :nz ".noFlip")
        (emit-asm :ld :a :b)
        (emit-asm :or #x20)
        (emit-asm :ld :b :a)
        (emit-local-label ".noFlip")
        (emit-asm :ld :a :b)
        (emit-asm :ld '(:@ #xFE03) :a)

        ;; Sprites 1..8: Room actors from wSceneActorsBuf (clear unused slots to Y=0)
        (emit-asm :ld :hl "wSceneActorsBuf")
        (emit-asm :ld :de #xFE04)
        (emit-asm :ld :a (list :@ lbl-acount))
        (emit-asm :ld :b :a)
        (emit-asm :ld :c 8)
        (emit-local-label ".actorLoop")
        (emit-asm :ld :a :b)
        (emit-asm :or :a)
        (emit-asm :jr :z ".hideActor")
        ;; Active actor record: (x, y, tile, pal, dlg, flags)
        (emit-asm :ld :a '(:hl+))       ; x
        (emit-asm :add :a 8)
        (emit-asm :push :af)            ; save OAM X
        (emit-asm :ld :a '(:hl+))       ; y
        (emit-asm :add :a 16)
        (emit-asm :ld '(:de) :a)        ; OAM Y
        (emit-asm :inc :de)
        (emit-asm :pop :af)
        (emit-asm :ld '(:de) :a)        ; OAM X
        (emit-asm :inc :de)
        (emit-asm :ld :a '(:hl+))       ; tile
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :ld :a '(:hl+))       ; palette
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :inc :hl)             ; skip dialog-id
        (emit-asm :inc :hl)             ; skip flags
        (emit-asm :dec :b)
        (emit-asm :jr ".nextActor")
        (emit-local-label ".hideActor")
        (emit-asm :xor :a)
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-asm :ld '(:de) :a)
        (emit-asm :inc :de)
        (emit-local-label ".nextActor")
        (emit-asm :dec :c)
        (emit-asm :jr :nz ".actorLoop")

        ;; Sprite 9 ($FE24): Dialog active indicator badge above hero
        (emit-asm :ld :a (list :@ lbl-dlg-act))
        (emit-asm :or :a)
        (emit-asm :jr :z ".hideDlg")
        (emit-asm :ld :a (list :@ lbl-hy))
        (emit-asm :add :a 6)
        (emit-asm :ld '(:@ #xFE24) :a)
        (emit-asm :ld :a (list :@ lbl-hx))
        (emit-asm :add :a 8)
        (emit-asm :ld '(:@ #xFE25) :a)
        (emit-asm :ld :a 5)
        (emit-asm :ld '(:@ #xFE26) :a)
        (emit-asm :ld :a 2)
        (emit-asm :ld '(:@ #xFE27) :a)
        (emit-asm :ret)
        (emit-local-label ".hideDlg")
        (emit-asm :xor :a)
        (emit-asm :ld '(:@ #xFE24) :a)
        (emit-asm :ret))

      ;; --- 3D. ChromaSceneTick (Per-Frame Scene Update: Dialog, Collision, Exits, OAM) ---
      (with-section ("ChromaSceneTick" :kind sec-kind :bank sec-bank)
        (emit-label "ChromaSceneTick")
        ;; Increment frame counter & decrement transition cooldown via Layer 2 GOAL
        (goal
          (inc! (field scene-state frame))
          (gwhen (nonzero? (field scene-state transition-cooldown))
            (dec! (field scene-state transition-cooldown))))

        ;; Compute newly pressed buttons: hScenePressed = joypad & (~prev-joypad)
        (emit-asm :ld :a (list :@ lbl-pjoy))
        (emit-asm :cpl)
        (emit-asm :ld :b :a)
        (emit-asm :ld :a (list :@ lbl-joy))
        (emit-asm :and :b)
        (emit-asm :ldh '(:ff00+ "hScenePressed") :a)

        ;; If dialog is active: pressing A or B closes dialog; pause movement while open
        (emit-asm :ld :a (list :@ lbl-dlg-act))
        (emit-asm :or :a)
        (emit-asm :jr :z ".noDialog")
        (emit-asm :ldh :a '(:ff00+ "hScenePressed"))
        (emit-asm :and #x30)             ; A ($10) or B ($20)
        (emit-asm :jr :z ".skipToOam")
        (emit-asm :xor :a)
        (emit-asm :ld (list :@ lbl-dlg-act) :a)
        (emit-asm :ld (list :@ lbl-dlg-id) :a)
        (emit-local-label ".skipToOam")
        (emit-asm :jp "ChromaSceneSyncOam")

        (emit-local-label ".noDialog")
        ;; Check if A button newly pressed -> inspect nearby actors & dialog triggers
        (emit-asm :ldh :a '(:ff00+ "hScenePressed"))
        (emit-asm :and #x10)             ; +gbc-key-a+
        (emit-asm :jp :z ".checkMove")

        ;; 1. Check actors within |dx| <= 14 and |dy| <= 14 with dialog-id != 0
        (emit-asm :ld :a (list :@ lbl-acount))
        (emit-asm :or :a)
        (emit-asm :jr :z ".checkDlgTrigs")
        (emit-asm :ld :b :a)
        (emit-asm :ld :hl "wSceneActorsBuf")
        (emit-local-label ".npcDlgLoop")
        (emit-asm :ld :d '(:hl))         ; D = actor.x
        (emit-asm :inc :hl)
        (emit-asm :ld :e '(:hl))         ; E = actor.y
        (emit-asm :inc :hl)
        (emit-asm :inc :hl)              ; skip tile
        (emit-asm :inc :hl)              ; skip pal
        (emit-asm :ld :c '(:hl))         ; C = dialog-id
        (emit-asm :inc :hl)
        (emit-asm :inc :hl)              ; skip flags -> HL at next actor
        (emit-asm :ld :a :c)
        (emit-asm :or :a)
        (emit-asm :jr :z ".nextNpcDlg")
        ;; |hero.x - actor.x| <= 14  <=>  (hero.x - actor.x + 14) <= 28 unsigned
        (emit-asm :ld :a (list :@ lbl-hx))
        (emit-asm :sub :d)
        (emit-asm :add :a 14)
        (emit-asm :cp 29)
        (emit-asm :jr :nc ".nextNpcDlg")
        ;; |hero.y - actor.y| <= 14  <=>  (hero.y - actor.y + 14) <= 28 unsigned
        (emit-asm :ld :a (list :@ lbl-hy))
        (emit-asm :sub :e)
        (emit-asm :add :a 14)
        (emit-asm :cp 29)
        (emit-asm :jr :nc ".nextNpcDlg")
        ;; Trigger NPC dialog!
        (emit-asm :ld :a 1)
        (emit-asm :ld (list :@ lbl-dlg-act) :a)
        (emit-asm :ld :a :c)
        (emit-asm :ld (list :@ lbl-dlg-id) :a)
        (when dialog-sfx
          (emit-play-sfx dialog-sfx))
        (emit-asm :jp "ChromaSceneSyncOam")
        (emit-local-label ".nextNpcDlg")
        (emit-asm :dec :b)
        (emit-asm :jr :nz ".npcDlgLoop")

        ;; 2. Check tile dialog triggers within 1 tile of hero center
        (emit-local-label ".checkDlgTrigs")
        (emit-asm :ld :a (list :@ lbl-tcount))
        (emit-asm :or :a)
        (emit-asm :jr :z ".checkMove")
        ;; Compute hero center tile (hSceneHeroTx, hSceneHeroTy)
        (emit-asm :ld :a (list :@ lbl-hx))
        (emit-asm :add :a 4)
        (emit-asm :srl :a) (emit-asm :srl :a) (emit-asm :srl :a)
        (emit-asm :ldh '(:ff00+ "hSceneHeroTx") :a)
        (emit-asm :ld :a (list :@ lbl-hy))
        (emit-asm :add :a 4)
        (emit-asm :srl :a) (emit-asm :srl :a) (emit-asm :srl :a)
        (emit-asm :ldh '(:ff00+ "hSceneHeroTy") :a)
        (emit-asm :ld :a (list :@ lbl-tcount))
        (emit-asm :ld :b :a)
        (emit-asm :ld :hl "wSceneTriggersBuf")
        (emit-local-label ".trigLoop")
        (emit-asm :ld :d '(:hl))         ; D = tx
        (emit-asm :inc :hl)
        (emit-asm :ld :e '(:hl))         ; E = ty
        (emit-asm :inc :hl)
        (emit-asm :ld :c '(:hl))         ; C = dlg-id
        (emit-asm :inc :hl)
        ;; |hx - tx| <= 1 <=> (hx - tx + 1) <= 2
        (emit-asm :ldh :a '(:ff00+ "hSceneHeroTx"))
        (emit-asm :sub :d)
        (emit-asm :add :a 1)
        (emit-asm :cp 3)
        (emit-asm :jr :nc ".nextTrig")
        (emit-asm :ldh :a '(:ff00+ "hSceneHeroTy"))
        (emit-asm :sub :e)
        (emit-asm :add :a 1)
        (emit-asm :cp 3)
        (emit-asm :jr :nc ".nextTrig")
        (emit-asm :ld :a 1)
        (emit-asm :ld (list :@ lbl-dlg-act) :a)
        (emit-asm :ld :a :c)
        (emit-asm :ld (list :@ lbl-dlg-id) :a)
        (when dialog-sfx
          (emit-play-sfx dialog-sfx))
        (emit-asm :jp "ChromaSceneSyncOam")
        (emit-local-label ".nextTrig")
        (emit-asm :dec :b)
        (emit-asm :jr :nz ".trigLoop")

        ;; --- Movement with Solid '#' Tile Collision (axis-separated X then Y) ---
        (emit-local-label ".checkMove")
        ;; RIGHT ($01)
        (emit-asm :ld :a (list :@ lbl-joy))
        (emit-asm :and #x01)
        (emit-asm :jr :z ".checkLeft")
        (emit-asm :ld :a 3)              ; :right
        (emit-asm :ld (list :@ lbl-hface) :a)
        (emit-asm :ld :a (list :@ lbl-hx))
        (emit-asm :cp 152)
        (emit-asm :jr :nc ".checkLeft")
        (emit-asm :inc :a)
        (emit-asm :ldh '(:ff00+ "hSceneCand") :a)
        (emit-asm :add :a 6)
        (emit-asm :ld :b :a)
        (emit-asm :ld :a (list :@ lbl-hy))
        (emit-asm :inc :a)
        (emit-asm :ld :c :a)
        (emit-asm :call "ChromaCheckPixelSolid")
        (emit-asm :or :a)
        (emit-asm :jr :nz ".checkLeft")
        (emit-asm :ld :a :c)
        (emit-asm :add :a 5)             ; hy + 6
        (emit-asm :ld :c :a)
        (emit-asm :call "ChromaCheckPixelSolid")
        (emit-asm :or :a)
        (emit-asm :jr :nz ".checkLeft")
        (emit-asm :ldh :a '(:ff00+ "hSceneCand"))
        (emit-asm :ld (list :@ lbl-hx) :a)

        ;; LEFT ($02)
        (emit-local-label ".checkLeft")
        (emit-asm :ld :a (list :@ lbl-joy))
        (emit-asm :and #x02)
        (emit-asm :jr :z ".checkUp")
        (emit-asm :ld :a 2)              ; :left
        (emit-asm :ld (list :@ lbl-hface) :a)
        (emit-asm :ld :a (list :@ lbl-hx))
        (emit-asm :or :a)
        (emit-asm :jr :z ".checkUp")
        (emit-asm :dec :a)
        (emit-asm :ldh '(:ff00+ "hSceneCand") :a)
        (emit-asm :inc :a)               ; nx + 1
        (emit-asm :ld :b :a)
        (emit-asm :ld :a (list :@ lbl-hy))
        (emit-asm :inc :a)               ; hy + 1
        (emit-asm :ld :c :a)
        (emit-asm :call "ChromaCheckPixelSolid")
        (emit-asm :or :a)
        (emit-asm :jr :nz ".checkUp")
        (emit-asm :ld :a :c)
        (emit-asm :add :a 5)             ; hy + 6
        (emit-asm :ld :c :a)
        (emit-asm :call "ChromaCheckPixelSolid")
        (emit-asm :or :a)
        (emit-asm :jr :nz ".checkUp")
        (emit-asm :ldh :a '(:ff00+ "hSceneCand"))
        (emit-asm :ld (list :@ lbl-hx) :a)

        ;; UP ($04)
        (emit-local-label ".checkUp")
        (emit-asm :ld :a (list :@ lbl-joy))
        (emit-asm :and #x04)
        (emit-asm :jr :z ".checkDown")
        (emit-asm :ld :a 1)              ; :up
        (emit-asm :ld (list :@ lbl-hface) :a)
        (emit-asm :ld :a (list :@ lbl-hy))
        (emit-asm :or :a)
        (emit-asm :jr :z ".checkDown")
        (emit-asm :dec :a)
        (emit-asm :ldh '(:ff00+ "hSceneCand") :a)
        (emit-asm :inc :a)               ; ny + 1
        (emit-asm :ld :c :a)
        (emit-asm :ld :a (list :@ lbl-hx))
        (emit-asm :inc :a)               ; hx + 1
        (emit-asm :ld :b :a)
        (emit-asm :call "ChromaCheckPixelSolid")
        (emit-asm :or :a)
        (emit-asm :jr :nz ".checkDown")
        (emit-asm :ld :a :b)
        (emit-asm :add :a 5)             ; hx + 6
        (emit-asm :ld :b :a)
        (emit-asm :call "ChromaCheckPixelSolid")
        (emit-asm :or :a)
        (emit-asm :jr :nz ".checkDown")
        (emit-asm :ldh :a '(:ff00+ "hSceneCand"))
        (emit-asm :ld (list :@ lbl-hy) :a)

        ;; DOWN ($08)
        (emit-local-label ".checkDown")
        (emit-asm :ld :a (list :@ lbl-joy))
        (emit-asm :and #x08)
        (emit-asm :jr :z ".checkExits")
        (emit-asm :ld :a 0)              ; :down
        (emit-asm :ld (list :@ lbl-hface) :a)
        (emit-asm :ld :a (list :@ lbl-hy))
        (emit-asm :cp 136)
        (emit-asm :jr :nc ".checkExits")
        (emit-asm :inc :a)
        (emit-asm :ldh '(:ff00+ "hSceneCand") :a)
        (emit-asm :add :a 6)             ; ny + 6
        (emit-asm :ld :c :a)
        (emit-asm :ld :a (list :@ lbl-hx))
        (emit-asm :inc :a)               ; hx + 1
        (emit-asm :ld :b :a)
        (emit-asm :call "ChromaCheckPixelSolid")
        (emit-asm :or :a)
        (emit-asm :jr :nz ".checkExits")
        (emit-asm :ld :a :b)
        (emit-asm :add :a 5)             ; hx + 6
        (emit-asm :ld :b :a)
        (emit-asm :call "ChromaCheckPixelSolid")
        (emit-asm :or :a)
        (emit-asm :jr :nz ".checkExits")
        (emit-asm :ldh :a '(:ff00+ "hSceneCand"))
        (emit-asm :ld (list :@ lbl-hy) :a)

        ;; --- Exit Triggers (when transition-cooldown == 0) ---
        (emit-local-label ".checkExits")
        (emit-asm :ld :a (list :@ lbl-cool))
        (emit-asm :or :a)
        (emit-asm :jr :nz ".doneTick")
        (emit-asm :ld :a (list :@ lbl-ecount))
        (emit-asm :or :a)
        (emit-asm :jr :z ".doneTick")
        ;; Compute hero center tile (hSceneHeroTx, hSceneHeroTy)
        (emit-asm :ld :a (list :@ lbl-hx))
        (emit-asm :add :a 4)
        (emit-asm :srl :a) (emit-asm :srl :a) (emit-asm :srl :a)
        (emit-asm :ldh '(:ff00+ "hSceneHeroTx") :a)
        (emit-asm :ld :a (list :@ lbl-hy))
        (emit-asm :add :a 4)
        (emit-asm :srl :a) (emit-asm :srl :a) (emit-asm :srl :a)
        (emit-asm :ldh '(:ff00+ "hSceneHeroTy") :a)

        (emit-asm :ld :a (list :@ lbl-ecount))
        (emit-asm :ld :b :a)
        (emit-asm :ld :hl "wSceneExitsBuf")
        (emit-local-label ".exitLoop")
        (emit-asm :ld :d '(:hl))         ; D = ex_tx
        (emit-asm :inc :hl)
        (emit-asm :ld :e '(:hl))         ; E = ex_ty
        (emit-asm :inc :hl)
        (emit-asm :ldh :a '(:ff00+ "hSceneHeroTx"))
        (emit-asm :cp :d)
        (emit-asm :jr :nz ".skipExit3")
        (emit-asm :ldh :a '(:ff00+ "hSceneHeroTy"))
        (emit-asm :cp :e)
        (emit-asm :jr :nz ".skipExit3")
        ;; Exit matched! Load target-scene, spawn-x, spawn-y
        (emit-asm :ld :c '(:hl))         ; C = target room ID
        (emit-asm :inc :hl)
        (emit-asm :ld :a '(:hl+))        ; spawn-x
        (emit-asm :ld (list :@ lbl-hx) :a)
        (emit-asm :ld :a '(:hl+))        ; spawn-y
        (emit-asm :ld (list :@ lbl-hy) :a)
        (when exit-sfx
          ;; emit-play-sfx preserves BC (so C still holds target room ID)
          (emit-play-sfx exit-sfx))
        (emit-asm :ld :a :c)
        (emit-asm :jp "ChromaLoadScene")
        (emit-local-label ".skipExit3")
        (emit-asm :inc :hl)
        (emit-asm :inc :hl)
        (emit-asm :inc :hl)
        (emit-asm :dec :b)
        (emit-asm :jr :nz ".exitLoop")

        (emit-local-label ".doneTick")
        (emit-asm :jp "ChromaSceneSyncOam")))
    t))

(defun emit-load-scene (scene-name-or-id)
  "Emit SM83 code calling ChromaLoadScene for SCENE-NAME-OR-ID."
  (let ((idx (if (integerp scene-name-or-id)
                 scene-name-or-id
                 (%scene-index *current-program* scene-name-or-id))))
    (emit-asm :ld :a (logand idx #xFF))
    (emit-asm :call "ChromaLoadScene")))

(defun emit-scene-tick ()
  "Emit SM83 code calling ChromaSceneTick."
  (emit-asm :call "ChromaSceneTick"))

;;; ---------------------------------------------------------------------------
;;; 4. Playable 2-Room Layer 3 CGB Mini-Adventure: CHROMA QUEST
;;; ---------------------------------------------------------------------------

(defchroma-program chroma-quest
    (:title "CHROMAQUEST" :cgb-mode :cgb-only :mbc :mbc5 :ram-size 0)

  ;; -------------------------------------------------------------------------
  ;; 1. Dialog Scripts (ROMX Bank >= 1)
  ;; -------------------------------------------------------------------------
  (defdialog DlgVillager
    "WELCOME HERO!"
    "HEAD EAST TO SLIME MEADOW.")

  (defdialog DlgSignpost
    "EAST: SLIME MEADOW"
    "WATCH OUT FOR SLIMES!")

  (defdialog DlgMeadowSign
    "WEST: TOWN SQUARE"
    "EMERALD SLIME MEADOW.")

  ;; -------------------------------------------------------------------------
  ;; 2. Two Declarative 20x18 Rooms (ROMX Bank >= 1)
  ;; -------------------------------------------------------------------------
  (defscene town-square (:width 20 :height 18 :bank :auto :bg-palette 0)
    (:tiles
     ("####################"
      "#....~........~....#"
      "#..................#"
      "#...++........++...#"
      "#.....#......#.....#"
      "#..................#"
      "#..................#"
      "#....++++++++++....#"
      "#....+++++++++++++++"
      "#....+++++++++++++++"
      "#....++++++++++....#"
      "#..................#"
      "#..................#"
      "#.....#......#.....#"
      "#...~..........~...#"
      "#..................#"
      "#....~........~....#"
      "####################"))
    (:collision
     ("####################"
      "#..................#"
      "#..................#"
      "#..................#"
      "#.....#......#.....#"
      "#..................#"
      "#..................#"
      "#..................#"
      "#..................."
      "#..................."
      "#..................#"
      "#..................#"
      "#..................#"
      "#.....#......#.....#"
      "#..................#"
      "#..................#"
      "#..................#"
      "####################"))
    ;; Villager NPC right near hero spawn (40,64) so pressing :a triggers dialog!
    (:actor villager :x 48 :y 56 :tile 2 :palette 3 :dialog DlgVillager :behavior :idle)
    (:actor guard    :x 112 :y 48 :tile 2 :palette 4 :dialog DlgSignpost :behavior :idle)
    ;; Signpost trigger & East exits to Slime Meadow
    (:trigger :x 10 :y 10 :dialog DlgSignpost)
    (:trigger :x 19 :y 8 :exit slime-meadow :spawn-x 16 :spawn-y 64)
    (:trigger :x 19 :y 9 :exit slime-meadow :spawn-x 16 :spawn-y 72))

  (defscene slime-meadow (:width 20 :height 18 :bank :auto :bg-palette 3)
    (:tiles
     ("####################"
      "#..~............~..#"
      "#......~....~......#"
      "#..................#"
      "#.......#..#.......#"
      "#..................#"
      "#..~............~..#"
      "#++++++++++++++++..#"
      "+++++++++++++++++..#"
      "+++++++++++++++++..#"
      "#++++++++++++++++..#"
      "#..................#"
      "#.....~......~.....#"
      "#.......#..#.......#"
      "#..................#"
      "#..~............~..#"
      "#......~....~......#"
      "####################"))
    (:collision
     ("####################"
      "#..................#"
      "#..................#"
      "#..................#"
      "#.......#..#.......#"
      "#..................#"
      "#..................#"
      "#..................#"
      "...................#"
      "...................#"
      "#..................#"
      "#..................#"
      "#..................#"
      "#.......#..#.......#"
      "#..................#"
      "#..................#"
      "#..................#"
      "####################"))
    (:actor slime-a :x 88  :y 56 :tile 2 :palette 1 :behavior :patrol)
    (:actor slime-b :x 112 :y 88 :tile 2 :palette 5 :behavior :patrol)
    (:trigger :x 6 :y 10 :dialog DlgMeadowSign)
    (:trigger :x 0 :y 8 :exit town-square :spawn-x 136 :spawn-y 64)
    (:trigger :x 0 :y 9 :exit town-square :spawn-x 136 :spawn-y 72))

  ;; -------------------------------------------------------------------------
  ;; 2B. Audio Assets (Gentle Town/Meadow BGM + Dialog Chime & Room-Exit SFX)
  ;; -------------------------------------------------------------------------
  (def-sfx SfxQuestDialog (:channel :ch1 :bank :rom0)
    (:frames 4 :duty 2 :env #xE1 :note :e5)
    (:frames 6 :duty 2 :env #xD3 :note :b5))

  (def-sfx SfxQuestExit (:channel :ch4 :bank :rom0)
    (:frames 4 :env #xE2 :poly #x34)
    (:frames 5 :env #xA3 :poly #x55))

  (def-song QuestTheme (:ticks-per-row 7 :title "CHROMA QUEST" :artist "CHROMA" :bank :auto)
    (:ch1 :g4 :b4 :d5 :g5 :f#5 :d5 :e5 :b4 :c5 :e5 :g5 :e5 :d5 :b4 :a4 :b4)
    (:ch2 :b4 :d5 :g5 :d5 :a4 :d5 :f#5 :d5 :g4 :c5 :e5 :c5 :b4 :d5 :g4 :d5)
    (:ch3 :g3 :g3 :d4 :g3 :d3 :d3 :a3 :d3 :c3 :c3 :g3 :c3 :g3 :g3 :d3 :g3)
    (:ch4 :c4 :rest :g6 :rest :e5 :rest :g6 :rest :c4 :rest :g6 :rest :e5 :rest :g6 :c6))

  ;; -------------------------------------------------------------------------
  ;; 3. Layer 3 Scene Runtime (emits WRAM structs + ROM0 scene engine)
  ;; -------------------------------------------------------------------------
  (emit-scene-runtime :bank :rom0 :hero-init-x 40 :hero-init-y 64 :hero-tile 1 :hero-palette 0
                      :dialog-sfx 'SfxQuestDialog :exit-sfx 'SfxQuestExit)

  ;; 3B. 4-Channel GBC APU Driver (after scene runtime so scene-state/hero stay at WRAM0 base)
  (emit-audio-driver :bank :rom0 :wram-bank 0)

  ;; -------------------------------------------------------------------------
  ;; 4. Interrupt Vector ($0040) & Entry ($0100 / $0150)
  ;; -------------------------------------------------------------------------
  (definterrupt +vec-vblank+ VBlankVector
    (jp VBlankHandler))

  (defproc EntryPoint (:bank :rom0 :fixed-address #x0100)
    (nop)
    (jp Start))

  (defproc Start (:bank :rom0 :fixed-address #x0150)
    (di)
    (ld :sp #xFFFE)
    (lcd-off-safe)

    (xor-a :a)
    (ldh (:ff00+ +rSCX+) :a)
    (ldh (:ff00+ +rSCY+) :a)
    (ldh (:ff00+ +rVBK+) :a)

    ;; MBC5 bank 1
    (ld :a 1)
    (ld (:@ +mbc5-rom-bank-lo+) :a)

    ;; Clear WRAM0 & OAM
    (fill-bytes +wram0-base+ 0 512)
    (fill-bytes +oam-base+ 0 160)

    ;; Initialize Layer 2 WRAM structs (scene-state, hero)
    (emit-init-struct 'scene-state)
    (emit-init-struct 'hero)

    ;; DMG fallback + 8 BG / 8 OBJ CGB palettes
    (ld :a #xE4)
    (ldh (:ff00+ +rBGP+) :a)
    (ldh (:ff00+ +rOBP0+) :a)
    (ldh (:ff00+ +rOBP1+) :a)
    (load-cgb-bg-palettes QuestBgPalettes 64)
    (load-cgb-obj-palettes QuestObjPalettes 64)

    ;; Upload 7 8x8 tiles (112 bytes) to VRAM bank 0 ($8000)
    (xor-a :a)
    (ldh (:ff00+ +rVBK+) :a)
    (copy-bytes QuestTiles +vram-tiles+ 112)

    ;; Load starting scene: Room 0 (town-square)
    (emit-load-scene 'town-square)

    ;; Initialize 4-channel GBC APU & start gentle town/meadow BGM (after WRAM0 clear!)
    (call-sub ChromaAudioInit)
    (emit-play-song 'QuestTheme)

    ;; Turn LCD on ($93) & enable VBlank IRQ
    (lcd-on #x93)
    (xor-a :a)
    (ldh (:ff00+ +rIF+) :a)
    (ld :a #x01)
    (ldh (:ff00+ +rIE+) :a)
    (ei)
    (jp MainLoop))

  (defproc MainLoop (:bank :rom0)
    (label .waitFrame)
    (halt)
    (nop)
    (goal
      (gwhen (zero? (field scene-state vblank-flag))
        (asm (jr .waitFrame)))
      (set! (field scene-state vblank-flag) 0)
      (gcall ReadJoypad)
      (asm (emit-scene-tick))
      (asm (emit-audio-tick)))
    (jp MainLoop))

  (defproc VBlankHandler (:bank :rom0)
    (with-saved-regs (:af :bc :de :hl)
      (goal
        (set! (field scene-state vblank-flag) 1)))
    (reti))

  (defproc ReadJoypad (:bank :rom0)
    (goal
      (set! (field scene-state prev-joypad) (field scene-state joypad)))
    (read-joypad-mask)
    (let ((joy-lbl (field-label (find-field-schema (find-struct-schema 'scene-state) 'joypad))))
      (emit-asm :ld (list :@ joy-lbl) :a))
    (ret))

  ;; -------------------------------------------------------------------------
  ;; 5. Visual Assets (7 Tiles + 8 BG & 8 OBJ CGB Palettes)
  ;; -------------------------------------------------------------------------
  (deftileset 'QuestTiles
    '(;; Tile 0: grass / town stone floor
      ("........"
       ".1....1."
       "........"
       "....1..."
       "........"
       ".1......"
       "......1."
       "........")
      ;; Tile 1: hero knight sprite
      ("..3113.."
       ".311113."
       ".323323."
       ".322223."
       "31322313"
       "31322313"
       ".32..23."
       ".33..33.")
      ;; Tile 2: villager / slime sprite
      ("..3333.."
       ".312223."
       "31222223"
       "32322323"
       "32222223"
       "32222223"
       ".322223."
       "..3333..")
      ;; Tile 3: solid brick wall
      ("33333333"
       "31123112"
       "32223222"
       "33333333"
       "23112311"
       "23222322"
       "33333333"
       "32223222")
      ;; Tile 4: cobblestone path
      (".11..11."
       "12211221"
       ".11..11."
       "........"
       "11..11.."
       "22112211"
       "11..11.."
       "........")
      ;; Tile 5: flower / dialog '!' badge
      ("..3333.."
       ".311113."
       ".313313."
       ".313313."
       ".311113."
       ".313313."
       ".311113."
       "..3333..")
      ;; Tile 6: pillar / tree
      ("..3333.."
       ".312213."
       "31222213"
       "32233223"
       "32233223"
       ".323323."
       "..3333.."
       "..3223.."))
    :bank :rom0)

  (defpalette 'QuestBgPalettes :bg 0
    '("#304058" "#485C78" "#7890B0" "#182030"   ; BG0: Town Square slate
      "#283848" "#40546C" "#688098" "#141C24"   ; BG1: Courtyard
      "#F0D8A8" "#C89860" "#7C5430" "#281810"   ; BG2: Stone wall
      "#286838" "#489850" "#88D078" "#103018"   ; BG3: Slime Meadow emerald
      "#F8F8F8" "#B0B8C8" "#586070" "#181C24"   ; BG4: Steel
      "#FFF0D0" "#F0A040" "#A04818" "#301008"   ; BG5: Lantern
      "#E0F8FF" "#60C8E8" "#207098" "#082038"   ; BG6: Water
      "#F8E0FF" "#C870E8" "#703098" "#280838")  ; BG7: Arcane
    :bank :rom0)

  (defpalette 'QuestObjPalettes :obj 0
    '("#000000" "#F8D848" "#D0E0F0" "#181828"   ; OBJ0: Hero knight
      "#000000" "#E8FFF0" "#38E068" "#104020"   ; OBJ1: Meadow slime
      "#000000" "#FFF8C0" "#F88820" "#481008"   ; OBJ2: Dialog '!' badge
      "#000000" "#FFE8D0" "#E08050" "#381810"   ; OBJ3: Villager
      "#000000" "#E0F0FF" "#4898E8" "#102848"   ; OBJ4: Town guard
      "#000000" "#FFF0E0" "#F85050" "#481018"   ; OBJ5: Ruby slime
      "#000000" "#FFFFFF" "#B0B8C8" "#202430"   ; OBJ6: Silver
      "#000000" "#FFFFD0" "#D8C040" "#383010")  ; OBJ7: Gold
    :bank :rom0))

(defun build-chroma-quest (&key rom-path sym-path)
  "Build and assemble CHROMA-QUEST, a playable 2-room Layer 3 CGB mini-adventure."
  (let ((prog (chroma-quest)))
    (when (and rom-path (fboundp 'write-rom-files))
      (funcall 'write-rom-files prog rom-path :sym-path sym-path))
    prog))
