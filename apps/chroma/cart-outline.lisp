;;;; CHROMA Wave 8 Track 1: Cart / Project Asset Outline, Surgical Source-Form
;;;; Patcher, Asset Router & Native Motif MAKE -> CART Workspace Dashboard.
;;;;
;;;; Exported API (#:generix.chroma):
;;;;   - CHROMA-PARSE-SOURCE-OUTLINE
;;;;   - CHROMA-OUTLINE-FROM-PROGRAM
;;;;   - CHROMA-REPLACE-SOURCE-FORM
;;;;   - CHROMA-OPEN-OUTLINE-ASSET
;;;;   - UI-CHROMA-CART-WORKSPACE (0-B idle allocation)

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Safe Non-Evaluating Source Scanner & Definer Recognition
;;; ---------------------------------------------------------------------------

(defun %outline-strip-pkg-and-quotes (tok)
  "Normalize a raw Lisp token string by stripping leading quotes and package prefix."
  (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline) (or tok "")))
         (len (length s))
         (start 0))
    (loop while (and (< start len)
                     (member (char s start) '(#\' #\` #\# #\:)))
          do (incf start))
    (setf s (subseq s start))
    ;; Strip double quotes if string literal
    (when (and (>= (length s) 2)
               (char= (char s 0) #\")
               (char= (char s (1- (length s))) #\"))
      (setf s (subseq s 1 (1- (length s)))))
    ;; Strip package prefix pkg:sym or pkg::sym
    (let ((colon (position #\: s :from-end t)))
      (when (and colon (< (1+ colon) (length s)))
        (setf s (subseq s (1+ colon)))))
    s))

(defun %outline-read-header-tokens (text start end &optional (max-tokens 4))
  "Read up to MAX-TOKENS shallow header tokens inside a list starting at START+1.
Skips comments/whitespace safely without calling READ or interning symbols.
Returns (VALUES token-list body-scan-start body-scan-line-delta)."
  (let ((i (1+ start))
        (tokens nil)
        (line-delta 0)
        (in-line-comment nil)
        (block-comment 0))
    (labels ((skip-ws ()
               (loop while (< i end) do
                 (let ((ch (char text i))
                       (nxt (when (< (1+ i) end) (char text (1+ i)))))
                   (cond
                     ((char= ch #\Newline)
                      (setf in-line-comment nil)
                      (incf line-delta)
                      (incf i))
                     (in-line-comment
                      (incf i))
                     ((plusp block-comment)
                      (cond
                        ((and (char= ch #\#) nxt (char= nxt #\|))
                         (incf block-comment) (incf i 2))
                        ((and (char= ch #\|) nxt (char= nxt #\#))
                         (decf block-comment) (incf i 2))
                        (t (incf i))))
                     ((char= ch #\;)
                      (setf in-line-comment t) (incf i))
                     ((and (char= ch #\#) nxt (char= nxt #\|))
                      (incf block-comment) (incf i 2))
                     ((member ch '(#\Space #\Tab #\Return))
                      (incf i))
                     (t (return)))))))
      (loop repeat max-tokens do
        (skip-ws)
        (when (>= i end) (return))
        (let ((ch (char text i)))
          (cond
            ((char= ch #\)) (return))
            ((char= ch #\()
             ;; Record nested list token as a single "(...)" marker and skip over it
             (let ((tstart i) (d 0) (in-s nil) (in-c nil) (bc 0))
               (loop while (< i end) do
                 (let ((c (char text i))
                       (nx (when (< (1+ i) end) (char text (1+ i)))))
                   (cond
                     ((char= c #\Newline)
                      (setf in-c nil) (incf line-delta) (incf i))
                     (in-c (incf i))
                     ((plusp bc)
                      (cond ((and (char= c #\#) nx (char= nx #\|)) (incf bc) (incf i 2))
                            ((and (char= c #\|) nx (char= nx #\#)) (decf bc) (incf i 2))
                            (t (incf i))))
                     (in-s
                      (cond ((char= c #\\)
                             (when (and nx (char= nx #\Newline)) (incf line-delta))
                             (incf i (if nx 2 1)))
                            ((char= c #\") (setf in-s nil) (incf i))
                            (t (incf i))))
                     ((char= c #\;) (setf in-c t) (incf i))
                     ((and (char= c #\#) nx (char= nx #\|)) (incf bc) (incf i 2))
                     ((and (char= c #\#) nx (char= nx #\\))
                      (incf i 2)
                      (when (< i end) (incf i)))
                     ((char= c #\") (setf in-s t) (incf i))
                     ((char= c #\() (incf d) (incf i))
                     ((char= c #\))
                      (decf d) (incf i)
                      (when (zerop d) (return)))
                     (t (incf i)))))
               (push (subseq text tstart i) tokens)))
            ((char= ch #\")
             (let ((tstart i))
               (incf i)
               (loop while (< i end) do
                 (let ((c (char text i))
                       (nx (when (< (1+ i) end) (char text (1+ i)))))
                   (cond
                     ((char= c #\\)
                      (when (and nx (char= nx #\Newline)) (incf line-delta))
                      (incf i (if nx 2 1)))
                     ((char= c #\") (incf i) (return))
                     (t (when (char= c #\Newline) (incf line-delta)) (incf i)))))
               (push (subseq text tstart i) tokens)))
            (t
             (let ((tstart i))
               (loop while (< i end)
                     for c = (char text i)
                     until (member c '(#\Space #\Tab #\Newline #\Return #\( #\) #\;))
                     do (incf i))
               (push (subseq text tstart i) tokens))))))
      (values (nreverse tokens) i line-delta))))

(defun %outline-scan-sibling-lists (text start end start-line)
  "Scan direct sibling balanced (...) lists in TEXT between START and END.
Returns list of (START-POS END-POS START-LINE) tuples."
  (let ((i start)
        (line start-line)
        (depth 0)
        (in-str nil)
        (in-line nil)
        (block-c 0)
        (in-pipe nil)
        (form-start nil)
        (form-line 1)
        (results nil))
    (loop while (< i end) do
      (let ((ch (char text i))
            (nxt (when (< (1+ i) end) (char text (1+ i)))))
        (cond
          ((char= ch #\Newline)
           (setf in-line nil) (incf line) (incf i))
          (in-line (incf i))
          ((plusp block-c)
           (cond ((and (char= ch #\#) nxt (char= nxt #\|)) (incf block-c) (incf i 2))
                 ((and (char= ch #\|) nxt (char= nxt #\#)) (decf block-c) (incf i 2))
                 (t (incf i))))
          (in-str
           (cond ((char= ch #\\)
                  (when (and nxt (char= nxt #\Newline)) (incf line))
                  (incf i (if nxt 2 1)))
                 ((char= ch #\") (setf in-str nil) (incf i))
                 (t (incf i))))
          (in-pipe
           (cond ((char= ch #\\)
                  (when (and nxt (char= nxt #\Newline)) (incf line))
                  (incf i (if nxt 2 1)))
                 ((char= ch #\|) (setf in-pipe nil) (incf i))
                 (t (incf i))))
          ((char= ch #\;) (setf in-line t) (incf i))
          ((and (char= ch #\#) nxt (char= nxt #\|)) (incf block-c) (incf i 2))
          ((and (char= ch #\#) nxt (char= nxt #\\))
           (incf i 2)
           (when (< i end)
             (when (char= (char text i) #\Newline) (incf line))
             (incf i)
             (loop while (and (< i end)
                              (let ((c (char text i)))
                                (or (alphanumericp c) (char= c #\-) (char= c #\_))))
                   do (incf i))))
          ((char= ch #\\)
           (when (and nxt (char= nxt #\Newline)) (incf line))
           (incf i (if nxt 2 1)))
          ((char= ch #\") (setf in-str t) (incf i))
          ((char= ch #\|) (setf in-pipe t) (incf i))
          ((char= ch #\()
           (when (zerop depth)
             (setf form-start i form-line line))
           (incf depth) (incf i))
          ((char= ch #\))
           (when (plusp depth)
             (decf depth)
             (when (and (zerop depth) form-start)
               (push (list form-start (1+ i) form-line) results)
               (setf form-start nil)))
           (incf i))
          (t (incf i)))))
    (nreverse results)))

(defun %outline-definer->kind (head-upper)
  "Map uppercase CHROMA definer head string to its outline :KIND keyword (or NIL)."
  (cond
    ((string= head-upper "DEFCHROMA-PROGRAM") :program)
    ((string= head-upper "DEFPALETTE")        :palette)
    ((string= head-upper "DEFTILE")           :tile)
    ((string= head-upper "DEFTILESET")        :tileset)
    ((string= head-upper "DEFMETASPRITE")     :metasprite)
    ((string= head-upper "DEFMAP")            :map)
    ((string= head-upper "DEFSCENE")          :scene)
    ((string= head-upper "DEF-SFX")           :sfx)
    ((or (string= head-upper "DEF-SONG")
         (string= head-upper "IMPORT-UGE-SONG")) :song)
    ((or (string= head-upper "DEFWRAM")
         (string= head-upper "DEFWRAM-VAR"))  :wram)
    ((string= head-upper "DEFENTITY")         :entity)
    ((string= head-upper "DEFDATA-TABLE")     :data-table)
    ((or (string= head-upper "DEFPROC")
         (string= head-upper "DEFINTERRUPT")) :proc)
    (t nil)))

(defun %outline-summary-for-form (head-upper kind tokens)
  (let ((arg2 (third tokens))
        (arg3 (fourth tokens)))
    (case kind
      (:program    "DEFCHROMA-PROGRAM")
      (:palette    (format nil "PAL ~A~@[ #~A~]" (or arg2 "") arg3))
      (:tile       "8x8 2bpp tile")
      (:tileset    "2bpp tileset")
      (:metasprite "OAM metasprite")
      (:map        (format nil "Tilemap ~@[~A~]~@[x~A~]" arg2 arg3))
      (:scene      "Scene room")
      (:sfx        "APU SFX")
      (:song       (if (string= head-upper "IMPORT-UGE-SONG") "Imported .uge song" "4-ch song"))
      (:wram       (if (string= head-upper "DEFWRAM") "WRAM struct" "WRAM var"))
      (:entity     "GOAL entity pool")
      (:data-table "Typed data table")
      (:proc       (if (string= head-upper "DEFINTERRUPT")
                       (format nil "ISR ~@[~A~]" (second tokens))
                       "SM83 proc"))
      (otherwise   head-upper))))

(defun chroma-parse-source-outline (source-text &key pathname)
  "Scan SOURCE-TEXT safely (without evaluation) for CHROMA definers at top-level
and nested inside DEFCHROMA-PROGRAM / WITH-CHROMA-PROGRAM / PROGN forms.
Returns a list of outline plists:
  (:kind KW :name STR :line N :start-pos N :end-pos N :pathname PATH :summary STR)."
  (unless (and (stringp source-text) (plusp (length source-text)))
    (return-from chroma-parse-source-outline nil))
  (let ((entries nil)
        (path-str (when pathname (namestring pathname))))
    (labels ((walk (start end start-line)
               (dolist (span (%outline-scan-sibling-lists source-text start end start-line))
                 (destructuring-bind (spos epos sline) span
                   (multiple-value-bind (tokens body-pos ldelta)
                       (%outline-read-header-tokens source-text spos epos 4)
                     (declare (ignore body-pos ldelta))
                     (when tokens
                       (let* ((head (string-upcase (%outline-strip-pkg-and-quotes (first tokens))))
                              (kind (%outline-definer->kind head)))
                         (cond
                           (kind
                            (let* ((raw-name (if (string= head "DEFINTERRUPT")
                                                 (third tokens)
                                                 (second tokens)))
                                   (clean-name (%outline-strip-pkg-and-quotes raw-name)))
                              (when (plusp (length clean-name))
                                (push (list :kind kind
                                            :name clean-name
                                            :line sline
                                            :start-pos spos
                                            :end-pos epos
                                            :pathname path-str
                                            :summary (%outline-summary-for-form head kind tokens))
                                      entries)))
                            ;; Recurse into DEFCHROMA-PROGRAM body (after name & options list)
                            (when (eq kind :program)
                              (multiple-value-bind (hdr-toks bpos bld)
                                  (%outline-read-header-tokens source-text spos (1- epos) 3)
                                (declare (ignore hdr-toks))
                                (when (< bpos (1- epos))
                                  (walk bpos (1- epos) (+ sline bld))))))
                           ;; Recurse into WITH-CHROMA-PROGRAM body (after binding list)
                           ((string= head "WITH-CHROMA-PROGRAM")
                            (multiple-value-bind (hdr-toks bpos bld)
                                (%outline-read-header-tokens source-text spos (1- epos) 2)
                              (declare (ignore hdr-toks))
                              (when (< bpos (1- epos))
                                (walk bpos (1- epos) (+ sline bld)))))
                           ;; Recurse into PROGN body
                           ((string= head "PROGN")
                            (multiple-value-bind (hdr-toks bpos bld)
                                (%outline-read-header-tokens source-text spos (1- epos) 1)
                              (declare (ignore hdr-toks))
                              (when (< bpos (1- epos))
                                (walk bpos (1- epos) (+ sline bld)))))))))))))
      (walk 0 (length source-text) 1))
    (nreverse entries)))

;;; ---------------------------------------------------------------------------
;;; 2. Live Program Outline Builder
;;; ---------------------------------------------------------------------------

(defun chroma-outline-from-program (program)
  "Build a list of outline plists directly from a live CHROMA-PROGRAM (plus any
registered *CHROMA-TABLE-SCHEMAS*)."
  (let ((entries nil))
    (flet ((add (kind name summary)
             (push (list :kind kind
                         :name (normalize-symbol-name name)
                         :line 0
                         :start-pos nil
                         :end-pos nil
                         :pathname nil
                         :summary summary)
                   entries)))
      (when (typep program 'chroma-program)
        (add :program (program-name program)
             (format nil "~A (~:D B)"
                     (program-title program)
                     (if (program-rom-octets program)
                         (length (program-rom-octets program))
                         0)))
        (dolist (p (program-palettes program))
          (add :palette (palette-asset-name p)
               (format nil "~A #~D (~D cols)"
                       (string-upcase (symbol-name (palette-asset-kind p)))
                       (palette-asset-index p)
                       (length (palette-asset-colors-rgb555 p)))))
        (dolist (ta (program-tiles program))
          (let ((cnt (max 1 (tile-asset-count ta))))
            (add (if (= cnt 1) :tile :tileset)
                 (tile-asset-name ta)
                 (format nil "~D tile~:P (~D B)" cnt (length (tile-asset-bytes ta))))))
        (dolist (ms (program-metasprites program))
          (add :metasprite (metasprite-asset-name ms)
               (format nil "~D OAM sprite~:P" (length (metasprite-asset-entries ms)))))
        (dolist (sc (program-scenes program))
          (add :scene (scene-name sc)
               (format nil "~Dx~D (~D actors, ~D exits)"
                       (scene-width sc) (scene-height sc)
                       (length (scene-actors sc)) (length (scene-exits sc)))))
        (dolist (sx (program-sfx program))
          (add :sfx (sfx-asset-name sx)
               (format nil "~A (~D B)"
                       (string-upcase (symbol-name (sfx-asset-channel sx)))
                       (length (sfx-asset-regs sx)))))
        (dolist (sg (program-songs program))
          (add :song (song-asset-name sg)
               (format nil "~S (~D pats, TPR ~D)"
                       (song-asset-title sg)
                       (length (song-asset-patterns sg))
                       (song-asset-ticks-per-row sg))))
        (dolist (st (program-structs program))
          (add :wram (struct-name st)
               (format nil "~D fields, ~D B (bank ~D)"
                       (length (struct-fields st))
                       (struct-total-size st)
                       (struct-bank st))))
        (dolist (ent (program-entities program))
          (add :entity (entity-name ent)
               (format nil "pool ~D, ~D states"
                       (entity-pool-size ent)
                       (length (entity-states ent)))))
        (dolist (sec (program-sections program))
          (let ((meta (section-metadata sec))
                (sk (section-kind sec)))
            (when (and (member sk '(:rom0 :romx))
                       (null (getf meta :asset))
                       (null (getf meta :data)))
              (add :proc (section-name sec)
                   (format nil "B~D:$~4,'0X (~D B)"
                           (or (section-resolved-bank sec) 0)
                           (or (section-resolved-address sec) 0)
                           (section-byte-length sec)))))))
      ;; Append any registered live data-table schemas
      (when (and (boundp '*chroma-table-schemas*)
                 (hash-table-p *chroma-table-schemas*))
        (let ((tables nil))
          (maphash (lambda (k schema)
                     (declare (ignore k))
                     (push schema tables))
                   *chroma-table-schemas*)
          (setf tables (sort tables #'string-lessp :key #'table-name))
          (dolist (tb tables)
            (add :data-table (table-name tb)
                 (format nil "~D rows x ~D B (~A)"
                         (table-count tb) (table-stride tb)
                         (string-upcase (symbol-name (table-region tb)))))))))
    (nreverse entries)))

;;; ---------------------------------------------------------------------------
;;; 3. Surgical Source-Form Replacement / Append
;;; ---------------------------------------------------------------------------

(defun chroma-replace-source-form (source-text kind name new-form-text)
  "Find the CHROMA form matching (KIND, NAME) in SOURCE-TEXT via
CHROMA-PARSE-SOURCE-OUTLINE (case-insensitive name match).
- If found, surgically replace its exact span [:start-pos .. :end-pos] with
  NEW-FORM-TEXT preserving surrounding comments & whitespace, returning
  (VALUES updated-source T).
- If not found, cleanly append NEW-FORM-TEXT (before the closing paren of
  DEFCHROMA-PROGRAM if present, else at EOF), returning (VALUES updated-source NIL)."
  (let* ((src (or source-text ""))
         (target (normalize-symbol-name name))
         (outline (chroma-parse-source-outline src))
         (hit (find-if (lambda (e)
                         (and (eq (getf e :kind) kind)
                              (string-equal (getf e :name) target)
                              (integerp (getf e :start-pos))
                              (integerp (getf e :end-pos))))
                       outline)))
    (if hit
        (let ((s (getf hit :start-pos))
              (e (getf hit :end-pos)))
          (values (concatenate 'string
                               (subseq src 0 s)
                               new-form-text
                               (subseq src e))
                  t))
        ;; Append cleanly inside DEFCHROMA-PROGRAM if one exists, else at EOF
        (let ((prog-entry (find :program outline :key (lambda (e) (getf e :kind)))))
          (if (and prog-entry
                   (integerp (getf prog-entry :end-pos))
                   (plusp (getf prog-entry :end-pos)))
              (let* ((insert-pos (1- (getf prog-entry :end-pos)))
                     (prefix (subseq src 0 insert-pos))
                     (suffix (subseq src insert-pos)))
                (values (format nil "~A~%~%  ~A~A" prefix new-form-text suffix)
                        nil))
              (values (if (plusp (length src))
                          (format nil "~A~%~%~A~%" (string-right-trim '(#\Newline #\Return) src) new-form-text)
                          (format nil "~A~%" new-form-text))
                      nil))))))

;;; ---------------------------------------------------------------------------
;;; 4. Outline Asset Navigation Router
;;; ---------------------------------------------------------------------------

(defun %outline-kind->target (kind)
  "Map outline asset KIND to (DECK . TAB)."
  (case kind
    (:palette                    '(:make . :pal))
    ((:tile :tileset :metasprite) '(:make . :spr))
    ((:map :scene)               '(:make . :map))
    (:sfx                        '(:make . :sfx))
    (:song                       '(:make . :uge))
    ((:data-table :wram)         '(:make . :data))
    ((:proc :entity :program)    '(:hack . :code))
    (otherwise                   '(:hack . :code))))

(defun chroma-open-outline-asset (app entry &key source-text)
  "Navigate APP (a live GBC-STUDIO-APP or headless mock) to the appropriate deck
and tab for outline ENTRY. Loads matching live palette for :PALETTE or sends
SOURCE-TEXT to HACK -> CODE for code entries. Returns (DECK . TAB)."
  (let* ((kind (and (listp entry) (getf entry :kind)))
         (target (%outline-kind->target kind))
         (deck (car target))
         (tab (cdr target)))
    (when app
      (when (fboundp 'gbc:gbc-studio-select-deck)
        (ignore-errors (gbc:gbc-studio-select-deck app deck)))
      (ecase deck
        (:make
         (when (fboundp 'gbc:gbc-studio-select-make-tab)
           (ignore-errors (gbc:gbc-studio-select-make-tab app tab)))
         (when (and (eq kind :palette)
                    (fboundp 'gbc:gbc-studio-open-palette-in-pal)
                    (fboundp 'gbc:studio-machine))
           (ignore-errors
             (let ((m (gbc:studio-machine app)))
               (when m
                 (let* ((ename (getf entry :name))
                        (pa (and *active-chroma-program* ename
                                 (find ename (program-palettes *active-chroma-program*)
                                       :key #'palette-asset-name :test #'string-equal))))
                   (multiple-value-bind (bgs objs) (gbc:gbc-palettes m)
                     (let ((pal (if pa
                                    (nth (mod (palette-asset-index pa) 8)
                                         (if (eq (palette-asset-kind pa) :obj) objs bgs))
                                    (first bgs))))
                       (when pal
                         (gbc:gbc-studio-open-palette-in-pal app pal))))))))))
        (:hack
         (when (fboundp 'gbc:gbc-studio-select-hack-tab)
           (ignore-errors (gbc:gbc-studio-select-hack-tab app tab)))
         (when (and source-text
                    (fboundp 'gbc:gbc-studio-send-to-code))
           (ignore-errors
             (gbc:gbc-studio-send-to-code app source-text
                                          :name (or (getf entry :name) "*chroma*")
                                          :pathname (getf entry :pathname)))))))
    target))

;;; ---------------------------------------------------------------------------
;;; 5. Native Motif MAKE -> CART Dashboard (UI-CHROMA-CART-WORKSPACE, 0-B Idle)
;;; ---------------------------------------------------------------------------

(defparameter *%cart-ws-btn-labels*
  #("NEW:TRADERS" "NEW:SHMUP" "NEW:TOPDOWN" "REBUILD & RUN" "SYNC->SRC"))

(defparameter *%cart-ws-legend-labels*
  #("CODE" "TILES" "AUDIO" "DATA" "FREE"))

(defparameter *%cart-ws-legend-colors*
  #(#x38C878FF #x38B0E8FF #xB870F0FF #xE8A838FF #x263040FF))

(defconstant +cart-ws-max-rows+ 48)
(defconstant +cart-ws-max-banks+ 16)
(defconstant +cart-ws-max-segs-per-bank+ 12)

(defun %cart-ws-kind->badge (kind)
  (case kind
    (:program    "[PRG]")
    (:palette    "[PAL]")
    (:tile       "[SPR]")
    (:tileset    "[SPR]")
    (:metasprite "[SPR]")
    (:map        "[MAP]")
    (:scene      "[MAP]")
    (:sfx        "[SFX]")
    (:song       "[BGM]")
    (:wram       "[RAM]")
    (:entity     "[ENT]")
    (:data-table "[TBL]")
    (:proc       "[PRC]")
    (otherwise   "[AST]")))

(defun %cart-ws-kind->badge-color (kind)
  (case kind
    (:program    #xFFF0A8FF)
    (:palette    #xF088C8FF)
    ((:tile :tileset :metasprite) #x58D0F8FF)
    ((:map :scene) #x68E090FF)
    ((:sfx :song) #xC888F8FF)
    ((:wram :entity :data-table) #xF0B858FF)
    (:proc       #x88E8C8FF)
    (otherwise   #xC0CCD8FF)))

(defun %cart-ws-seg-color (kind)
  (case kind
    (:code  #x38C878FF)
    (:tiles #x38B0E8FF)
    (:audio #xB870F0FF)
    (:data  #xE8A838FF)
    (otherwise #x1E2634FF)))

(defun %cart-ws-fallback-bank-map (machine program)
  "Compute a compact per-bank map plist when Track 2 CHROMA-COMPUTE-BANK-MAP is not yet loaded."
  (let ((prog (or program *active-chroma-program*)))
    (cond
      ((and prog (program-bank-usage prog))
       (let* ((usage (program-bank-usage prog))
              (banks (loop for u in usage
                           for bi = (or (getf u :bank) 0)
                           for cap = (max 1 (or (getf u :capacity) 16384))
                           for used = (min cap (or (getf u :used) 0))
                           for free = (max 0 (- cap used))
                           for pct = (round (* 100 used) cap)
                           collect (list :bank bi :capacity cap :used used :free free
                                         :used-pct pct
                                         :segments (list (list :kind :code :start 0 :size used :label "USED")
                                                         (list :kind :free :start used :size free :label "FREE"))))))
         (list :source :program
               :bank-count (length banks)
               :total-bytes (* (max 1 (length banks)) 16384)
               :used-bytes (loop for b in banks sum (getf b :used))
               :free-bytes (loop for b in banks sum (getf b :free))
               :banks banks)))
      ((and machine (gbc:gbc-open-p machine))
       (let* ((sz (gbc:gbc-region-size machine :rom))
              (nb (max 1 (min +cart-ws-max-banks+ (ceiling (max 1 sz) 16384))))
              (rom (if (plusp sz) (gbc:gbc-read-region machine :rom 0 sz)
                       (make-array 0 :element-type '(unsigned-byte 8))))
              (banks (loop for bi from 0 below nb
                           for base = (* bi 16384)
                           for end = (min (length rom) (+ base 16384))
                           for used = (loop for k from base below end
                                            count (/= (aref rom k) #xFF))
                           for free = (max 0 (- 16384 used))
                           for pct = (round (* 100 used) 16384)
                           collect (list :bank bi :capacity 16384 :used used :free free
                                         :used-pct pct
                                         :segments (list (list :kind :data :start 0 :size used :label "ROM")
                                                         (list :kind :free :start used :size free :label "FREE"))))))
         (list :source :rom
               :bank-count nb
               :total-bytes (* nb 16384)
               :used-bytes (loop for b in banks sum (getf b :used))
               :free-bytes (loop for b in banks sum (getf b :free))
               :banks banks)))
      (t
       (list :source :empty :bank-count 0 :total-bytes 0 :used-bytes 0 :free-bytes 0 :banks nil)))))

(defclass ui-chroma-cart-workspace (generix.ui:ui-node)
  ((app              :initarg :app         :initform nil :accessor cart-workspace-app)
   (live-machine     :initarg :machine     :initform nil :accessor cart-workspace-machine)
   (source-path      :initarg :source-path :initform nil :accessor cart-workspace-source-path)
   (source-text      :initarg :source-text :initform nil :accessor cart-workspace-source-text)
   (on-status        :initarg :on-status   :initform nil :accessor cart-workspace-on-status)
   (selected-index   :initform 0           :accessor %cart-ws-selected-index)
   (scroll-offset    :initform 0           :accessor %cart-ws-scroll-offset)
   (last-opened      :initform nil         :accessor %cart-ws-last-opened)
   ;; Revision & dirty gate for strictly 0-B idle ui-render
   (dirty-p          :initform t           :accessor %cart-ws-dirty-p)
   (cached-header    :initform "CART WORKSPACE" :accessor %cart-ws-cached-header)
   (cached-status    :initform "Ready"     :accessor %cart-ws-cached-status)
   (cached-bank-hdr  :initform "ROM BANK MAP" :accessor %cart-ws-cached-bank-hdr)
   ;; Pre-allocated outline row caches
   (row-count        :initform 0           :accessor %cart-ws-row-count)
   (row-entries      :initform (make-array +cart-ws-max-rows+ :initial-element nil)
                     :reader %cart-ws-row-entries)
   (row-badges       :initform (make-array +cart-ws-max-rows+ :initial-element "")
                     :reader %cart-ws-row-badges)
   (row-badge-colors :initform (make-array +cart-ws-max-rows+ :element-type 'fixnum :initial-element #xC0CCD8FF)
                     :reader %cart-ws-row-badge-colors)
   (row-labels       :initform (make-array +cart-ws-max-rows+ :initial-element "")
                     :reader %cart-ws-row-labels)
   ;; Pre-allocated visual ROM bank map caches
   (bank-count       :initform 0           :accessor %cart-ws-bank-count)
   (bank-labels      :initform (make-array +cart-ws-max-banks+ :initial-element "")
                     :reader %cart-ws-bank-labels)
   (bank-pct-labels  :initform (make-array +cart-ws-max-banks+ :initial-element "")
                     :reader %cart-ws-bank-pct-labels)
   (bank-seg-counts  :initform (make-array +cart-ws-max-banks+ :element-type 'fixnum :initial-element 0)
                     :reader %cart-ws-bank-seg-counts)
   ;; Flattened bank*seg tables (+cart-ws-max-banks+ * +cart-ws-max-segs-per-bank+)
   (seg-starts       :initform (make-array (* +cart-ws-max-banks+ +cart-ws-max-segs-per-bank+)
                                           :element-type 'fixnum :initial-element 0)
                     :reader %cart-ws-seg-starts)
   (seg-sizes        :initform (make-array (* +cart-ws-max-banks+ +cart-ws-max-segs-per-bank+)
                                           :element-type 'fixnum :initial-element 0)
                     :reader %cart-ws-seg-sizes)
   (seg-colors       :initform (make-array (* +cart-ws-max-banks+ +cart-ws-max-segs-per-bank+)
                                           :element-type 'fixnum :initial-element #x1E2634FF)
                     :reader %cart-ws-seg-colors))
  (:default-initargs :focusable-p t :min-w 420 :min-h 260 :weight 1)
  (:documentation "Native Motif MAKE -> CART workspace combining starter scaffolds,
clickable Asset Outline, source write-back sync, and Visual ROM Bank Map with 0-B idle render."))

(defun %cart-ws-resolve-machine (ws)
  (or (cart-workspace-machine ws)
      (let ((app (cart-workspace-app ws)))
        (and app (fboundp 'gbc:studio-machine) (ignore-errors (gbc:studio-machine app))))
      (and (boundp 'gbc:*active-gbc-studio*)
           gbc:*active-gbc-studio*
           (fboundp 'gbc:studio-machine)
           (ignore-errors (gbc:studio-machine gbc:*active-gbc-studio*)))))

(defun %cart-ws-set-status (ws msg)
  (let ((text (or msg "")))
    (setf (%cart-ws-cached-status ws) text)
    (when (cart-workspace-on-status ws)
      (funcall (cart-workspace-on-status ws) text))
    (generix.ui:ui-invalidate ws)
    text))

(defun %cart-ws-rebuild-cache (ws)
  "Recompute outline rows and visual ROM bank map caches (called ONLY when dirty)."
  (let* ((m (%cart-ws-resolve-machine ws))
         (src (cart-workspace-source-text ws))
         (path (cart-workspace-source-path ws))
         (outline (if (and (stringp src) (plusp (length src)))
                      (chroma-parse-source-outline src :pathname path)
                      (chroma-outline-from-program *active-chroma-program*)))
         (row-ents (%cart-ws-row-entries ws))
         (row-bdg (%cart-ws-row-badges ws))
         (row-bcol (%cart-ws-row-badge-colors ws))
         (row-lbl (%cart-ws-row-labels ws))
         (rc 0))
    ;; Populate outline cache
    (dolist (e outline)
      (when (>= rc +cart-ws-max-rows+) (return))
      (let* ((kind (getf e :kind))
             (name (or (getf e :name) ""))
             (sum (or (getf e :summary) ""))
             (line (getf e :line)))
        (setf (aref row-ents rc) e
              (aref row-bdg rc) (%cart-ws-kind->badge kind)
              (aref row-bcol rc) (%cart-ws-kind->badge-color kind)
              (aref row-lbl rc) (let ((raw (if (and (integerp line) (plusp line))
                                               (format nil "~A L~D | ~A" name line sum)
                                               (format nil "~A  ~A" name sum))))
                                  (if (> (length raw) 38)
                                      (concatenate 'string (subseq raw 0 35) "...")
                                      raw))))
      (incf rc))
    (setf (%cart-ws-row-count ws) rc)
    (when (>= (%cart-ws-selected-index ws) rc)
      (setf (%cart-ws-selected-index ws) (max 0 (1- rc))))

    ;; Populate Visual ROM Bank Map cache (Track 2 via fboundp, else fallback)
    (let* ((bmap (if (fboundp 'chroma-compute-bank-map)
                     (ignore-errors (funcall 'chroma-compute-bank-map m :program *active-chroma-program*))
                     nil))
           (bmap (or bmap (%cart-ws-fallback-bank-map m *active-chroma-program*)))
           (banks (getf bmap :banks))
           (b-lbls (%cart-ws-bank-labels ws))
           (b-pcts (%cart-ws-bank-pct-labels ws))
           (b-scnt (%cart-ws-bank-seg-counts ws))
           (s-starts (%cart-ws-seg-starts ws))
           (s-sizes (%cart-ws-seg-sizes ws))
           (s-cols (%cart-ws-seg-colors ws))
           (bc 0))
      (dolist (bk banks)
        (when (>= bc +cart-ws-max-banks+) (return))
        (let ((bnum (or (getf bk :bank) bc))
              (used (or (getf bk :used) 0))
              (pct (or (getf bk :used-pct) 0))
              (segs (getf bk :segments))
              (sc 0)
              (base (* bc +cart-ws-max-segs-per-bank+)))
          (setf (aref b-lbls bc) (format nil "B~2,'0X" bnum)
                (aref b-pcts bc) (format nil "~3D% (~:D B)" (round pct) used))
          (dolist (sg segs)
            (when (>= sc +cart-ws-max-segs-per-bank+) (return))
            (let ((idx (+ base sc)))
              (setf (aref s-starts idx) (or (getf sg :start) 0)
                    (aref s-sizes idx) (or (getf sg :size) 0)
                    (aref s-cols idx) (%cart-ws-seg-color (getf sg :kind))))
            (incf sc))
          (setf (aref b-scnt bc) sc))
        (incf bc))
      (setf (%cart-ws-bank-count ws) bc
            (%cart-ws-cached-header ws)
            (format nil "CART WORKSPACE - ~A (~D assets)"
                    (if path (file-namestring (pathname path))
                        (if *active-chroma-program* (program-name *active-chroma-program*) "*scratch*"))
                    rc)
            (%cart-ws-cached-bank-hdr ws)
            (format nil "ROM BANK MAP (~D banks | ~:D / ~:D B)"
                    (or (getf bmap :bank-count) bc)
                    (or (getf bmap :used-bytes) 0)
                    (or (getf bmap :total-bytes) 0))
            (%cart-ws-dirty-p ws) nil)))
  ws)

(defmethod initialize-instance :after ((ws ui-chroma-cart-workspace) &key)
  (when (and (null (cart-workspace-source-text ws))
             (cart-workspace-source-path ws)
             (probe-file (cart-workspace-source-path ws)))
    (ignore-errors
      (with-open-file (in (cart-workspace-source-path ws) :external-format :utf-8)
        (let* ((buf (make-string (file-length in)))
               (n (read-sequence buf in)))
          (setf (cart-workspace-source-text ws) (if (= n (length buf)) buf (subseq buf 0 n)))))))
  (%cart-ws-rebuild-cache ws))

;; --- Top Bar Actions ---

(defun %cart-ws-action-new-scaffold (ws template-key)
  (cond
    ((fboundp 'chroma-generate-scaffold)
     (let ((src (funcall 'chroma-generate-scaffold template-key)))
       (setf (cart-workspace-source-text ws) src
             (%cart-ws-dirty-p ws) t)
       (%cart-ws-rebuild-cache ws)
       (when (and (cart-workspace-app ws) (fboundp 'gbc:gbc-studio-send-to-code))
         (ignore-errors
           (gbc:gbc-studio-send-to-code (cart-workspace-app ws) src
                                        :name (format nil "~A.chroma.lisp"
                                                      (string-downcase (symbol-name template-key))))))
       (%cart-ws-set-status ws (format nil "Generated ~A starter scaffold" template-key))
       src))
    (t
     (%cart-ws-set-status ws (format nil "Scaffold generator (~A) not loaded yet" template-key))
     nil)))

(defun %cart-ws-action-rebuild (ws)
  (let ((m (%cart-ws-resolve-machine ws))
        (src (cart-workspace-source-text ws)))
    (cond
      ((and (stringp src) (plusp (length src)))
       (let* ((*package* (find-package :generix.chroma))
              (forms (%read-chroma-forms-safe src))
              (prog-name nil))
         (dolist (f forms)
           (cond
             ((%head-named-p f "IN-PACKAGE") nil)
             ((%head-named-p f "DEFCHROMA-PROGRAM")
              (eval f)
              (setf prog-name (second f)))
             (t (eval f))))
         (when prog-name
           (let ((prog (if m
                           (chroma-compile-and-load prog-name :machine m :studio (cart-workspace-app ws))
                           (let ((p (%resolve-chroma-program prog-name :rebuild-if-builder t)))
                             (setf *active-chroma-program* p)
                             p))))
             (setf (%cart-ws-dirty-p ws) t)
             (%cart-ws-rebuild-cache ws)
             (%cart-ws-set-status ws (format nil "Rebuilt ~A (~:D B)"
                                             (program-name prog)
                                             (length (program-rom-octets prog))))
             prog))))
      ((and *active-chroma-program* m)
       (let ((prog (chroma-compile-and-load (program-name *active-chroma-program*)
                                            :machine m :studio (cart-workspace-app ws))))
         (setf (%cart-ws-dirty-p ws) t)
         (%cart-ws-rebuild-cache ws)
         (%cart-ws-set-status ws (format nil "Rebuilt active ~A" (program-name prog)))
         prog))
      (t
       (%cart-ws-set-status ws "No CHROMA source or active program to rebuild")
       nil))))

(defun %cart-ws-action-sync-src (ws)
  (let ((path (cart-workspace-source-path ws))
        (src (cart-workspace-source-text ws)))
    (cond
      ((and path (stringp src) (plusp (length src)))
       (ensure-directories-exist path)
       (let ((tmp (format nil "~A.tmp" (namestring path))))
         (with-open-file (out tmp :direction :output :if-exists :supersede :external-format :utf-8)
           (write-string src out))
         (rename-file tmp path))
       (%cart-ws-set-status ws (format nil "Synced source to ~A" (file-namestring (pathname path))))
       t)
      ((and (cart-workspace-app ws) (stringp src) (fboundp 'gbc:gbc-studio-send-to-code))
       (ignore-errors (gbc:gbc-studio-send-to-code (cart-workspace-app ws) src :name "*cart-source*"))
       (%cart-ws-set-status ws "Sent cart source to HACK -> CODE")
       t)
      (t
       (%cart-ws-set-status ws "No source file path set for SYNC->SRC")
       nil))))

;; --- Layout Metrics for UI-CHROMA-CART-WORKSPACE (0-B allocation) ---

(defun %cart-ws-button-rect (node idx)
  "Return (VALUES px py pw ph) for top-bar button IDX (0..4)."
  (declare (ignore node))
  (case idx
    (0 (values  10 22  92 18))   ; NEW:TRADER
    (1 (values 106 22  84 18))   ; NEW:SHMUP
    (2 (values 194 22  98 18))   ; NEW:TOPDOWN
    (3 (values 296 22 114 18))   ; REBUILD & RUN
    (4 (values 414 22  84 18))   ; SYNC->SRC
    (otherwise (values 0 0 0 0))))

(defun %cart-ws-pane-metrics (node)
  "Return (VALUES left-x left-w right-x right-w body-y body-h row-h)."
  (let* ((w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (inner-w (max 200 (- w 24)))
         (left-w (max 160 (floor (* inner-w 48) 100)))
         (right-x (+ 10 left-w 8))
         (right-w (max 120 (- w right-x 10)))
         (body-y 46)
         (body-h (max 80 (- h body-y 22))))
    (values 10 left-w right-x right-w body-y body-h 18)))

(defmethod generix.ui:ui-render ((node ui-chroma-cart-workspace) canvas theme root)
  (when (%cart-ws-dirty-p node)
    (%cart-ws-rebuild-cache node))
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (hi (generix.theme:bevel-ramp-hi cr))
         (lo (generix.theme:bevel-ramp-lo cr))
         (well (generix.theme:theme-well-base theme))
         (fg (generix.theme:theme-well-fg theme))
         (def-fg (generix.theme:theme-syn-def theme)))
    ;; Outer sunken well
    (generix.canvas:canvas-fill-bevel-rect canvas dx dy w h well hi lo :bevel 2 :sunken-p t)
    ;; Cached title header (0 B)
    (generix.canvas:canvas-draw-text
     canvas (%cart-ws-cached-header node) (+ dx 10) (+ dy 6) def-fg :font :mono-small)
    ;; Top bar action buttons (0..4)
    (dotimes (i 5)
      (multiple-value-bind (bx by bw bh) (%cart-ws-button-rect node i)
        (generix.canvas:canvas-fill-bevel-rect
         canvas (+ dx bx) (+ dy by) bw bh
         (if (= i 3) #x2C5848FF #x263242FF) hi lo :bevel 1)
        (generix.canvas:canvas-draw-text
         canvas (svref *%cart-ws-btn-labels* i) (+ dx bx 4) (+ dy by 4)
         (if (= i 3) #xD8FFE8FF #xD0DCF0FF) :font :mono-small)))
    ;; Split panes: Left Asset Outline | Right Visual ROM Bank Map
    (multiple-value-bind (lx lw rx rw by bh row-h) (%cart-ws-pane-metrics node)
      ;; Left pane: Asset Outline
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx lx) (+ dy by) lw bh #x141A24FF hi lo :bevel 1 :sunken-p t)
      (generix.canvas:canvas-draw-text
       canvas "ASSET OUTLINE" (+ dx lx 6) (+ dy by 4) #x98B0D0FF :font :mono-small)
      (let* ((rc (%cart-ws-row-count node))
             (sel (%cart-ws-selected-index node))
             (scroll (%cart-ws-scroll-offset node))
             (vis (max 1 (floor (- bh 22) row-h)))
             (bdgs (%cart-ws-row-badges node))
             (bcols (%cart-ws-row-badge-colors node))
             (lbls (%cart-ws-row-labels node)))
        (if (zerop rc)
            (generix.canvas:canvas-draw-text
             canvas "No assets - click NEW:* or load a .chroma.lisp"
             (+ dx lx 8) (+ dy by 24) #x68788CFF :font :mono-small)
            (dotimes (vi (min vis (max 0 (- rc scroll))))
              (let* ((idx (+ scroll vi))
                     (ry (+ dy by 20 (* vi row-h))))
                (when (= idx sel)
                  (generix.canvas:canvas-fill-rect
                   canvas (+ dx lx 2) ry (max 1 (- lw 4)) (- row-h 1) #x283E5AFF))
                (generix.canvas:canvas-draw-text
                 canvas (aref bdgs idx) (+ dx lx 6) (+ ry 3) (aref bcols idx) :font :mono-small)
                (generix.canvas:canvas-draw-text
                 canvas (aref lbls idx) (+ dx lx 46) (+ ry 3) fg :font :mono-small)))))

      ;; Right pane: Visual ROM Bank Map
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx rx) (+ dy by) rw bh #x141A24FF hi lo :bevel 1 :sunken-p t)
      (generix.canvas:canvas-draw-text
       canvas (%cart-ws-cached-bank-hdr node) (+ dx rx 6) (+ dy by 4) #x98B0D0FF :font :mono-small)
      ;; Color legend strip
      (dotimes (li 5)
        (let ((leg-x (+ dx rx 6 (* li 48)))
              (leg-y (+ dy by 18)))
          (when (< (+ leg-x 40) (+ dx rx rw))
            (generix.canvas:canvas-fill-rect
             canvas leg-x (+ leg-y 2) 8 8 (svref *%cart-ws-legend-colors* li))
            (generix.canvas:canvas-draw-text
             canvas (svref *%cart-ws-legend-labels* li) (+ leg-x 11) leg-y #xA8B8C8FF :font :mono-small))))
      ;; Per-bank 16 KiB segmented bars
      (let* ((bc (%cart-ws-bank-count node))
             (b-lbls (%cart-ws-bank-labels node))
             (b-pcts (%cart-ws-bank-pct-labels node))
             (b-scnt (%cart-ws-bank-seg-counts node))
             (s-starts (%cart-ws-seg-starts node))
             (s-sizes (%cart-ws-seg-sizes node))
             (s-cols (%cart-ws-seg-colors node))
             (bar-x (+ dx rx 36))
             (bar-w (max 40 (- rw 158)))
             (max-vis-banks (max 1 (floor (- bh 36) 22))))
        (dotimes (bi (min bc max-vis-banks))
          (let ((bar-y (+ dy by 36 (* bi 22))))
            (generix.canvas:canvas-draw-text
             canvas (aref b-lbls bi) (+ dx rx 6) (+ bar-y 2) #xC8D8E8FF :font :mono-small)
            (generix.canvas:canvas-fill-rect canvas bar-x bar-y bar-w 14 #x1E2634FF)
            (let ((sc (aref b-scnt bi))
                  (base (* bi +cart-ws-max-segs-per-bank+))
                  (cur-x 0))
              (dotimes (si sc)
                (let* ((idx (+ base si))
                       (st (aref s-starts idx))
                       (sz (aref s-sizes idx))
                       (col (aref s-cols idx)))
                  (declare (ignore st))
                  (when (plusp sz)
                    (let ((pw (max 1 (min (- bar-w cur-x) (floor (* sz bar-w) 16384)))))
                      (when (plusp pw)
                        (generix.canvas:canvas-fill-rect canvas (+ bar-x cur-x) (+ bar-y 1) pw 12 col)
                        (incf cur-x pw)))))))
            (generix.canvas:canvas-stroke-rect canvas bar-x bar-y bar-w 14 1 #x384658FF)
            (generix.canvas:canvas-draw-text
             canvas (aref b-pcts bi) (+ bar-x bar-w 6) (+ bar-y 2) #x98B0C8FF :font :mono-small)))))
    ;; Bottom status strip (0 B)
    (generix.canvas:canvas-draw-text
     canvas (%cart-ws-cached-status node) (+ dx 10) (+ dy h -16) #x80D8B8FF :font :mono-small)))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-cart-workspace) (button (eql 272)))
  (values :edit "Click scaffold/rebuild/sync button or an Asset Outline entry to jump to editor"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-cart-workspace) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; Check top-bar buttons 0..4
      (dotimes (i 5)
        (multiple-value-bind (bx by bw bh) (%cart-ws-button-rect node i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (case i
              (0 (%cart-ws-action-new-scaffold node :space-traders))
              (1 (%cart-ws-action-new-scaffold node :shmup))
              (2 (%cart-ws-action-new-scaffold node :topdown))
              (3 (%cart-ws-action-rebuild node))
              (4 (%cart-ws-action-sync-src node)))
            (return-from generix.ui:ui-handle-pointer t))))
      ;; Check Asset Outline rows
      (multiple-value-bind (lx0 lw rx rw by bh row-h) (%cart-ws-pane-metrics node)
        (declare (ignore rx rw))
        (when (and (<= lx0 lx) (< lx (+ lx0 lw))
                   (<= (+ by 20) ly) (< ly (+ by bh)))
          (let* ((vi (floor (- ly (+ by 20)) row-h))
                 (idx (+ (%cart-ws-scroll-offset node) vi)))
            (when (and (<= 0 idx) (< idx (%cart-ws-row-count node)))
              (let* ((entry (aref (%cart-ws-row-entries node) idx))
                     (target (chroma-open-outline-asset (cart-workspace-app node) entry
                                                        :source-text (cart-workspace-source-text node))))
                (setf (%cart-ws-selected-index node) idx
                      (%cart-ws-last-opened node) target)
                (%cart-ws-set-status node (format nil "Opened ~A -> ~A/~A"
                                                  (getf entry :name) (car target) (cdr target)))
                (return-from generix.ui:ui-handle-pointer t)))))))))
