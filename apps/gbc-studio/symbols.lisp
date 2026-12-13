;;;; Symbol Table Loaders & Address Resolution for Generix GBC Studio.
;;;;
;;;; Supports all three major Game Boy / Game Boy Color homebrew toolchains:
;;;;   - RGBDS / No$gmb `.sym`
;;;;   - GBDK / SDCC NoICE `.noi`
;;;;   - SDCC / ASlink `.map`

(in-package #:generix.gbc-studio)

;;; ---------------------------------------------------------------------------
;;; Symbol Table Representation
;;; ---------------------------------------------------------------------------

(defclass gbc-symbol-table ()
  ((entries    :initform (make-array 0 :adjustable t :fill-pointer 0)
               :reader %symtab-entries)
   (by-name    :initform (make-hash-table :test #'equal)
               :reader %symtab-by-name)
   (by-name-ci :initform (make-hash-table :test #'equalp)
               :reader %symtab-by-name-ci)
   (by-region  :initform (make-hash-table :test #'eq)
               :reader %symtab-by-region)
   (index-dirty-p :initform t :accessor %symtab-index-dirty-p)))

(defmethod print-object ((table gbc-symbol-table) stream)
  (print-unreadable-object (table stream :type t)
    (format stream "~D symbols" (symbol-table-count table))))

(defun %symbol-table-add (table sym)
  "Insert GBC-SYMBOL SYM into TABLE and invalidate sorted lookup indices."
  (let ((name (sym-name sym)))
    (vector-push-extend sym (%symtab-entries table))
    (unless (gethash name (%symtab-by-name table))
      (setf (gethash name (%symtab-by-name table)) sym))
    (unless (gethash name (%symtab-by-name-ci table))
      (setf (gethash name (%symtab-by-name-ci table)) sym))
    (setf (%symtab-index-dirty-p table) t)
    sym))

(defun make-symbol-table (&optional symbols)
  "Create a GBC-SYMBOL-TABLE, optionally populated with SYMBOLS (a sequence of GBC-SYMBOL)."
  (let ((table (make-instance 'gbc-symbol-table)))
    (when symbols
      (map nil (lambda (sym) (%symbol-table-add table sym)) symbols))
    table))

(defun symbol-table-count (table)
  "Return the number of symbols stored in TABLE (0 if TABLE is NIL)."
  (if table
      (length (%symtab-entries table))
      0))

(defun symbol-table-entries (table)
  "Return a fresh list of all GBC-SYMBOL objects in TABLE."
  (when table
    (coerce (%symtab-entries table) 'list)))

;;; ---------------------------------------------------------------------------
;;; Parsing Utilities (Pure Common Lisp)
;;; ---------------------------------------------------------------------------

(defun %whitespace-char-p (ch)
  (or (char= ch #\Space)
      (char= ch #\Tab)
      (char= ch #\Return)
      (char= ch #\Newline)))

(defun %trim-whitespace (str)
  (string-trim '(#\Space #\Tab #\Return #\Newline) str))

(defun %strip-comment (line &optional (comment-char #\;))
  (let ((pos (position comment-char line)))
    (%trim-whitespace (if pos (subseq line 0 pos) line))))

(defun %split-whitespace (str)
  "Split STR into a list of non-empty whitespace-delimited tokens."
  (let ((len (length str))
        (i 0)
        (tokens nil))
    (loop while (< i len) do
      (loop while (and (< i len) (%whitespace-char-p (char str i))) do (incf i))
      (when (< i len)
        (let ((start i))
          (loop while (and (< i len) (not (%whitespace-char-p (char str i)))) do (incf i))
          (push (subseq str start i) tokens))))
    (nreverse tokens)))

(defun %hex-digit-p (ch)
  (or (char<= #\0 ch #\9)
      (char<= #\a ch #\f)
      (char<= #\A ch #\F)))

(defun %decimal-digit-p (ch)
  (char<= #\0 ch #\9))

(defun %parse-hex (str &key (start 0) end)
  "Parse an unsigned hex integer with optional 0x/0X/$ prefix; return NIL if invalid."
  (let* ((end (or end (length str)))
         (s start))
    (cond
      ((and (<= (+ s 2) end)
            (char= (char str s) #\0)
            (or (char= (char str (1+ s)) #\x)
                (char= (char str (1+ s)) #\X)))
       (incf s 2))
      ((and (< s end) (char= (char str s) #\$))
       (incf s 1)))
    (when (and (< s end)
               (loop for i from s below end always (%hex-digit-p (char str i))))
      (parse-integer str :start s :end end :radix 16))))

(defun %parse-decimal (str &key (start 0) end)
  "Parse an unsigned decimal integer; return NIL if invalid."
  (let ((end (or end (length str))))
    (when (and (< start end)
               (loop for i from start below end always (%decimal-digit-p (char str i))))
      (parse-integer str :start start :end end :radix 10))))

(defun %string-prefix-p (prefix str &key (case-insensitive t))
  (let ((plen (length prefix)))
    (and (<= plen (length str))
         (if case-insensitive
             (string-equal prefix str :end2 plen)
             (string= prefix str :end2 plen)))))

(defun %parse-bank-addr (token)
  "Parse a BB:AAAA hex pair; return (VALUES bank address) or (VALUES NIL NIL)."
  (let ((colon (position #\: token)))
    (when (and colon (> colon 0) (< (1+ colon) (length token)))
      (let ((bank (%parse-hex token :start 0 :end colon))
            (addr (%parse-hex token :start (1+ colon))))
        (when (and bank addr)
          (values bank (logand addr #xFFFF)))))))

(defun %address-region (address)
  "Classify a 16-bit Game Boy CPU address into its memory map region."
  (let ((a (logand address #xFFFF)))
    (cond
      ((<= #x0000 a #x3FFF) :rom0)
      ((<= #x4000 a #x7FFF) :romx)
      ((<= #x8000 a #x9FFF) :vram)
      ((<= #xA000 a #xBFFF) :sram)
      ((<= #xC000 a #xCFFF) :wram0)
      ((<= #xD000 a #xDFFF) :wramx)
      ((<= #xE000 a #xFDFF) :echo)
      ((<= #xFE00 a #xFE9F) :oam)
      ((<= #xFEA0 a #xFEFF) :unusable)
      ((<= #xFF00 a #xFF7F) :io)
      ((<= #xFF80 a #xFFFE) :hram)
      (t :ie))))

(defun %banked-address-p (address)
  "True for Game Boy banked windows: ROMX ($4000-$7FFF) and WRAMX ($D000-$DFFF)."
  (let ((a (logand address #xFFFF)))
    (or (<= #x4000 a #x7FFF)
        (<= #xD000 a #xDFFF))))

(defun %infer-kind-from-address (address name &optional default-kind)
  (let ((a (logand address #xFFFF)))
    (cond
      ((<= #xFF00 a #xFF7F) :io)
      ((<= #xFF80 a #xFFFE) :hram)
      ((= a #xFFFF) :io)
      ((<= #xFE00 a #xFE9F) :oam)
      ((<= #x8000 a #x9FFF) :vram)
      ((or (<= #xA000 a #xBFFF) (<= #xC000 a #xDFFF)) :data)
      ((and (plusp (length name))
            (or (char= (char name 0) #\.)
                (position #\. name)))
       :local)
      (t (or default-kind :label)))))

;;; ---------------------------------------------------------------------------
;;; Format 1: RGBDS / No$gmb `.sym` Parser
;;; ---------------------------------------------------------------------------

(defun %nogmb-annotation-token-p (name)
  "True for No$gmb data-length directives such as .byt:0010, .wrd:0004, .asc:0008."
  (and (>= (length name) 5)
       (char= (char name 0) #\.)
       (position #\: name)))

(defun parse-sym-stream (stream &optional (table (make-symbol-table)))
  "Parse an RGBDS / No$gmb .sym stream into TABLE (creating one if omitted).
Supports `BB:AAAA SymbolName`, local `.label` / `Parent.child` labels, `;` comments,
and optional `[labels]` / `[comments]` / `[definitions]` section headers."
  (let ((section :labels))
    (loop for raw-line = (read-line stream nil nil)
          while raw-line
          do (let ((line (%strip-comment raw-line #\;)))
               (cond
                 ((zerop (length line)) nil)
                 ;; Optional bracketed section header: [labels], [definitions], [comments], etc.
                 ((and (char= (char line 0) #\[)
                       (char= (char line (1- (length line))) #\]))
                  (let ((sec-name (%trim-whitespace (subseq line 1 (1- (length line))))))
                    (setf section
                          (cond
                            ((string-equal sec-name "labels") :labels)
                            ((string-equal sec-name "definitions") :definitions)
                            (t :other)))))
                 ((eq section :labels)
                  (let ((tokens (%split-whitespace line)))
                    (when (>= (length tokens) 2)
                      (let ((loc (first tokens))
                            (name (second tokens)))
                        (unless (%nogmb-annotation-token-p name)
                          (multiple-value-bind (bank addr) (%parse-bank-addr loc)
                            (cond
                              ((and bank addr)
                               (%symbol-table-add
                                table
                                (make-instance 'gbc-symbol
                                               :name name
                                               :bank bank
                                               :address addr
                                               :kind (%infer-kind-from-address addr name :label))))
                              (t
                               (let ((plain-addr (%parse-hex loc)))
                                 (when plain-addr
                                   (let ((a (logand plain-addr #xFFFF)))
                                     (%symbol-table-add
                                      table
                                      (make-instance 'gbc-symbol
                                                     :name name
                                                     :bank (if (<= #x0000 a #x3FFF) 0 -1)
                                                     :address a
                                                     :kind (%infer-kind-from-address a name :label))))))))))))))
                 (t nil)))))
  table)

;;; ---------------------------------------------------------------------------
;;; Format 2: GBDK / SDCC NoICE `.noi` Parser
;;; ---------------------------------------------------------------------------

(defun %parse-sdcc-line-symbol (name)
  "If NAME is an SDCC C-line debug label like C$main.c$42$1_0$1, return (VALUES file line)."
  (when (and (>= (length name) 4)
             (char= (char name 0) #\C)
             (char= (char name 1) #\$))
    (let ((p1 (position #\$ name :start 2)))
      (when p1
        (let* ((p2 (position #\$ name :start (1+ p1)))
               (file (subseq name 2 p1))
               (line-str (subseq name (1+ p1) p2))
               (line-num (%parse-decimal line-str)))
          (when (and (plusp (length file)) line-num)
            (values file line-num)))))))

(defun %noi-bank-symbol-target (name)
  "If NAME is a GBDK bank constant (`b_foo` or `___bank_foo`), return the target symbol name `_foo`."
  (cond
    ((and (> (length name) 2) (%string-prefix-p "b_" name :case-insensitive nil))
     (concatenate 'string "_" (subseq name 2)))
    ((and (> (length name) 8) (%string-prefix-p "___bank_" name :case-insensitive nil))
     (concatenate 'string "_" (subseq name 8)))
    (t nil)))

(defun parse-noi-stream (stream &optional (table (make-symbol-table)))
  "Parse a GBDK / SDCC NoICE .noi stream into TABLE (creating one if omitted).
Handles `DEF _main 0x0150`, banked `DEF _foo 0x024000` (high byte(s) > 0 encode bank),
`DEF b_foo 0x0002` bank constants, and `FILE` source hints while ignoring `LOAD`."
  (let ((current-file nil)
        (bank-hints (make-hash-table :test #'equal))
        (pending-syms nil))
    (loop for raw-line = (read-line stream nil nil)
          while raw-line
          do (let* ((line (%strip-comment raw-line #\;))
                    (tokens (%split-whitespace line)))
               (when tokens
                 (let ((cmd (first tokens)))
                   (cond
                     ((string-equal cmd "FILE")
                      (when (>= (length tokens) 2)
                        (setf current-file (second tokens))))
                     ((string-equal cmd "LOAD")
                      nil)
                     ((string-equal cmd "DEF")
                      (when (>= (length tokens) 3)
                        (let* ((name (second tokens))
                               (val (%parse-hex (third tokens))))
                          (when val
                            (let ((addr (logand val #xFFFF))
                                  (high (ash val -16))
                                  (bank-target (%noi-bank-symbol-target name)))
                              (cond
                                ;; Bank constant such as `DEF b_foo 0x0002`
                                (bank-target
                                 (setf (gethash bank-target bank-hints) val)
                                 (push (list name -1 addr :bank current-file nil) pending-syms))
                                ;; Linker length / absolute constants (not memory addresses)
                                ((or (string= name ".__.ABS.")
                                     (%string-prefix-p "l__" name :case-insensitive nil)
                                     (%string-prefix-p "a__" name :case-insensitive nil))
                                 (push (list name -1 addr :const current-file nil) pending-syms))
                                ;; SDCC C-source line marker `C$file.c$line$...`
                                ((and (>= (length name) 2)
                                      (or (and (char= (char name 0) #\C) (char= (char name 1) #\$))
                                          (and (char= (char name 0) #\A) (char= (char name 1) #\$))))
                                 (multiple-value-bind (sf sl) (%parse-sdcc-line-symbol name)
                                   (let ((bank (cond ((> high 0) high)
                                                     ((<= #x0000 addr #x3FFF) 0)
                                                     (t -1))))
                                     (push (list name bank addr :line (or sf current-file) sl)
                                           pending-syms))))
                                ;; Regular symbol (code, data, banked function, section start)
                                (t
                                 (let ((bank (cond
                                               ((> high 0) high)
                                               ((<= #x0000 addr #x3FFF) 0)
                                               (t -1)))
                                       (kind (%infer-kind-from-address addr name :code)))
                                   (push (list name bank addr kind current-file nil)
                                         pending-syms)))))))))
                     (t nil))))))
    ;; Emit in original order, applying b_<sym> bank hints to any unbanked ROMX symbol.
    (dolist (entry (nreverse pending-syms))
      (destructuring-bind (name bank addr kind src-file src-line) entry
        (when (and (< bank 0) (<= #x4000 addr #x7FFF))
          (let ((hint (gethash name bank-hints)))
            (when (and hint (>= hint 0))
              (setf bank hint))))
        (%symbol-table-add
         table
         (make-instance 'gbc-symbol
                        :name name
                        :bank bank
                        :address addr
                        :kind kind
                        :source-file src-file
                        :source-line src-line)))))
  table)

;;; ---------------------------------------------------------------------------
;;; Format 3: SDCC / ASlink `.map` Parser
;;; ---------------------------------------------------------------------------

(defun %parse-map-area-header (area-name)
  "Given an ASlink area name such as `_CODE`, `_CODE_2`, `_DATA`, `_BSS`, `_HRAM`,
return (VALUES bank kind)."
  (labels ((trailing-bank (prefix)
             (when (%string-prefix-p prefix area-name :case-insensitive t)
               (%parse-decimal area-name :start (length prefix)))))
    (let ((code-bank (or (trailing-bank "_CODE_")
                         (trailing-bank "CODE_")))
          (lit-bank (or (trailing-bank "_LIT_")
                        (trailing-bank "_CONST_")))
          (data-bank (or (trailing-bank "_DATA_")
                         (trailing-bank "_BSS_"))))
      (cond
        (code-bank (values code-bank :code))
        (lit-bank (values lit-bank :data))
        (data-bank (values data-bank :data))
        ((or (string-equal area-name "_CODE")
             (string-equal area-name "CODE")
             (string-equal area-name "_HOME")
             (string-equal area-name "_HEADER")
             (%string-prefix-p "_GSINIT" area-name :case-insensitive t))
         (values 0 :code))
        ((string-equal area-name "_HRAM")
         (values -1 :hram))
        ((or (string-equal area-name "_DATA")
             (string-equal area-name "_BSS")
             (string-equal area-name "_INITIALIZED")
             (string-equal area-name "_INITIALIZER")
             (string-equal area-name "_DSEG")
             (string-equal area-name "_HEAP")
             (string-equal area-name "_OAM"))
         (values -1 :data))
        (t
         (values -1 :label))))))

(defun %map-area-header-line-p (tokens)
  "True when TOKENS represent an ASlink area header like `_CODE_2 00024000 00000320 ...`."
  (and (>= (length tokens) 2)
       (let ((first (first tokens))
             (second (second tokens)))
         (and (plusp (length first))
              (or (char= (char first 0) #\_)
                  (string-equal first "CODE")
                  (string-equal first "HOME")
                  (string-equal first "DATA")
                  (string-equal first "BSS")
                  (string-equal first "HRAM")
                  (%string-prefix-p "CODE_" first :case-insensitive t))
              (not (%parse-hex first))
              (not (null (%parse-hex second)))))))

(defun %map-section-stop-line-p (trimmed)
  (or (%string-prefix-p "Files Linked" trimmed :case-insensitive t)
      (%string-prefix-p "Libraries Linked" trimmed :case-insensitive t)
      (%string-prefix-p "Base Directory" trimmed :case-insensitive t)
      (%string-prefix-p "User Base Address" trimmed :case-insensitive t)
      (%string-prefix-p "ASxxxx Linker" trimmed :case-insensitive t)
      (%string-prefix-p "Hexadecimal" trimmed :case-insensitive t)
      (search ".ABS." trimmed)))

(defun %map-skip-row-token-p (name)
  (or (string= name "=")
      (string-equal name "Global")
      (string-equal name "bytes")
      (string-equal name "Addr")
      (every (lambda (ch) (char= ch #\-)) name)))

(defun parse-map-stream (stream &optional (table (make-symbol-table)))
  "Parse an SDCC / ASlink .map stream into TABLE (creating one if omitted).
Extracts symbols from `_CODE`, `_CODE_<N>`, `_DATA`, `_BSS`, `_HOME`, `_HRAM`, etc.,
deriving bank numbers from `_CODE_<N>` section headers and/or upper address bytes."
  (let ((in-area nil)
        (current-bank -1)
        (current-kind :label))
    (loop for raw-line = (read-line stream nil nil)
          while raw-line
          do (let* ((trimmed (%trim-whitespace raw-line))
                    (tokens (%split-whitespace trimmed)))
               (cond
                 ((null tokens) nil)
                 ((%map-section-stop-line-p trimmed)
                  (setf in-area nil
                        current-bank -1
                        current-kind :label))
                 ((or (string-equal (first tokens) "Area")
                      (string-equal (first tokens) "Value")
                      (every (lambda (ch) (char= ch #\-)) (first tokens)))
                  nil)
                 ((%map-area-header-line-p tokens)
                  (multiple-value-bind (bank kind) (%parse-map-area-header (first tokens))
                    (setf in-area t
                          current-bank bank
                          current-kind kind)))
                 ((and in-area (>= (length tokens) 2))
                  (let ((addr-tok (first tokens))
                        (sym-name (second tokens))
                        (mod-name (third tokens)))
                    (unless (%map-skip-row-token-p sym-name)
                      (multiple-value-bind (tok-bank tok-addr) (%parse-bank-addr addr-tok)
                        (let* ((raw-val (unless tok-addr (%parse-hex addr-tok)))
                               (addr (cond (tok-addr tok-addr)
                                           (raw-val (logand raw-val #xFFFF))
                                           (t nil)))
                               (high (if raw-val (ash raw-val -16) 0)))
                          (when addr
                            (let* ((bank (cond
                                           (tok-bank tok-bank)
                                           ((> high 0) high)
                                           ((>= current-bank 0) current-bank)
                                           ((<= #x0000 addr #x3FFF) 0)
                                           (t -1)))
                                   (kind (cond
                                           ((or (string= sym-name ".__.ABS.")
                                                (%string-prefix-p "l__" sym-name :case-insensitive nil))
                                            :const)
                                           ((and (>= (length sym-name) 2)
                                                 (or (and (char= (char sym-name 0) #\C)
                                                          (char= (char sym-name 1) #\$))
                                                     (and (char= (char sym-name 0) #\A)
                                                          (char= (char sym-name 1) #\$))))
                                            :line)
                                           ((eq current-kind :code) :code)
                                           ((member current-kind '(:data :hram)) current-kind)
                                           (t (%infer-kind-from-address addr sym-name :label)))))
                              (%symbol-table-add
                               table
                               (make-instance 'gbc-symbol
                                              :name sym-name
                                              :bank bank
                                              :address addr
                                              :kind kind
                                              :source-file mod-name)))))))))
                 (t nil)))))
  table)

;;; ---------------------------------------------------------------------------
;;; Auto-Detection, File Loading & Auto-Discovery
;;; ---------------------------------------------------------------------------

(defun %sniff-symbol-format (content)
  "Inspect CONTENT text to identify :NOI, :MAP, or :SYM format."
  (with-input-from-string (in content)
    (loop for raw-line = (read-line in nil nil)
          for seen from 0 below 120
          while raw-line
          do (let* ((trimmed (%trim-whitespace raw-line))
                    (tokens (%split-whitespace (%strip-comment trimmed #\;))))
               (when tokens
                 (let ((t0 (first tokens)))
                   (cond
                     ((or (string-equal t0 "DEF")
                          (string-equal t0 "LOAD")
                          (string-equal t0 "FILE"))
                      (return-from %sniff-symbol-format :noi))
                     ((or (%string-prefix-p "ASxxxx Linker" trimmed :case-insensitive t)
                          (and (string-equal t0 "Area")
                               (>= (length tokens) 3)
                               (string-equal (second tokens) "Addr"))
                          (%map-area-header-line-p tokens))
                      (return-from %sniff-symbol-format :map))
                     ((or (string-equal trimmed "[labels]")
                          (multiple-value-bind (b a) (%parse-bank-addr t0)
                            (and b a (>= (length tokens) 2))))
                      (return-from %sniff-symbol-format :sym))))))))
  :sym)

(defun %read-file-string (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (with-output-to-string (out)
      (let ((buf (make-string 4096)))
        (loop for n = (read-sequence buf in)
              while (plusp n)
              do (write-string buf out :end n))))))

(defun load-symbol-file (path)
  "Load a Game Boy symbol file from PATH, auto-detecting RGBDS (.sym), GBDK (.noi),
or SDCC/ASlink (.map) by file extension or content sniffing. Returns a GBC-SYMBOL-TABLE."
  (let* ((p (pathname path))
         (ext (pathname-type p))
         (kind (cond
                 ((and ext (string-equal ext "sym")) :sym)
                 ((and ext (string-equal ext "noi")) :noi)
                 ((and ext (string-equal ext "map")) :map)
                 (t nil))))
    (if kind
        (with-open-file (in p :direction :input :external-format :utf-8)
          (ecase kind
            (:sym (parse-sym-stream in))
            (:noi (parse-noi-stream in))
            (:map (parse-map-stream in))))
        (let* ((content (%read-file-string p))
               (detected (%sniff-symbol-format content)))
          (with-input-from-string (in content)
            (ecase detected
              (:sym (parse-sym-stream in))
              (:noi (parse-noi-stream in))
              (:map (parse-map-stream in))))))))

(defun auto-discover-symbol-file (rom-path)
  "Given a ROM path (e.g. foo.gbc or foo.gb), check sibling foo.sym, foo.noi, foo.map
in that priority order and return the first existing pathname, or NIL."
  (when rom-path
    (let ((base (pathname rom-path)))
      (dolist (ext '("sym" "noi" "map") nil)
        (let* ((cand (make-pathname :type ext :defaults base))
               (found (probe-file cand)))
          (when found
            (return found)))))))

;;; ---------------------------------------------------------------------------
;;; Resolution, Formatting, Search & Memory Value Reads
;;; ---------------------------------------------------------------------------

(defun resolve-symbol-by-name (table name)
  "Resolve NAME in TABLE (case-sensitive first, then case-insensitive fallback).
Returns a GBC-SYMBOL or NIL."
  (when (and table name)
    (let ((key (if (stringp name) name (string name))))
      (or (gethash key (%symtab-by-name table))
          (gethash key (%symtab-by-name-ci table))))))

(defun %addressable-symbol-p (sym)
  (not (member (sym-kind sym) '(:const :bank :line))))

(defun %sym-tie-priority (sym)
  "Lower number means preferred when multiple symbols share an address."
  (case (sym-kind sym)
    ((:code :label :data :io :hram :vram :oam) 0)
    (:local 1)
    (otherwise 2)))

(defun %ensure-region-index (table)
  "Lazily build per-region vectors sorted by (address asc, priority asc, bank asc, name asc)."
  (when (%symtab-index-dirty-p table)
    (let ((by-reg (%symtab-by-region table)))
      (clrhash by-reg)
      (loop for sym across (%symtab-entries table)
            when (%addressable-symbol-p sym)
            do (let ((reg (%address-region (sym-address sym))))
                 (push sym (gethash reg by-reg))))
      (maphash
       (lambda (reg syms)
         (let ((sorted
                 (sort syms
                       (lambda (a b)
                         (cond
                           ((/= (sym-address a) (sym-address b))
                            (< (sym-address a) (sym-address b)))
                           ((/= (%sym-tie-priority a) (%sym-tie-priority b))
                            (< (%sym-tie-priority a) (%sym-tie-priority b)))
                           ((/= (sym-bank a) (sym-bank b))
                            (< (sym-bank a) (sym-bank b)))
                           (t (string-lessp (sym-name a) (sym-name b))))))))
           (setf (gethash reg by-reg) (coerce sorted 'simple-vector))))
       by-reg)
      (setf (%symtab-index-dirty-p table) nil))))

(defun %upper-bound-address (vec addr)
  "Return the largest index I in sorted VEC with (sym-address (svref VEC I)) <= ADDR, or NIL."
  (let ((lo 0)
        (hi (1- (length vec)))
        (ans nil))
    (loop while (<= lo hi) do
      (let* ((mid (ash (+ lo hi) -1))
             (maddr (sym-address (svref vec mid))))
        (if (<= maddr addr)
            (setf ans mid lo (1+ mid))
            (setf hi (1- mid)))))
    ans))

(defun resolve-address (table address &key bank)
  "Resolve ADDRESS in TABLE (optionally scoped to BANK for banked regions $4000-$7FFF
and $D000-$DFFF; bank-independent for $0000-$3FFF, $8000-$CFFF, $FE00-$FFFF).
Returns (VALUES gbc-symbol offset) for exact or nearest preceding symbol, or (VALUES NIL 0)."
  (when (or (null table) (zerop (symbol-table-count table)))
    (return-from resolve-address (values nil 0)))
  (%ensure-region-index table)
  (let* ((addr (logand address #xFFFF))
         (reg (%address-region addr))
         (vec (gethash reg (%symtab-by-region table))))
    (unless (and vec (plusp (length vec)))
      (return-from resolve-address (values nil 0)))
    (let ((idx (%upper-bound-address vec addr)))
      (unless idx
        (return-from resolve-address (values nil 0)))
      (let* ((banked-p (%banked-address-p addr))
             (filter-bank-p (and banked-p bank (>= bank 0)))
             (best nil)
             (best-addr -1)
             (best-rank 99))
        ;; Walk backwards from idx; stop as soon as we drop below a matched address.
        (loop for i from idx downto 0
              for sym = (svref vec i)
              for sa = (sym-address sym)
              do (when (and best (< sa best-addr))
                   (return))
                 (let ((sb (sym-bank sym)))
                   (when (or (not filter-bank-p)
                             (= sb bank)
                             (< sb 0))
                     (let ((rank (+ (cond
                                      ((and bank (>= bank 0) (= sb bank)) 0)
                                      ((< sb 0) 2)
                                      (t 1))
                                    (* 4 (%sym-tie-priority sym)))))
                       (when (or (null best)
                                 (> sa best-addr)
                                 (< rank best-rank))
                         (setf best sym
                               best-addr sa
                               best-rank rank))))))
        (if best
            (values best (- addr best-addr))
            (values nil 0))))))

(defun format-address-with-symbol (table address &key bank)
  "Format ADDRESS with symbol information when resolved in TABLE, e.g.
`_update_player+$04 ($02:4124)` or `MainLoop ($00:0150)`, or `$4124` when unresolved."
  (let ((addr (logand address #xFFFF)))
    (multiple-value-bind (sym offset) (resolve-address table addr :bank bank)
      (if sym
          (let* ((eff-bank (cond
                             ((and (%banked-address-p addr) bank (>= bank 0)) bank)
                             ((>= (sym-bank sym) 0) (sym-bank sym))
                             ((and bank (>= bank 0)) bank)
                             (t nil)))
                 (addr-str (if eff-bank
                               (format nil "$~2,'0X:~4,'0X" eff-bank addr)
                               (format nil "$~4,'0X" addr))))
            (cond
              ((zerop offset)
               (format nil "~A (~A)" (sym-name sym) addr-str))
              ((< offset #x100)
               (format nil "~A+$~2,'0X (~A)" (sym-name sym) offset addr-str))
              (t
               (format nil "~A+$~X (~A)" (sym-name sym) offset addr-str))))
          (format nil "$~4,'0X" addr)))))

(defun search-symbols (table query &key (limit 50))
  "Case-insensitive substring search over TABLE, sorted by relevance
(exact match, then prefix match, then address ascending). Returns up to LIMIT symbols."
  (when table
    (let* ((q (string-downcase (or query "")))
           (qlen (length q))
           (matches nil))
      (loop for sym across (%symtab-entries table)
            do (let* ((sname (sym-name sym))
                      (pos (if (zerop qlen)
                               0
                               (search q (string-downcase sname)))))
                 (when pos
                   (let ((tier (cond
                                 ((zerop qlen) 2)
                                 ((and (zerop pos) (= (length sname) qlen)) 0)
                                 ((zerop pos) 1)
                                 (t 2))))
                     (push (cons tier sym) matches)))))
      (setf matches
            (sort matches
                  (lambda (a b)
                    (let ((ta (car a)) (tb (car b))
                          (sa (cdr a)) (sb (cdr b)))
                      (cond
                        ((/= ta tb) (< ta tb))
                        ((/= (sym-address sa) (sym-address sb))
                         (< (sym-address sa) (sym-address sb)))
                        ((/= (sym-bank sa) (sym-bank sb))
                         (< (sym-bank sa) (sym-bank sb)))
                        (t (string-lessp (sym-name sa) (sym-name sb))))))))
      (let ((result (mapcar #'cdr matches)))
        (if (and limit (>= limit 0) (> (length result) limit))
            (subseq result 0 limit)
            result)))))

(defun read-symbol-value (machine symbol-or-name &key (type :u8))
  "Read the value of SYMBOL-OR-NAME (a GBC-SYMBOL, symbol name string, or integer address)
from MACHINE as :U8, :S8, :U16, or :S16 (little-endian)."
  (let ((addr
          (cond
            ((typep symbol-or-name 'gbc-symbol)
             (sym-address symbol-or-name))
            ((integerp symbol-or-name)
             (logand symbol-or-name #xFFFF))
            (t
             (let* ((table (gbc-symbol-table machine))
                    (sym (resolve-symbol-by-name table symbol-or-name)))
               (unless sym
                 (error "Symbol ~S not found in machine symbol table." symbol-or-name))
               (sym-address sym))))))
    (ecase type
      (:u8 (gbc-read-u8 machine addr))
      (:s8 (let ((v (gbc-read-u8 machine addr)))
             (if (>= v #x80) (- v #x100) v)))
      (:u16 (gbc-read-u16 machine addr))
      (:s16 (let ((v (gbc-read-u16 machine addr)))
              (if (>= v #x8000) (- v #x10000) v))))))
