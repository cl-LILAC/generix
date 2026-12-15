;;;; Per-ROM Session Persistence, Bookmarks & VRAM Provenance MCP Tool (#41)
;;;; for CHROMA Wave 7 Track 4.
;;;;
;;;; Provides:
;;;;   - *CHROMA-SESSION-DIR* & CHROMA-SESSION-PATH-FOR-ROM (sidecar .chroma-session.sexp
;;;;     next to writable ROM paths, or CRC32+title fallback under *CHROMA-SESSION-DIR*)
;;;;   - Bookmarks CRUD: CHROMA-ADD-BOOKMARK, CHROMA-LIST-BOOKMARKS, CHROMA-REMOVE-BOOKMARK
;;;;   - Atomic S-expression session save/load: CHROMA-SAVE-STUDIO-SESSION and
;;;;     CHROMA-LOAD-STUDIO-SESSION (symbols, patches, DATA table schemas, bookmarks)
;;;;     using atomic .tmp + RENAME-FILE and safe (*READ-EVAL* NIL) parsing
;;;;   - MCP Tool #41 `chroma_vram_provenance` (REGISTER-CHROMA-PROVENANCE-MCP-TOOLS /
;;;;     UNREGISTER-CHROMA-PROVENANCE-MCP-TOOLS, auto-registered at file load time)

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Session Directory & Per-ROM Sidecar Path Resolution
;;; ---------------------------------------------------------------------------

(defvar *chroma-session-dir* nil
  "Optional override directory for CHROMA Studio session files.
When NIL, defaults to $XDG_DATA_HOME/generix/chroma-sessions/
(or ~/.local/share/generix/chroma-sessions/).")

(defun %ss-resolve-session-dir ()
  "Return the resolved directory pathname for non-sidecar CHROMA session files."
  (if *chroma-session-dir*
      (uiop:ensure-directory-pathname *chroma-session-dir*)
      (let* ((xdg (ignore-errors (sb-posix:getenv "XDG_DATA_HOME")))
             (base (if (and (stringp xdg) (plusp (length xdg)))
                       (uiop:ensure-directory-pathname xdg)
                       (merge-pathnames #P".local/share/" (user-homedir-pathname)))))
        (merge-pathnames #P"generix/chroma-sessions/" base))))

(defun %ss-sanitize-slug (raw &optional (fallback "untitled"))
  "Sanitize RAW into a safe lowercase filename slug (alnum, '-', '_')."
  (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline)
                         (cond ((stringp raw) raw)
                               ((symbolp raw) (symbol-name raw))
                               (t ""))))
         (clean (with-output-to-string (out)
                  (loop for ch across s
                        for count from 0 below 32
                        do (cond
                             ((or (alpha-char-p ch) (digit-char-p ch)
                                  (char= ch #\-) (char= ch #\_))
                              (write-char (char-downcase ch) out))
                             ((or (char= ch #\Space) (char= ch #\.))
                              (write-char #\- out)))))))
    (let ((trimmed (string-trim '(#\- #\_) clean)))
      (if (plusp (length trimmed)) trimmed fallback))))

(defun %ss-dir-writable-p (dir-pathname)
  "True when DIR-PATHNAME exists and is writable by the current user."
  (when dir-pathname
    (handler-case
        (let* ((dir (uiop:ensure-directory-pathname dir-pathname))
               (native (sb-ext:native-namestring dir)))
          (and (probe-file dir)
               (zerop (sb-posix:access native sb-posix:w-ok))))
      (error () nil))))

(defun chroma-session-path-for-rom (rom-path &key rom-crc32 rom-title)
  "Compute the `.chroma-session.sexp` pathname for a ROM.
When ROM-PATH is a non-empty string or pathname whose parent directory is
writable, returns the sidecar pathname `<rom-path>.chroma-session.sexp`.
Otherwise (in-memory ROM or read-only directory), returns a deterministic
pathname under *CHROMA-SESSION-DIR* keyed by sanitized title + CRC32 hex."
  (let* ((has-path-p (and rom-path
                          (or (pathnamep rom-path)
                              (and (stringp rom-path) (plusp (length rom-path))))))
         (rp (when has-path-p (pathname rom-path)))
         (parent (when rp (make-pathname :name nil :type nil :defaults rp))))
    (if (and rp (%ss-dir-writable-p parent))
        (pathname (concatenate 'string (namestring rp) ".chroma-session.sexp"))
        (let* ((slug (%ss-sanitize-slug
                      (or (and (stringp rom-title) (plusp (length rom-title)) rom-title)
                          (and rp (pathname-name rp))
                          "untitled")))
               (crc (logand (if (integerp rom-crc32) rom-crc32 0) #xFFFFFFFF))
               (fname (format nil "~A-~8,'0X.chroma-session.sexp" slug crc)))
          (merge-pathnames fname (%ss-resolve-session-dir))))))

;;; ---------------------------------------------------------------------------
;;; 2. Per-App / Per-Machine Bookmarks CRUD
;;; ---------------------------------------------------------------------------

(defvar *%chroma-bookmarks-store*
  (make-hash-table :test #'eq :weakness :key)
  "Fallback weak bookmark store keyed by GBC-STUDIO-APP or GBC-MACHINE.")

(defun %ss-get-bookmarks-raw (target)
  (cond
    ((null target) nil)
    ((and (typep target 'gbc:gbc-studio-app)
          (fboundp 'gbc:studio-bookmarks))
     (funcall 'gbc:studio-bookmarks target))
    (t
     (gethash target *%chroma-bookmarks-store*))))

(defun %ss-set-bookmarks-raw (target entries)
  (cond
    ((null target) entries)
    ((and (typep target 'gbc:gbc-studio-app)
          (fboundp '(setf gbc:studio-bookmarks)))
     (funcall #'(setf gbc:studio-bookmarks) entries target))
    (t
     (setf (gethash target *%chroma-bookmarks-store*) entries))))

(defun %ss-sort-bookmarks (entries)
  (sort (copy-list entries)
        (lambda (a b)
          (let ((aa (or (getf a :address) 0))
                (ab (or (getf b :address) 0)))
            (if (/= aa ab)
                (< aa ab)
                (< (or (getf a :bank) -1)
                   (or (getf b :bank) -1)))))))

(defun chroma-add-bookmark (target address &key (bank -1) label note)
  "Add or update a bookmark plist `(:address ADDR :bank BANK :label LABEL :note NOTE)`
on TARGET (a GBC-STUDIO-APP or GBC-MACHINE) and return the bookmark plist."
  (unless target
    (error 'chroma-error :format-control "CHROMA-ADD-BOOKMARK requires a target app or machine."))
  (let* ((addr (logand address #xFFFF))
         (eff-bank (if (integerp bank) bank -1))
         (eff-label (if (and (stringp label) (plusp (length label)))
                        label
                        (if (and label (symbolp label))
                            (symbol-name label)
                            (format nil "$~4,'0X" addr))))
         (eff-note (if (stringp note) note (if note (princ-to-string note) "")))
         (bm (list :address addr
                   :bank eff-bank
                   :label eff-label
                   :note eff-note))
         (existing (%ss-get-bookmarks-raw target))
         (filtered (remove-if (lambda (e)
                                (and (= (or (getf e :address) -1) addr)
                                     (= (or (getf e :bank) -1) eff-bank)))
                              existing))
         (updated (%ss-sort-bookmarks (cons bm filtered))))
    (%ss-set-bookmarks-raw target updated)
    bm))

(defun chroma-list-bookmarks (target)
  "Return a sorted list of bookmark plists stored on TARGET (sorted by :ADDRESS, then :BANK)."
  (%ss-sort-bookmarks (%ss-get-bookmarks-raw target)))

(defun chroma-remove-bookmark (target address &key (bank -1))
  "Remove a bookmark at ADDRESS (and BANK when >= 0) from TARGET. Returns T if removed, NIL otherwise."
  (unless target
    (return-from chroma-remove-bookmark nil))
  (let* ((addr (logand address #xFFFF))
         (eff-bank (if (integerp bank) bank -1))
         (existing (%ss-get-bookmarks-raw target))
         (exact-match (find-if (lambda (e)
                                 (and (= (or (getf e :address) -1) addr)
                                      (= (or (getf e :bank) -1) eff-bank)))
                               existing))
         (target-entry (or exact-match
                           (when (= eff-bank -1)
                             (find-if (lambda (e)
                                        (= (or (getf e :address) -1) addr))
                                      existing)))))
    (if target-entry
        (progn
          (%ss-set-bookmarks-raw target (remove target-entry existing :test #'eq :count 1))
          t)
        nil)))

;;; ---------------------------------------------------------------------------
;;; 3. Per-ROM Session Serialization & Deserialization (Atomic & Safe)
;;; ---------------------------------------------------------------------------

(defvar *%chroma-session-ledgers*
  (make-hash-table :test #'eq :weakness :key)
  "Fallback weak patch-ledger map for headless machines/apps without gbc:studio-patch-ledger.")

(defun %ss-resolve-machine (app)
  (cond
    ((typep app 'gbc:gbc-machine) app)
    ((and app (fboundp 'gbc:studio-machine))
     (gbc:studio-machine app))
    (t
     (error 'chroma-error
            :format-control "Expected a GBC-STUDIO-APP or GBC-MACHINE, got ~S."
            :format-arguments (list app)))))

(defun %ss-resolve-ledger (app machine explicit-ledger &key create-p)
  (or explicit-ledger
      (and (typep app 'gbc:gbc-studio-app)
           (fboundp 'gbc:studio-patch-ledger)
           (funcall 'gbc:studio-patch-ledger app))
      (and (typep app 'gbc:gbc-studio-app)
           (let* ((pkg (find-package :generix.gbc-studio))
                  (wfn (and pkg (find-symbol "%STUDIO-WIDGET" pkg))))
             (when (and wfn (fboundp wfn))
               (let ((pw (funcall wfn app :hack-patch)))
                 (when (and pw (typep pw 'ui-chroma-rom-patcher))
                   (%rp-ledger pw))))))
      (gethash app *%chroma-session-ledgers*)
      (and machine (not (eq machine app)) (gethash machine *%chroma-session-ledgers*))
      (when (and machine (boundp '*%mcp-hack-ledgers*) (hash-table-p *%mcp-hack-ledgers*))
        (let ((l (gethash machine *%mcp-hack-ledgers*)))
          (when (typep l 'chroma-patch-ledger) l)))
      (when create-p
        (let ((led (make-chroma-patch-ledger
                    :rom-name (or (and machine (gbc:gbc-rom-title machine)) ""))))
          (setf (gethash app *%chroma-session-ledgers*) led)
          led))))

(defun %ss-bytes->hex (octets)
  "Encode a byte vector into a space-separated uppercase hex string."
  (if (and (vectorp octets) (not (stringp octets)) (plusp (length octets)))
      (with-output-to-string (out)
        (dotimes (i (length octets))
          (when (plusp i) (write-char #\Space out))
          (format out "~2,'0X" (logand (aref octets i) #xFF))))
      ""))

(defun %ss-serialize-symbols (machine)
  (let ((tab (gbc:gbc-symbol-table machine)))
    (when tab
      (loop for s in (gbc:symbol-table-entries tab)
            collect (list :name (gbc:sym-name s)
                          :bank (gbc:sym-bank s)
                          :address (gbc:sym-address s)
                          :kind (if (keywordp (gbc:sym-kind s))
                                    (gbc:sym-kind s)
                                    :label))))))

(defun %ss-serialize-patches (ledger)
  (when ledger
    (loop for e in (patch-ledger-entries ledger)
          collect (list :label (or (getf e :label) "")
                        :address (or (getf e :address) 0)
                        :bank (or (getf e :bank) -1)
                        :rom-offset (or (getf e :rom-offset) 0)
                        :region (or (getf e :region) :rom)
                        :enabled-p (if (getf e :enabled-p) t nil)
                        :asm-text (or (getf e :asm-text) "")
                        :patched-hex (%ss-bytes->hex (getf e :patched-bytes))
                        :original-hex (%ss-bytes->hex (getf e :original-bytes))))))

(defun %ss-serialize-field (f)
  "Serialize a CHROMA-FIELD-SCHEMA into a safe keyword/string/integer plist."
  (let ((base (list :name (field-name f)
                    :type (field-type f)
                    :offset (field-offset f)
                    :size (field-size f)
                    :init (let ((iv (field-init f)))
                            (if (or (integerp iv) (floatp iv) (stringp iv)
                                    (keywordp iv) (null iv) (eq iv t))
                                iv
                                0)))))
    (when (field-enum-values f)
      (setf base (append base (list :enum-values
                                    (loop for (k . v) in (field-enum-values f)
                                          collect (list k v))))))
    (when (field-bit-names f)
      (setf base (append base (list :bit-names
                                    (loop for (k . v) in (field-bit-names f)
                                          collect (list k v))))))
    base))

(defun %ss-serialize-tables ()
  "Serialize all registered *CHROMA-TABLE-SCHEMAS* into readable S-expression plists."
  (let ((schemas nil))
    (maphash (lambda (k v)
               (declare (ignore k))
               (when (typep v 'chroma-table-schema)
                 (push v schemas)))
             *chroma-table-schemas*)
    (setf schemas (sort schemas #'string-lessp :key #'table-name))
    (loop for sch in schemas
          collect (list :name (table-name sch)
                        :base-address (table-base-address sch)
                        :label (table-label sch)
                        :row-count (table-count sch)
                        :row-stride (table-stride sch)
                        :region (table-region sch)
                        :bank (table-bank sch)
                        :columns (mapcar #'%ss-serialize-field (table-fields sch))))))

(defun %ss-deserialize-column (col)
  "Reconstruct a CHROMA-FIELD-SCHEMA from a serialized :COLUMNS entry."
  (cond
    ((and (consp col) (keywordp (first col)))
     (let* ((name (or (getf col :name) "FIELD"))
            (ftype (or (getf col :type) :u8))
            (off (or (getf col :offset) 0))
            (sz (or (getf col :size) (if (member ftype '(:u16 :s16 :fixed8.8)) 2 1)))
            (init (getf col :init 0))
            (enum-raw (getf col :enum-values))
            (bits-raw (getf col :bit-names))
            (enum-alist (when enum-raw
                          (loop for pair in enum-raw
                                for idx from 0
                                collect (cond
                                          ((and (consp pair) (consp (cdr pair)))
                                           (cons (first pair) (second pair)))
                                          ((consp pair) pair)
                                          (t (cons pair idx))))))
            (bits-alist (when bits-raw
                          (loop for pair in bits-raw
                                for idx from 0
                                collect (cond
                                          ((and (consp pair) (consp (cdr pair)))
                                           (cons (first pair) (second pair)))
                                          ((consp pair) pair)
                                          (t (cons pair idx)))))))
       (make-chroma-field-schema
        :name (normalize-symbol-name name)
        :type ftype
        :offset off
        :size sz
        :init init
        :enum-values enum-alist
        :bit-names bits-alist)))
    (t
     ;; Fallback for compact DEFDATA-TABLE spec lists like (:price :u16)
     col)))

(defun %ss-restore-table-spec (spec)
  (let* ((name (getf spec :name))
         (base-addr (getf spec :base-address))
         (label (getf spec :label))
         (row-count (or (getf spec :row-count) (getf spec :count) 1))
         (row-stride (or (getf spec :row-stride) (getf spec :stride)))
         (region (or (getf spec :region) :bus))
         (bank (or (getf spec :bank) 0))
         (cols-raw (or (getf spec :columns) (getf spec :fields)))
         (fields (mapcar #'%ss-deserialize-column cols-raw))
         (schema (make-chroma-table-schema
                  :name name
                  :base-address base-addr
                  :label label
                  :count row-count
                  :stride row-stride
                  :region region
                  :bank bank
                  :fields fields)))
    (setf (gethash (string-upcase (table-name schema)) *chroma-table-schemas*) schema)
    schema))

(defun chroma-save-studio-session (app &key path ledger)
  "Atomically save APP's per-ROM studio session (symbols, patch ledger, DATA table
schemas, and bookmarks) as a readable v1 S-expression via `<path>.tmp` + RENAME-FILE.
APP may be a GBC:GBC-STUDIO-APP or a GBC:GBC-MACHINE. Returns `(namestring final-path)`."
  (let* ((machine (%ss-resolve-machine app))
         (led (%ss-resolve-ledger app machine ledger :create-p nil))
         (rom-path (gbc:gbc-rom-path machine))
         (rom-crc32 (gbc:gbc-rom-crc32 machine))
         (rom-title (or (gbc:gbc-rom-title machine) ""))
         (final-path (pathname (or path
                                   (chroma-session-path-for-rom
                                    rom-path :rom-crc32 rom-crc32 :rom-title rom-title))))
         (tmp-path (pathname (concatenate 'string (namestring final-path) ".tmp")))
         (payload (list :chroma-studio-session
                        :version 1
                        :rom-title rom-title
                        :rom-crc32 rom-crc32
                        :rom-path (when rom-path (namestring (pathname rom-path)))
                        :symbols (%ss-serialize-symbols machine)
                        :patches (%ss-serialize-patches led)
                        :tables (%ss-serialize-tables)
                        :bookmarks (chroma-list-bookmarks app))))
    (ensure-directories-exist final-path)
    (let ((written nil))
      (unwind-protect
           (progn
             (with-open-file (out tmp-path :direction :output
                                           :if-exists :supersede
                                           :external-format :utf-8)
               (let ((*print-readably* nil)
                     (*print-pretty* t)
                     (*print-case* :downcase)
                     (*print-length* nil)
                     (*print-level* nil)
                     (*package* (find-package :cl-user)))
                 (format out ";;;; Generix CHROMA Studio Session (v1)~%")
                 (prin1 payload out)
                 (terpri out)))
             (rename-file tmp-path final-path)
             (setf written t))
        (unless written
          (ignore-errors (when (probe-file tmp-path) (delete-file tmp-path))))))
    (namestring final-path)))

(defun %ss-record-disabled-patch (ledger machine pspec)
  "Record PSPEC into LEDGER in disabled state without mutating live MACHINE bytes."
  (let* ((addr (logand (or (getf pspec :address) 0) #xFFFF))
         (bank (or (getf pspec :bank) -1))
         (region (or (getf pspec :region) (if (< addr #x8000) :rom :bus)))
         (eff-bank (cond ((< addr #x4000) 0)
                         ((< addr #x8000) (max 1 bank))
                         (t (if (>= bank 0) bank 0))))
         (rom-off (or (getf pspec :rom-offset)
                      (cond ((< addr #x4000) addr)
                            ((< addr #x8000) (+ (* eff-bank #x4000) (- addr #x4000)))
                            (t addr))))
         (phex (getf pspec :patched-hex))
         (asm-text (or (getf pspec :asm-text) ""))
         (spec-str (if (and (stringp phex) (plusp (length phex))) phex asm-text))
         (patched (chroma-assemble-patch-spec spec-str :org addr))
         (ohex (getf pspec :original-hex))
         (orig (if (and (stringp ohex) (plusp (length ohex)))
                   (chroma-assemble-patch-spec ohex :org addr)
                   (%rp-read-machine-bytes machine region rom-off addr (length patched))))
         (id (%ledger-next-id ledger))
         (entry (list :id id
                      :label (or (getf pspec :label) (format nil "Patch #~D @ $~4,'0X" id addr))
                      :address addr
                      :bank eff-bank
                      :rom-offset rom-off
                      :region region
                      :original-bytes orig
                      :patched-bytes patched
                      :enabled-p nil
                      :asm-text (if (plusp (length asm-text)) asm-text spec-str))))
    (incf (%ledger-next-id ledger))
    (setf (%ledger-entries ledger) (append (%ledger-entries ledger) (list entry)))
    (incf (%ledger-revision ledger))
    entry))

(defun chroma-load-studio-session (app &key path (apply-patches-p t) ledger)
  "Safely load a `.chroma-session.sexp` file (with `*READ-EVAL*` bound to NIL) into APP
(a GBC:GBC-STUDIO-APP or GBC:GBC-MACHINE), restoring symbols, DATA table schemas,
bookmarks, and patch ledger entries.
Returns `(:loaded-p t :path PATH :symbols N :patches N :tables N :bookmarks N)`,
or `(:loaded-p nil :path PATH :symbols 0 :patches 0 :tables 0 :bookmarks 0)` if missing."
  (let* ((machine (%ss-resolve-machine app))
         (final-path (pathname (or path
                                   (chroma-session-path-for-rom
                                    (gbc:gbc-rom-path machine)
                                    :rom-crc32 (gbc:gbc-rom-crc32 machine)
                                    :rom-title (gbc:gbc-rom-title machine))))))
    (unless (probe-file final-path)
      (return-from chroma-load-studio-session
        (list :loaded-p nil
              :path (namestring final-path)
              :symbols 0 :patches 0 :tables 0 :bookmarks 0)))
    (let ((form (with-open-file (in final-path :direction :input :external-format :utf-8)
                  (let ((*read-eval* nil)
                        (*package* (find-package :generix.chroma)))
                    (read in nil nil)))))
      (unless (and (consp form) (eq (first form) :chroma-studio-session))
        (error 'chroma-error
               :format-control "Invalid CHROMA session file ~A (missing :chroma-studio-session header)."
               :format-arguments (list (namestring final-path))))
      (let* ((plist (rest form))
             (symbols (getf plist :symbols))
             (patches (getf plist :patches))
             (tables (getf plist :tables))
             (bookmarks (getf plist :bookmarks))
             (sym-count 0)
             (patch-count 0)
             (table-count 0)
             (bm-count 0))
        ;; 1. Restore symbols into machine's gbc-symbol-table via chroma-annotate-symbol
        (when symbols
          (unless (gbc:gbc-symbol-table machine)
            (setf (gbc:gbc-symbol-table machine) (gbc:make-symbol-table)))
          ;; Reverse so earliest-annotated order preserves priority cleanly
          (dolist (s (reverse symbols))
            (let ((sname (getf s :name))
                  (saddr (getf s :address))
                  (sbank (or (getf s :bank) -1))
                  (skind (or (getf s :kind) :label)))
              (when (and (stringp sname) (integerp saddr))
                (chroma-annotate-symbol machine saddr sname :bank sbank :kind skind)
                (incf sym-count)))))
        ;; 2. Restore custom DATA table schemas into *chroma-table-schemas*
        (dolist (tspec tables)
          (when (and (consp tspec) (getf tspec :name))
            (%ss-restore-table-spec tspec)
            (incf table-count)))
        ;; 3. Restore bookmarks
        (dolist (bm bookmarks)
          (let ((baddr (getf bm :address)))
            (when (integerp baddr)
              (chroma-add-bookmark app baddr
                                   :bank (or (getf bm :bank) -1)
                                   :label (getf bm :label)
                                   :note (getf bm :note))
              (incf bm-count))))
        ;; 4. Restore patches into app's patch ledger
        (when patches
          (let ((led (%ss-resolve-ledger app machine ledger :create-p t)))
            (dolist (p patches)
              (let* ((paddr (getf p :address))
                     (pbank (or (getf p :bank) -1))
                     (plabel (getf p :label))
                     (penabled (getf p :enabled-p))
                     (phex (getf p :patched-hex))
                     (pasm (getf p :asm-text))
                     (pspec (if (and (stringp phex) (plusp (length phex))) phex pasm)))
                (when (and (integerp paddr) (stringp pspec) (plusp (length pspec)))
                  (if apply-patches-p
                      (let ((entry (chroma-apply-rom-patch led machine paddr pspec
                                                           :label plabel :bank pbank)))
                        (when (and (stringp pasm) (plusp (length pasm)))
                          (setf (getf entry :asm-text) pasm))
                        (unless penabled
                          (chroma-toggle-rom-patch led machine (getf entry :id))))
                      (%ss-record-disabled-patch led machine p))
                  (incf patch-count))))))
        (list :loaded-p t
              :path (namestring final-path)
              :symbols sym-count
              :patches patch-count
              :tables table-count
              :bookmarks bm-count)))))

;;; ---------------------------------------------------------------------------
;;; 4. MCP Tool #41: chroma_vram_provenance
;;; ---------------------------------------------------------------------------

(defparameter *%chroma-provenance-mcp-tool-names*
  '("chroma_vram_provenance"))

(defun %ss-jobj (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun %ss-jbool (v)
  (if v t :false))

(defun %ss-schema-obj (properties &key required)
  (let ((ht (%ss-jobj "type" "object" "properties" properties)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %ss-arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (values (if found-p v default) found-p))
      (values default nil)))

(defun %ss-fallback-scan-rom (rom pattern &key (max-matches 8))
  "Fallback exact byte-pattern ROM scanner used when Track 1 vram-provenance.lisp is not loaded."
  (let ((rlen (length rom))
        (plen (length pattern))
        (matches nil)
        (found 0))
    (when (and (plusp plen) (<= plen rlen))
      (let ((first-b (aref pattern 0))
            (limit (- rlen plen)))
        (loop for off from 0 to limit
              while (< found max-matches)
              when (and (= (aref rom off) first-b)
                        (loop for j from 1 below plen
                              always (= (aref rom (+ off j)) (aref pattern j))))
                do (let* ((bank (floor off #x4000))
                          (in-bank (mod off #x4000))
                          (addr (if (zerop bank) in-bank (+ #x4000 in-bank))))
                     (push (list :offset off :bank bank :addr addr) matches)
                     (incf found)))))
    (nreverse matches)))

(defun %ss-fallback-format-tile-ascii (bytes)
  "Fallback 2bpp tile ASCII formatter returning a list of '.123' row strings."
  (when (and (vectorp bytes) (not (stringp bytes)) (>= (length bytes) 16))
    (let ((rows nil)
          (ntiles (floor (length bytes) 16)))
      (dotimes (ti ntiles (nreverse rows))
        (let* ((slice (subseq bytes (* ti 16) (* (1+ ti) 16)))
               (decoded (decode-tile-2bpp slice)))
          (dolist (row decoded)
            (push (substitute #\. #\0 row) rows)))))))

(defun %ss-fallback-resolve-tile-provenance (machine vram-bank tile-index &key (tile-count 1) (max-matches 8))
  "Fallback VRAM->ROM tile provenance resolver matching Track 1's exact schema when
vram-provenance.lisp is not yet loaded."
  (let* ((vb (logand vram-bank 1))
         (ti (max 0 (min 383 tile-index)))
         (tc (max 1 (min 4 tile-count)))
         (vram-off (+ (* vb #x2000) (* ti 16)))
         (vram-addr (+ #x8000 (* ti 16)))
         (tile-bytes (gbc:gbc-read-region machine :vram vram-off (* tc 16)))
         (rom-sz (gbc:gbc-region-size machine :rom))
         (rom (if (plusp rom-sz) (gbc:gbc-read-region machine :rom 0 rom-sz) #()))
         (matches (if (and (vectorp rom) (not (stringp rom)) (plusp (length rom))
                           (some #'plusp tile-bytes))
                      (%ss-fallback-scan-rom rom tile-bytes :max-matches max-matches)
                      nil))
         (writer (gbc:gbc-vram-prov-entry machine vb ti))
         (w-valid (not (null (getf writer :valid-p))))
         (w-kind (or (getf writer :kind) :none))
         (w-pc (or (getf writer :pc) 0))
         (w-bank (or (getf writer :rom-bank) 0))
         (w-dma (or (getf writer :dma-src) 0))
         (symtab (gbc:gbc-symbol-table machine))
         (w-sym (when (and w-valid symtab (fboundp 'gbc:resolve-address))
                  (multiple-value-bind (sym off)
                      (gbc:resolve-address symtab w-pc :bank (if (< w-pc #x4000) 0 w-bank))
                    (when sym
                      (if (zerop (or off 0))
                          (gbc:sym-name sym)
                          (format nil "~A+$~X" (gbc:sym-name sym) off))))))
         (status (cond
                   ((= (length matches) 1) :exact-rom)
                   ((> (length matches) 1) :multi-rom)
                   (w-valid :compressed)
                   (t :unknown)))
         (summary (case status
                    (:exact-rom
                     (let ((m0 (first matches)))
                       (format nil "ROM $~2,'0X:$~4,'0X (off $~6,'0X)"
                               (getf m0 :bank) (getf m0 :addr) (getf m0 :offset))))
                    (:multi-rom
                     (let ((m0 (first matches)))
                       (format nil "ROM $~2,'0X:$~4,'0X (+~D)"
                               (getf m0 :bank) (getf m0 :addr) (1- (length matches)))))
                    (:compressed
                     (format nil "GEN · ~A Writer $~2,'0X:$~4,'0X~@[ (~A)~]"
                             (string-upcase (symbol-name w-kind)) w-bank w-pc w-sym))
                    (otherwise
                     (format nil "VRAM B~D:$~3,'0X (provenance unknown)" vb ti)))))
    (list :status status
          :vram-bank vb
          :tile-index ti
          :tile-count tc
          :vram-addr vram-addr
          :tile-bytes tile-bytes
          :matches matches
          :writer-valid-p w-valid
          :writer-kind w-kind
          :writer-pc w-pc
          :writer-bank w-bank
          :writer-symbol w-sym
          :dma-src w-dma
          :summary summary)))

(defun %mcp-chroma-vram-provenance (machine args)
  (let* ((vb-raw (%ss-arg args "vram_bank" 0))
         (ti-raw (%ss-arg args "tile_index" nil))
         (tc-raw (%ss-arg args "tile_count" 1)))
    (unless (and (integerp ti-raw) (<= 0 ti-raw 383))
      (error "chroma_vram_provenance requires integer 'tile_index' in 0..383."))
    (unless (and (integerp vb-raw) (<= 0 vb-raw 1))
      (error "chroma_vram_provenance 'vram_bank' must be 0 or 1."))
    (unless (and (integerp tc-raw) (<= 1 tc-raw 4))
      (error "chroma_vram_provenance 'tile_count' must be an integer in 1..4."))
    (let* ((resolve-sym (find-symbol "CHROMA-RESOLVE-TILE-PROVENANCE" :generix.chroma))
           (fmt-sym (find-symbol "CHROMA-FORMAT-TILE-ASCII" :generix.chroma))
           (prov (if (and resolve-sym (fboundp resolve-sym))
                     (funcall resolve-sym machine vb-raw ti-raw :tile-count tc-raw)
                     (%ss-fallback-resolve-tile-provenance machine vb-raw ti-raw :tile-count tc-raw)))
           (tile-bytes (getf prov :tile-bytes))
           (ascii-rows (if (and fmt-sym (fboundp fmt-sym))
                           (funcall fmt-sym tile-bytes)
                           (%ss-fallback-format-tile-ascii tile-bytes)))
           (matches-arr
             (coerce (loop for m in (getf prov :matches)
                           collect (%ss-jobj "offset" (getf m :offset)
                                             "bank" (getf m :bank)
                                             "addr" (getf m :addr)
                                             "addr_hex" (format nil "$~4,'0X" (getf m :addr))))
                     'vector))
           (w-pc (or (getf prov :writer-pc) 0))
           (w-dma (or (getf prov :dma-src) 0))
           (w-kind (or (getf prov :writer-kind) :none))
           (writer-obj (%ss-jobj "valid" (%ss-jbool (getf prov :writer-valid-p))
                                 "kind" (string-downcase (symbol-name w-kind))
                                 "pc" w-pc
                                 "pc_hex" (format nil "$~4,'0X" w-pc)
                                 "rom_bank" (or (getf prov :writer-bank) 0)
                                 "dma_src" w-dma
                                 "dma_src_hex" (format nil "$~4,'0X" w-dma)
                                 "symbol" (getf prov :writer-symbol)))
           (vaddr (or (getf prov :vram-addr) (+ #x8000 (* ti-raw 16)))))
      (%ss-jobj "status" (string-downcase (symbol-name (or (getf prov :status) :unknown)))
                "vram_bank" (or (getf prov :vram-bank) vb-raw)
                "tile_index" (or (getf prov :tile-index) ti-raw)
                "tile_count" (or (getf prov :tile-count) tc-raw)
                "vram_addr" vaddr
                "vram_addr_hex" (format nil "$~4,'0X" vaddr)
                "matches" matches-arr
                "writer" writer-obj
                "ascii" (coerce (or ascii-rows nil) 'vector)
                "summary" (or (getf prov :summary) "")))))

(defun register-chroma-provenance-mcp-tools ()
  "Register Wave 7 Track 4 MCP Tool #41 (`chroma_vram_provenance`)."
  (when (fboundp 'gbc:register-gbc-mcp-tool)
    (gbc:register-gbc-mcp-tool
     "chroma_vram_provenance"
     "Resolve VRAM tile provenance: exact ROM byte offset/bank matches plus SameBoy live VRAM writer PC/bank/GDMA/HDMA info and 2bpp ASCII preview."
     (%ss-schema-obj
      (%ss-jobj "vram_bank" (%ss-jobj "type" "integer" "minimum" 0 "maximum" 1 "default" 0
                                      "description" "CGB VRAM bank (0 or 1).")
                "tile_index" (%ss-jobj "type" "integer" "minimum" 0 "maximum" 383
                                       "description" "VRAM tile index (0..383; address = $8000 + tile_index * 16).")
                "tile_count" (%ss-jobj "type" "integer" "minimum" 1 "maximum" 4 "default" 1
                                       "description" "Number of contiguous 16-byte tiles to inspect (1..4)."))
      :required '("tile_index"))
     #'%mcp-chroma-vram-provenance))
  *%chroma-provenance-mcp-tool-names*)

(defun unregister-chroma-provenance-mcp-tools ()
  "Unregister Wave 7 Track 4 MCP Tool #41 (`chroma_vram_provenance`)."
  (when (fboundp 'gbc:unregister-gbc-mcp-tool)
    (dolist (name *%chroma-provenance-mcp-tool-names*)
      (gbc:unregister-gbc-mcp-tool name)))
  t)

(when (fboundp 'gbc:register-gbc-mcp-tool)
  (register-chroma-provenance-mcp-tools))
