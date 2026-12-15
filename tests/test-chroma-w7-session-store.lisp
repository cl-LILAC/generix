;;;; Standalone headless test suite for Wave 7 Track 4:
;;;;   - *CHROMA-SESSION-DIR* & CHROMA-SESSION-PATH-FOR-ROM (sidecar + in-memory ROM)
;;;;   - Bookmarks CRUD (CHROMA-ADD-BOOKMARK, CHROMA-LIST-BOOKMARKS, CHROMA-REMOVE-BOOKMARK)
;;;;   - Atomic CHROMA-SAVE-STUDIO-SESSION & safe (*READ-EVAL* NIL) CHROMA-LOAD-STUDIO-SESSION
;;;;     round-tripping symbols, enabled/disabled patches, DATA table schemas, and bookmarks
;;;;   - MCP Tool #41 `chroma_vram_provenance` (schema + exact-ROM & compressed JSON-RPC dispatch)
;;;;
;;;;   HOME=/tmp/generix-test-chroma-w7-session sbcl --noinform --non-interactive \
;;;;     --load tests/test-chroma-w7-session-store.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w7-session")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w7-ss-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w7-ss-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w7-ss-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w7-ss-test-root*))
(asdf:load-system :generix/chroma)

;; Standalone compatibility before generix.asd wires session-store.lisp
(let ((sym (find-symbol "CHROMA-SAVE-STUDIO-SESSION" :generix.chroma)))
  (unless (and sym (fboundp sym))
    (load (merge-pathnames "apps/chroma/session-store.lisp" cl-user::*chroma-w7-ss-test-root*))))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w7-session-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc  #:generix.gbc-studio)
                    (#:json #:generix.json)))
(in-package #:generix.chroma-w7-session-tests)

(setf *failure-limit* nil)

(defmacro check (label form)
  `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun %mcp-call-tool (server id tool-name &rest arg-kvs)
  (let ((args (make-hash-table :test #'equal))
        (params (make-hash-table :test #'equal))
        (req (make-hash-table :test #'equal)))
    (loop for (k v) on arg-kvs by #'cddr
          do (setf (gethash k args) v))
    (setf (gethash "name" params) tool-name
          (gethash "arguments" params) args
          (gethash "jsonrpc" req) "2.0"
          (gethash "id" req) id
          (gethash "method" req) "tools/call"
          (gethash "params" req) params)
    (let* ((line (gbc::%json-encode req))
           (resp-line (gbc:handle-mcp-json-line server line)))
      (and resp-line (json:parse-json resp-line)))))

(defun %mcp-tool-names ()
  (let ((defs (gbc:gbc-mcp-tool-definitions)))
    (loop for d across defs collect (gethash "name" d))))

(defun %find-mcp-tool-def (name)
  (let ((defs (gbc:gbc-mcp-tool-definitions)))
    (loop for d across defs
          when (string= (gethash "name" d) name)
            return d)))

(defun %row-field (row key)
  (cdr (assoc key (getf row :fields))))

;;; ---------------------------------------------------------------------------
;;; Suite
;;; ---------------------------------------------------------------------------

(defvar cl-user::*w7-read-eval-sentinel* nil)

(with-checks ("chroma-w7-session-store")
  ;; -------------------------------------------------------------------------
  ;; 1. Exports
  ;; -------------------------------------------------------------------------
  (check "All Wave 7 Track 4 symbols are exported and defined"
         (and (boundp '*chroma-session-dir*)
              (fboundp 'chroma-session-path-for-rom)
              (fboundp 'chroma-save-studio-session)
              (fboundp 'chroma-load-studio-session)
              (fboundp 'chroma-add-bookmark)
              (fboundp 'chroma-list-bookmarks)
              (fboundp 'chroma-remove-bookmark)
              (fboundp 'register-chroma-provenance-mcp-tools)
              (fboundp 'unregister-chroma-provenance-mcp-tools)))

  ;; -------------------------------------------------------------------------
  ;; 2. Per-ROM Sidecar & In-Memory Session Path Derivation
  ;; -------------------------------------------------------------------------
  (with-temp-dir (tmp "w7-sess-path-")
    (let* ((rom-file (merge-pathnames "my-game.gbc" tmp))
           (sidecar (chroma-session-path-for-rom rom-file :rom-crc32 #x12345678 :rom-title "MYGAME"))
           (expected-sidecar (pathname (concatenate 'string (namestring rom-file) ".chroma-session.sexp")))
           (*chroma-session-dir* (merge-pathnames "sessions/" tmp))
           (mem-path (chroma-session-path-for-rom nil :rom-crc32 #xCAFEBABE :rom-title "Space Traders!"))
           (unwritable-fallback (chroma-session-path-for-rom "/nonexistent-dir-w7/foo.gbc"
                                                             :rom-crc32 #xDEADBEEF
                                                             :rom-title "ReadOnlyRom")))
      (check "Writable ROM path derives exact sidecar <rom-path>.chroma-session.sexp"
             (and (pathnamep sidecar)
                  (string= (namestring sidecar) (namestring expected-sidecar))))
      (check "In-memory ROM (rom-path NIL) derives deterministic path under *chroma-session-dir*"
             (and (pathnamep mem-path)
                  (search "space-traders-CAFEBABE.chroma-session.sexp" (namestring mem-path))
                  (search (namestring (uiop:ensure-directory-pathname *chroma-session-dir*))
                          (namestring mem-path))))
      (check "Non-writable/missing ROM parent falls back under *chroma-session-dir*"
             (and (pathnamep unwritable-fallback)
                  (search "readonlyrom-DEADBEEF.chroma-session.sexp" (namestring unwritable-fallback))))))

  ;; -------------------------------------------------------------------------
  ;; 3. Bookmarks CRUD
  ;; -------------------------------------------------------------------------
  (let ((m (gbc:make-mock-gbc-machine)))
    (unwind-protect
         (progn
           (check "Fresh machine starts with empty bookmarks list"
                  (null (chroma-list-bookmarks m)))
           (chroma-add-bookmark m #x4020 :bank 1 :label "FarRoutine" :note "Bank 1 handler")
           (chroma-add-bookmark m #x0150 :bank 0 :label "MainStart" :note "Boot entry")
           (chroma-add-bookmark m #x0040 :bank 0 :label "VBlankISR" :note "60 Hz ISR")
           (let ((bms (chroma-list-bookmarks m)))
             (check "chroma-list-bookmarks returns bookmarks sorted ascending by address"
                    (and (= (length bms) 3)
                         (equal (mapcar (lambda (b) (getf b :address)) bms)
                                '(#x0040 #x0150 #x4020))
                         (string= (getf (second bms) :label) "MainStart"))))
           ;; Update existing bookmark in place
           (chroma-add-bookmark m #x0150 :bank 0 :label "GameStart" :note "Updated note")
           (let ((bms (chroma-list-bookmarks m)))
             (check "chroma-add-bookmark updates existing (address, bank) bookmark without duplicating"
                    (and (= (length bms) 3)
                         (string= (getf (second bms) :label) "GameStart")
                         (string= (getf (second bms) :note) "Updated note"))))
           ;; Remove bookmark
           (check "chroma-remove-bookmark removes matching bookmark and returns T/NIL"
                  (and (eq (chroma-remove-bookmark m #x0150 :bank 0) t)
                       (null (chroma-remove-bookmark m #x0150 :bank 0))
                       (= (length (chroma-list-bookmarks m)) 2)
                       (equal (mapcar (lambda (b) (getf b :address)) (chroma-list-bookmarks m))
                              '(#x0040 #x4020)))))
      (ignore-errors (gbc:gbc-close m))))

  ;; -------------------------------------------------------------------------
  ;; 4. Full Save + Load Round-Trip (Symbols, Patches, DATA Tables, Bookmarks)
  ;;    + Atomic .tmp Cleanup + Safe (*READ-EVAL* NIL) Rejection
  ;; -------------------------------------------------------------------------
  (with-temp-dir (tmp "w7-sess-rt-")
    (let* ((demo-prog (chroma-demo))
           (demo-rom (program-rom-octets demo-prog))
           (sess-path (merge-pathnames "demo.gbc.chroma-session.sexp" tmp))
           (tmp-path (pathname (concatenate 'string (namestring sess-path) ".tmp")))
           (m1 (gbc:make-mock-gbc-machine))
           (led1 (make-chroma-patch-ledger :rom-name "CHROMADEMO"))
           (orig-0150 nil)
           (orig-0160 nil))
      (unwind-protect
           (progn
             (gbc:gbc-load-rom-octets m1 demo-rom :title "CHROMADEMO")
             (setf orig-0150 (gbc:gbc-read-region m1 :rom #x0150 2)
                   orig-0160 (gbc:gbc-read-region m1 :rom #x0160 1))
             ;; 1. Annotate custom symbols
             (chroma-annotate-symbol m1 #x0150 "HeroStart" :bank 0 :kind :code)
             (chroma-annotate-symbol m1 #x4010 "LootTable" :bank 1 :kind :data)
             ;; 2. Apply 2 patches: #1 enabled, #2 toggled disabled
             (chroma-apply-rom-patch led1 m1 #x0150 "(nop) (nop)" :bank 0 :label "nop-start")
             (let ((p2 (chroma-apply-rom-patch led1 m1 #x0160 "C9" :bank 0 :label "disabled-ret")))
               (chroma-toggle-rom-patch led1 m1 (getf p2 :id)))
             ;; 3. Declare custom DATA table schema
             (defdata-table w7-session-goods
                 (:base-address #xC320 :count 3 :region :wram)
               (:name :ascii :size 8)
               (:price :u16)
               (:tier :enum (:low :mid :high))
               (:flags :bits (:rare :hot)))
             ;; 4. Add bookmarks
             (chroma-add-bookmark m1 #x0040 :bank 0 :label "VBlank" :note "Sync")
             (chroma-add-bookmark m1 #x0150 :bank 0 :label "Entry" :note "Patched here")

             ;; Save atomically
             (let ((saved-str (chroma-save-studio-session m1 :path sess-path :ledger led1)))
               (check "chroma-save-studio-session writes session file atomically with no leftover .tmp"
                      (and (stringp saved-str)
                           (probe-file sess-path)
                           (not (probe-file tmp-path))))))
        (ignore-errors (gbc:gbc-close m1)))

      ;; Remove table schema from global registry before loading to prove restoration!
      (remhash "W7-SESSION-GOODS" *chroma-table-schemas*)
      (check "w7-session-goods cleared before reload test"
             (null (find-table-schema 'w7-session-goods)))

      ;; Load into a completely fresh machine & ledger
      (let ((m2 (gbc:make-mock-gbc-machine))
            (led2 (make-chroma-patch-ledger :rom-name "CHROMADEMO")))
        (unwind-protect
             (progn
               (gbc:gbc-load-rom-octets m2 demo-rom :title "CHROMADEMO")
               ;; Missing file returns (:loaded-p nil ...)
               (let ((miss (chroma-load-studio-session m2 :path (merge-pathnames "nope.sexp" tmp) :ledger led2)))
                 (check "chroma-load-studio-session returns :loaded-p NIL when file is missing"
                        (null (getf miss :loaded-p))))

               ;; Load saved session
               (let* ((res (chroma-load-studio-session m2 :path sess-path :ledger led2 :apply-patches-p t))
                      (symtab (gbc:gbc-symbol-table m2))
                      (s-hero (and symtab (gbc:resolve-symbol-by-name symtab "HeroStart")))
                      (s-loot (and symtab (gbc:resolve-symbol-by-name symtab "LootTable")))
                      (ents (patch-ledger-entries led2))
                      (bytes-0150 (gbc:gbc-read-region m2 :rom #x0150 2))
                      (bytes-0160 (gbc:gbc-read-region m2 :rom #x0160 1))
                      (restored-tbl (find-table-schema 'w7-session-goods))
                      (bms (chroma-list-bookmarks m2)))
                 (check "chroma-load-studio-session restores summary counts cleanly"
                        (and (eq (getf res :loaded-p) t)
                             (>= (getf res :symbols) 2)
                             (= (getf res :patches) 2)
                             (>= (getf res :tables) 1)
                             (= (getf res :bookmarks) 2)))
                 (check "Restored symbols resolve cleanly on fresh machine"
                        (and s-hero (= (gbc:sym-address s-hero) #x0150)
                             s-loot (= (gbc:sym-address s-loot) #x4010) (= (gbc:sym-bank s-loot) 1)))
                 (check "Restored enabled patch applies live while disabled patch preserves original ROM bytes"
                        (and (= (length ents) 2)
                             (getf (first ents) :enabled-p)
                             (not (getf (second ents) :enabled-p))
                             (= (aref bytes-0150 0) #x00)
                             (= (aref bytes-0150 1) #x00)
                             (equalp bytes-0160 orig-0160)))
                 (check "Restored DATA table schema works live for :ascii/:u16/:enum/:bits"
                        (and restored-tbl
                             (progn
                               (chroma-write-table-cell m2 'w7-session-goods 0 :name "SPICE")
                               (chroma-write-table-cell m2 'w7-session-goods 0 :price 750)
                               (chroma-write-table-cell m2 'w7-session-goods 0 :tier :high)
                               (chroma-write-table-cell m2 'w7-session-goods 0 :flags '(:rare :hot))
                               (let ((r0 (first (chroma-read-table m2 'w7-session-goods))))
                                 (and (string= (%row-field r0 :name) "SPICE")
                                      (= (%row-field r0 :price) 750)
                                      (eq (%row-field r0 :tier) :high)
                                      (equal (%row-field r0 :flags) '(:rare :hot)))))))
                 (check "Restored bookmarks match saved addresses, labels, and notes"
                        (and (= (length bms) 2)
                             (= (getf (first bms) :address) #x0040)
                             (string= (getf (first bms) :label) "VBlank")
                             (= (getf (second bms) :address) #x0150)
                             (string= (getf (second bms) :note) "Patched here")))))
          (ignore-errors (gbc:gbc-close m2))))

      ;; Load with :apply-patches-p NIL keeps ROM untouched while populating ledger disabled
      (let ((m3 (gbc:make-mock-gbc-machine))
            (led3 (make-chroma-patch-ledger :rom-name "CHROMADEMO")))
        (unwind-protect
             (progn
               (gbc:gbc-load-rom-octets m3 demo-rom :title "CHROMADEMO")
               (chroma-load-studio-session m3 :path sess-path :ledger led3 :apply-patches-p nil)
               (check "chroma-load-studio-session :apply-patches-p NIL records disabled patches without mutating ROM"
                      (and (= (length (patch-ledger-entries led3)) 2)
                           (every (lambda (e) (not (getf e :enabled-p)))
                                  (patch-ledger-entries led3))
                           (equalp (gbc:gbc-read-region m3 :rom #x0150 2) orig-0150))))
          (ignore-errors (gbc:gbc-close m3))))

      ;; Safe (*READ-EVAL* NIL) security check: #. reader macro must be rejected without executing
      (let ((evil-path (merge-pathnames "evil.chroma-session.sexp" tmp))
            (m-sec (gbc:make-mock-gbc-machine)))
        (setf cl-user::*w7-read-eval-sentinel* nil)
        (with-open-file (out evil-path :direction :output :if-exists :supersede :external-format :utf-8)
          (write-string "(:chroma-studio-session :version 1 :rom-title #.(setf cl-user::*w7-read-eval-sentinel* t))" out))
        (unwind-protect
             (let ((signaled nil))
               (handler-case
                   (chroma-load-studio-session m-sec :path evil-path)
                 (error () (setf signaled t)))
               (check "chroma-load-studio-session enforces (*READ-EVAL* NIL) and rejects #. forms"
                      (and signaled (null cl-user::*w7-read-eval-sentinel*))))
          (ignore-errors (gbc:gbc-close m-sec))))))

  ;; -------------------------------------------------------------------------
  ;; 5. MCP Tool #41: chroma_vram_provenance (schema + JSON-RPC dispatch)
  ;; -------------------------------------------------------------------------
  (register-chroma-provenance-mcp-tools)
  (let* ((names (%mcp-tool-names))
         (total-before (length names))
         (def (%find-mcp-tool-def "chroma_vram_provenance"))
         (schema (and def (gethash "inputSchema" def)))
         (props (and schema (gethash "properties" schema)))
         (req (and schema (gethash "required" schema))))
    (check (format nil "register-chroma-provenance-mcp-tools registers MCP tool #41 chroma_vram_provenance (total = ~D)" total-before)
           (and (>= total-before 41)
                (not (null (member "chroma_vram_provenance" names :test #'string=)))
                def
                (gethash "vram_bank" props)
                (gethash "tile_index" props)
                (gethash "tile_count" props)
                (and (vectorp req) (not (stringp req))
                     (find "tile_index" req :test #'string=))))

  (let ((m (gbc:make-mock-gbc-machine)))
    (unwind-protect
         (progn
           (let* ((srv (make-instance 'gbc:gbc-mcp-server :machine m))
                  ;; Unique 16-byte 2bpp tile pattern for exact ROM match test
                  (exact-tile (make-array 16 :element-type '(unsigned-byte 8)
                                             :initial-contents '(#x3C #x7E #xFF #x81 #xA5 #x99 #xBD #x42
                                                                 #x42 #xBD #x99 #xA5 #x81 #xFF #x7E #x3C)))
                  ;; Unique 16-byte 2bpp tile pattern only in VRAM (compressed/generated test)
                  (gen-tile (make-array 16 :element-type '(unsigned-byte 8)
                                           :initial-contents '(#x11 #x22 #x33 #x44 #x55 #x66 #x77 #x88
                                                               #x88 #x77 #x66 #x55 #x44 #x33 #x22 #x11))))
             ;; Seed exact-tile into ROM @ $0300 and VRAM bank 0 tile #5
             (gbc:gbc-write-region m :rom #x0300 exact-tile)
             (gbc:gbc-write-region m :vram (* 5 16) exact-tile)
             ;; Seed gen-tile only into VRAM bank 1 tile #10 + mock HDMA writer provenance + symbol
             (gbc:gbc-write-region m :vram (+ #x2000 (* 10 16)) gen-tile)
             (chroma-annotate-symbol m #x0240 "DecompressTiles" :bank 0 :kind :code)
             (gbc:gbc-vram-prov-record-mock m 1 10 :kind :hdma :pc #x0240 :rom-bank 0 :dma-src #x4100)

             ;; Call A: Exact ROM match
             (let* ((r-ex (%mcp-call-tool srv 1 "chroma_vram_provenance"
                                          "vram_bank" 0 "tile_index" 5 "tile_count" 1))
                    (res-ex (gethash "result" r-ex))
                    (sc-ex (and res-ex (gethash "structuredContent" res-ex)))
                    (matches (and sc-ex (gethash "matches" sc-ex)))
                    (ascii (and sc-ex (gethash "ascii" sc-ex))))
               (check "MCP chroma_vram_provenance resolves exact ROM match & 2bpp ASCII rows"
                      (and res-ex
                           (eq (gethash "isError" res-ex) :false)
                           sc-ex
                           (string= (gethash "status" sc-ex) "exact-rom")
                           (= (gethash "vram_addr" sc-ex) (+ #x8000 (* 5 16)))
                           (vectorp matches) (not (stringp matches)) (= (length matches) 1)
                           (= (gethash "offset" (aref matches 0)) #x0300)
                           (= (gethash "bank" (aref matches 0)) 0)
                           (vectorp ascii) (not (stringp ascii)) (= (length ascii) 8)
                           (= (length (aref ascii 0)) 8))))

             ;; Call B: Compressed / generated tile with HDMA writer & symbol
             (let* ((r-cmp (%mcp-call-tool srv 2 "chroma_vram_provenance"
                                           "vram_bank" 1 "tile_index" 10))
                    (res-cmp (gethash "result" r-cmp))
                    (sc-cmp (and res-cmp (gethash "structuredContent" res-cmp)))
                    (writer (and sc-cmp (gethash "writer" sc-cmp))))
               (check "MCP chroma_vram_provenance reports compressed tile writer PC, HDMA kind, DMA src & symbol"
                      (and res-cmp
                           (eq (gethash "isError" res-cmp) :false)
                           sc-cmp
                           (string= (gethash "status" sc-cmp) "compressed")
                           writer
                           (eq (gethash "valid" writer) t)
                           (string= (gethash "kind" writer) "hdma")
                           (= (gethash "pc" writer) #x0240)
                           (= (gethash "dma_src" writer) #x4100)
                           (string= (gethash "symbol" writer) "DecompressTiles"))))))
      (ignore-errors (gbc:gbc-close m))))

  (unregister-chroma-provenance-mcp-tools)
  (let ((names (%mcp-tool-names)))
    (check "unregister-chroma-provenance-mcp-tools removes chroma_vram_provenance cleanly"
           (and (= (length names) (- total-before 1))
                (null (member "chroma_vram_provenance" names :test #'string=)))))
  (register-chroma-provenance-mcp-tools)))
