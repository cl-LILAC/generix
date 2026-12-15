;;;; Standalone headless test suite for Wave 8 Track 3:
;;;;   - ROM Free-Space Scanner (`chroma-find-free-space`, Bank 0 header exclusion, multi-bank sorting)
;;;;   - Detour Patcher (`chroma-install-detour-patch`: :jp + :return-addr, :call + auto-RET,
;;;;     hook-size NOP padding, revert via `chroma-revert-all-patches`, `:no-free-space`)
;;;;   - Blob Relocator (`chroma-relocate-blob-to-free-space`)
;;;;   - MCP Tool #42 `chroma_find_free_space` (schema, resilient count, JSON-RPC dispatch)
;;;;
;;;; Run with:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-w8-freespace.lisp

(require :asdf)

(defvar cl-user::*chroma-w8-fs-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w8-fs-test-root*))
(asdf:load-system :generix/chroma)

;; Standalone compatibility before generix.asd wires freespace-detour.lisp
(let ((sym (find-symbol "CHROMA-FIND-FREE-SPACE" :generix.chroma)))
  (unless (and sym (fboundp sym))
    (load (merge-pathnames "apps/chroma/freespace-detour.lisp" cl-user::*chroma-w8-fs-test-root*))))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w8-freespace-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc  #:generix.gbc-studio)
                    (#:json #:generix.json)))

(in-package #:generix.chroma-w8-freespace-tests)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun u8 (&rest bytes)
  (let ((v (make-array (length bytes) :element-type '(unsigned-byte 8))))
    (loop for b in bytes for i from 0 do (setf (aref v i) b))
    v))

(defun fill-range (vec start len val)
  (loop for i from start below (+ start len) do (setf (aref vec i) val))
  vec)

(defun %mcp-tool-names ()
  (let ((defs (gbc:gbc-mcp-tool-definitions)))
    (loop for d across defs collect (gethash "name" d))))

(defun %find-mcp-tool-def (name)
  (let ((defs (gbc:gbc-mcp-tool-definitions)))
    (loop for d across defs
          when (string= (gethash "name" d) name)
            return d)))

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

;;; ---------------------------------------------------------------------------
;;; 1. Bank 0 Header Exclusion & Multi-Bank Free-Space Sorting
;;; ---------------------------------------------------------------------------

(defun test-header-exclusion-and-multibank-scan ()
  ;; Test A: Bank 0 header exclusion ($0000..$014F MUST NEVER be returned)
  (let ((rom32 (make-array #x8000 :element-type '(unsigned-byte 8) :initial-element #x55)))
    ;; Pure header cave ($0040..$00FF = 192 zeros) -> must be ignored!
    (fill-range rom32 #x0040 192 #x00)
    ;; Straddling cave ($0140..$016F = 48 bytes of $FF) -> must be clipped to $0150 (32 bytes)!
    (fill-range rom32 #x0140 48 #xFF)
    (let ((caves (chroma-find-free-space rom32 :min-size 16 :bank 0)))
      (run-check "chroma-find-free-space excludes Bank 0 header $0000..$014F and clips straddling runs to $0150"
        (and (= (length caves) 1)
             (= (getf (first caves) :bank) 0)
             (= (getf (first caves) :addr) #x0150)
             (= (getf (first caves) :offset) #x0150)
             (= (getf (first caves) :size) 32)
             (= (getf (first caves) :fill-byte) #xFF)))))

  ;; Test B: 4-bank (64 KiB) scan, largest-first sorting + lowest-offset tie-break + bank/fill filters
  (let ((rom64 (make-array #x10000 :element-type '(unsigned-byte 8) :initial-element #x55)))
    (fill-range rom64 #x0500 64  #xFF) ; Bank 0 $0500 (64 B)
    (fill-range rom64 #x4200 128 #x00) ; Bank 1 $4200 (128 B, lower offset)
    (fill-range rom64 #x4800 8   #xFF) ; Bank 1 $4800 (8 B -> below min-size 16)
    (fill-range rom64 #x8100 128 #xFF) ; Bank 2 $4100 (128 B, higher offset)
    (fill-range rom64 #xD000 256 #xFF) ; Bank 3 $5000 (256 B, largest)

    (let ((all (chroma-find-free-space rom64 :min-size 16)))
      (run-check "chroma-find-free-space sorts multi-bank caves largest-first with lowest-offset tie-break"
        (and (= (length all) 4)
             ;; #1: Bank 3 $5000 (256B, off $D000)
             (= (getf (nth 0 all) :bank) 3)
             (= (getf (nth 0 all) :addr) #x5000)
             (= (getf (nth 0 all) :offset) #xD000)
             (= (getf (nth 0 all) :size) 256)
             ;; #2: Bank 1 $4200 (128B, off $4200, fill $00) beats Bank 2 (128B, off $8100)
             (= (getf (nth 1 all) :bank) 1)
             (= (getf (nth 1 all) :addr) #x4200)
             (= (getf (nth 1 all) :offset) #x4200)
             (= (getf (nth 1 all) :size) 128)
             (= (getf (nth 1 all) :fill-byte) #x00)
             ;; #3: Bank 2 $4100 (128B, off $8100, fill $FF)
             (= (getf (nth 2 all) :bank) 2)
             (= (getf (nth 2 all) :addr) #x4100)
             (= (getf (nth 2 all) :offset) #x8100)
             (= (getf (nth 2 all) :size) 128)
             ;; #4: Bank 0 $0500 (64B, off $0500)
             (= (getf (nth 3 all) :bank) 0)
             (= (getf (nth 3 all) :addr) #x0500)
             (= (getf (nth 3 all) :size) 64))))

    ;; Bank filter, fill-bytes filter, and max-results cap
    (let ((b2 (chroma-find-free-space rom64 :bank 2 :min-size 16))
          (only-zero (chroma-find-free-space rom64 :fill-bytes '(#x00) :min-size 16))
          (top2 (chroma-find-free-space rom64 :min-size 16 :max-results 2)))
      (run-check "chroma-find-free-space honors :bank, :fill-bytes, and :max-results"
        (and (= (length b2) 1) (= (getf (first b2) :bank) 2)
             (= (length only-zero) 1) (= (getf (first only-zero) :fill-byte) #x00)
             (= (length top2) 2) (= (getf (first top2) :size) 256))))))

;;; ---------------------------------------------------------------------------
;;; 2. Detour Patcher (`chroma-install-detour-patch`)
;;; ---------------------------------------------------------------------------

(defun test-detour-patcher ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (ledger (make-chroma-patch-ledger :rom-name "detour.gbc"))
         (rom (make-array #x8000 :element-type '(unsigned-byte 8) :initial-element #x55)))
    ;; Seed known hook code at $0150 (5 bytes) and $0180 (3 bytes) and a Bank 0 cave at $0600 (64B $FF)
    (replace rom (u8 #x11 #x22 #x33 #x44 #x55) :start1 #x0150)
    (replace rom (u8 #xAA #xBB #xCC) :start1 #x0180)
    (replace rom (u8 #x77 #x88 #x99) :start1 #x0190)
    (fill-range rom #x0600 64 #xFF)
    ;; Also a Bank 1 cave at $4400 (32B $FF)
    (fill-range rom #x4400 32 #xFF)
    (gbc:gbc-load-rom-octets m rom :title "DETOUR")

    ;; A. :mode :jp + :return-addr #x0155 + :hook-size 5 (2 trailing NOPs) + local jr loop payload
    (let* ((res (chroma-install-detour-patch
                 ledger m #x0150
                 "(local-label .spin) (dec :a) (jr :nz .spin)"
                 :bank 0 :mode :jp :return-addr #x0155 :hook-size 5 :label "SpeedHack"))
           (cave (getf res :cave))
           (caddr (and cave (getf cave :addr)))
           (hook-live (gbc:gbc-read-region m :rom #x0150 5))
           (cave-live (and caddr (gbc:gbc-read-region m :rom caddr 6))))
      (run-check "chroma-install-detour-patch (:jp + :return-addr + :hook-size 5) installs cave & NOP-padded hook"
        (and (eq (getf res :ok) t)
             (= caddr #x0600)
             (= (getf res :payload-bytes) 6)
             ;; Hook: JP $0600 (C3 00 06) + 2 NOPs (00 00)
             (equalp hook-live (u8 #xC3 #x00 #x06 #x00 #x00))
             ;; Cave: DEC A (3D), JR NZ,-3 (20 FD), JP $0155 (C3 55 01)
             (equalp cave-live (u8 #x3D #x20 #xFD #xC3 #x55 #x01))
             (string= (getf (getf res :payload-entry) :label) "SpeedHack [cave]")
             (string= (getf (getf res :hook-entry) :label) "SpeedHack [hook]")
             (= (length (patch-ledger-entries ledger)) 2))))

    ;; B. :mode :call + auto-RET (payload without trailing RET gets #xC9 appended)
    (let* ((res2 (chroma-install-detour-patch
                  ledger m #x0180 "(ld :a #x63)"
                  :bank 0 :mode :call :label "MaxHP"))
           (caddr2 (getf (getf res2 :cave) :addr))
           (hook2 (gbc:gbc-read-region m :rom #x0180 3))
           (cave2 (gbc:gbc-read-region m :rom caddr2 3)))
      (run-check "chroma-install-detour-patch (:call) emits CALL hook and auto-appends RET (#xC9)"
        (and (eq (getf res2 :ok) t)
             (= (getf res2 :payload-bytes) 3)
             (equalp hook2 (u8 #xCD (ldb (byte 8 0) caddr2) (ldb (byte 8 8) caddr2)))
             (equalp cave2 (u8 #x3E #x63 #xC9)))))

    ;; C. :mode :call when payload ALREADY ends with RET -> must NOT append duplicate RET!
    (let* ((res3 (chroma-install-detour-patch
                  ledger m #x0190 "(ld :a #x7F) (ret)"
                  :bank 0 :mode :call :label "ExplicitRet"))
           (caddr3 (getf (getf res3 :cave) :addr))
           (cave3 (gbc:gbc-read-region m :rom caddr3 3)))
      (run-check "chroma-install-detour-patch (:call) does not duplicate trailing RET (#xC9)"
        (and (eq (getf res3 :ok) t)
             (= (getf res3 :payload-bytes) 3)
             (equalp cave3 (u8 #x3E #x7F #xC9)))))

    ;; D. Revert ALL via chroma-revert-all-patches restores hooks AND caves cleanly!
    (let ((rev-cnt (chroma-revert-all-patches ledger m)))
      (run-check "chroma-revert-all-patches restores all detour hooks and cave bytes cleanly"
        (and (= rev-cnt 6)
             (equalp (gbc:gbc-read-region m :rom #x0150 5) (u8 #x11 #x22 #x33 #x44 #x55))
             (equalp (gbc:gbc-read-region m :rom #x0180 3) (u8 #xAA #xBB #xCC))
             (equalp (gbc:gbc-read-region m :rom #x0190 3) (u8 #x77 #x88 #x99))
             (every (lambda (b) (= b #xFF)) (gbc:gbc-read-region m :rom #x0600 64)))))

    ;; E. :no-free-space graceful handling when no cave fits
    (let* ((m-full (gbc:make-mock-gbc-machine))
           (led-full (make-chroma-patch-ledger :rom-name "full.gbc"))
           (full-rom (make-array #x8000 :element-type '(unsigned-byte 8) :initial-element #x55)))
      (gbc:gbc-load-rom-octets m-full full-rom :title "FULL")
      (let ((fail (chroma-install-detour-patch led-full m-full #x0150 "(nop) (ld :a #x63)"
                                               :bank 0 :mode :call)))
        (run-check "chroma-install-detour-patch returns (:ok NIL :reason :no-free-space :needed N) when ROM is full"
          (and (null (getf fail :ok))
               (eq (getf fail :reason) :no-free-space)
               (= (getf fail :needed) 4)
               (null (patch-ledger-entries led-full))
               (= (aref (gbc:gbc-read-region m-full :rom #x0150 1) 0) #x55)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Blob Relocator (`chroma-relocate-blob-to-free-space`)
;;; ---------------------------------------------------------------------------

(defun test-blob-relocator ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (ledger (make-chroma-patch-ledger :rom-name "reloc.gbc"))
         (rom (make-array #x8000 :element-type '(unsigned-byte 8) :initial-element #x55))
         (blob (make-array 24 :element-type '(unsigned-byte 8))))
    (dotimes (i 24) (setf (aref blob i) (+ #x10 i)))
    ;; Single 32-byte cave in Bank 1 @ $4300
    (fill-range rom #x4300 32 #xFF)
    (gbc:gbc-load-rom-octets m rom :title "RELOC")

    (let* ((res (chroma-relocate-blob-to-free-space ledger m blob :bank 1 :label "HeroSpriteBlob"))
           (cave (getf res :cave))
           (live (and cave (gbc:gbc-read-region m :rom (getf cave :offset) 24))))
      (run-check "chroma-relocate-blob-to-free-space places blob into free cave and records revertible patch"
        (and (eq (getf res :ok) t)
             (= (getf cave :bank) 1)
             (= (getf cave :addr) #x4300)
             (= (getf cave :offset) #x4300)
             (equalp live blob)
             (string= (getf (getf res :entry) :label) "HeroSpriteBlob"))))

    ;; Second 24-byte relocation into Bank 1 now fails cleanly (only 8 free bytes left)
    (let ((fail (chroma-relocate-blob-to-free-space ledger m blob :bank 1 :label "OverflowBlob")))
      (run-check "chroma-relocate-blob-to-free-space returns :no-free-space when remaining cave is too small"
        (and (null (getf fail :ok))
             (eq (getf fail :reason) :no-free-space)
             (= (getf fail :needed) 24))))

    ;; Revert restores Bank 1 cave to #xFF
    (chroma-revert-all-patches ledger m)
    (run-check "Relocated blob reverts cleanly via chroma-revert-all-patches"
      (every (lambda (b) (= b #xFF)) (gbc:gbc-read-region m :rom #x4300 24)))))

;;; ---------------------------------------------------------------------------
;;; 4. MCP Tool #42: `chroma_find_free_space` (Registration & JSON-RPC Dispatch)
;;; ---------------------------------------------------------------------------

(defun test-mcp-find-free-space ()
  (register-chroma-freespace-mcp-tools)
  (let* ((names-before (%mcp-tool-names))
         (count-before (length names-before))
         (def (%find-mcp-tool-def "chroma_find_free_space"))
         (schema (and def (gethash "inputSchema" def)))
         (props (and schema (gethash "properties" schema))))
    (run-check (format nil "MCP tool chroma_find_free_space is registered with valid schema (total = ~D)" count-before)
      (and (>= count-before 42)
           (not (null (member "chroma_find_free_space" names-before :test #'string=)))
           def
           (gethash "min_size" props)
           (gethash "bank" props)
           (gethash "max_results" props)))

    ;; JSON-RPC tools/call dispatch on a mock machine
    (let* ((m (gbc:make-mock-gbc-machine))
           (rom (make-array #x8000 :element-type '(unsigned-byte 8) :initial-element #x55)))
      (fill-range rom #x0200 40 #xFF) ; Bank 0 $0200 (40 B)
      (fill-range rom #x4500 80 #x00) ; Bank 1 $4500 (80 B)
      (gbc:gbc-load-rom-octets m rom :title "MCPFS")
      (unwind-protect
           (let* ((srv (make-instance 'gbc:gbc-mcp-server :machine m))
                  (r1 (%mcp-call-tool srv 1 "chroma_find_free_space" "min_size" 16 "max_results" 8))
                  (res1 (gethash "result" r1))
                  (sc1 (and res1 (gethash "structuredContent" res1)))
                  (caves1 (and sc1 (gethash "caves" sc1)))
                  (r2 (%mcp-call-tool srv 2 "chroma_find_free_space" "min_size" 16 "bank" 0))
                  (res2 (gethash "result" r2))
                  (sc2 (and res2 (gethash "structuredContent" res2)))
                  (caves2 (and sc2 (gethash "caves" sc2))))
             (run-check "MCP chroma_find_free_space JSON-RPC returns sorted caves with bank/addr/offset/size/fill_byte"
               (and res1
                    (eq (gethash "isError" res1) :false)
                    sc1
                    (= (gethash "count" sc1) 2)
                    (vectorp caves1) (not (stringp caves1))
                    (= (length caves1) 2)
                    (= (gethash "bank" (aref caves1 0)) 1)
                    (string= (gethash "addr" (aref caves1 0)) "$4500")
                    (= (gethash "offset" (aref caves1 0)) #x4500)
                    (= (gethash "size" (aref caves1 0)) 80)
                    (string= (gethash "fill_byte" (aref caves1 0)) "0x00")
                    (= (gethash "bank" (aref caves1 1)) 0)
                    (string= (gethash "addr" (aref caves1 1)) "$0200")
                    (string= (gethash "fill_byte" (aref caves1 1)) "0xFF")))
             (run-check "MCP chroma_find_free_space respects optional 'bank' filter"
               (and res2
                    (eq (gethash "isError" res2) :false)
                    sc2
                    (= (gethash "count" sc2) 1)
                    (vectorp caves2) (not (stringp caves2))
                    (= (gethash "bank" (aref caves2 0)) 0)
                    (= (gethash "size" (aref caves2 0)) 40))))
        (ignore-errors (gbc:gbc-close m))))

    ;; Resilient unregister/re-register count check
    (unregister-chroma-freespace-mcp-tools)
    (let ((names-after (%mcp-tool-names)))
      (run-check "unregister-chroma-freespace-mcp-tools removes chroma_find_free_space cleanly"
        (and (= (length names-after) (- count-before 1))
             (null (member "chroma_find_free_space" names-after :test #'string=)))))
    (register-chroma-freespace-mcp-tools)))

;;; ---------------------------------------------------------------------------
;;; Entry Point
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w8-freespace")
  (test-header-exclusion-and-multibank-scan)
  (test-detour-patcher)
  (test-blob-relocator)
  (test-mcp-find-free-space))
