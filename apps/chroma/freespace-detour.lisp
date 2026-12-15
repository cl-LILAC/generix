;;;; CHROMA Wave 8 Track 3: ROM Free-Space Scanner, Detour Patcher,
;;;; Blob Relocator & MCP Tool #42 (`chroma_find_free_space`).
;;;;
;;;; Provides:
;;;;   1. `chroma-find-free-space` — scans 16 KiB ROM banks (excluding Bank 0
;;;;      vectors & cartridge header `$0000..$014F`) for maximal contiguous runs
;;;;      of fill bytes (default `#xFF` / `#x00`), sorted largest-first.
;;;;   2. `chroma-install-detour-patch` — assembles SM83/hex payload at the
;;;;      selected cave's CPU origin, appends optional `JP return-addr` or
;;;;      auto-`RET` trailer, and installs two revertible ledger patches
;;;;      (payload `[cave]` + `JP`/`CALL` `[hook]` with NOP padding).
;;;;   3. `chroma-relocate-blob-to-free-space` — locates a free cave and writes
;;;;      a byte blob via a revertible ledger patch.
;;;;   4. `register-chroma-freespace-mcp-tools` / `unregister-chroma-freespace-mcp-tools`
;;;;      registering MCP Tool #42 `chroma_find_free_space` at load time.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Constants & Internal Helpers
;;; ---------------------------------------------------------------------------

(defconstant +fs-bank-size+ #x4000)
(defconstant +fs-bank0-header-end+ #x0150)

(defun %fs-extract-rom-octets (rom-or-machine)
  "Extract a byte vector from a byte vector, GBC:GBC-MACHINE, or CHROMA-PROGRAM."
  (cond
    ((and (vectorp rom-or-machine) (not (stringp rom-or-machine)))
     rom-or-machine)
    ((typep rom-or-machine 'gbc:gbc-machine)
     (if (gbc:gbc-open-p rom-or-machine)
         (let ((sz (gbc:gbc-region-size rom-or-machine :rom)))
           (if (plusp sz)
               (gbc:gbc-read-region rom-or-machine :rom 0 sz)
               #()))
         #()))
    ((typep rom-or-machine 'chroma-program)
     (or (program-rom-octets rom-or-machine) #()))
    (t
     (error 'chroma-error
            :format-control "Expected ROM byte vector or GBC-MACHINE, got ~S."
            :format-arguments (list rom-or-machine)))))

(defun %fs-normalize-fill-bytes (fill-bytes)
  "Normalize FILL-BYTES into a list of (unsigned-byte 8) integers."
  (cond
    ((integerp fill-bytes)
     (list (logand fill-bytes #xFF)))
    ((listp fill-bytes)
     (mapcar (lambda (b) (logand b #xFF)) fill-bytes))
    ((and (vectorp fill-bytes) (not (stringp fill-bytes)))
     (loop for b across fill-bytes collect (logand b #xFF)))
    (t
     '(#xFF #x00))))

(defun %fs-offset->bank-and-addr (rom-offset)
  "Convert flat ROM file offset into (VALUES bank cpu-addr)."
  (let ((bank (floor rom-offset +fs-bank-size+))
        (in-bank (mod rom-offset +fs-bank-size+)))
    (values bank (if (zerop bank) in-bank (+ #x4000 in-bank)))))

(defun %fs-bank-and-addr->offset (bank addr)
  "Convert (BANK, CPU-ADDR) into a flat ROM file offset."
  (let ((a (logand addr #xFFFF)))
    (if (< a #x4000)
        a
        (+ (* (max 1 bank) +fs-bank-size+) (- a #x4000)))))

(defun %fs-concat-u8 (a b)
  "Concatenate two (unsigned-byte 8) vectors into a fresh simple u8 vector."
  (let* ((la (length a))
         (lb (length b))
         (out (make-array (+ la lb) :element-type '(unsigned-byte 8))))
    (replace out a :start1 0 :end1 la)
    (replace out b :start1 la :end1 (+ la lb))
    out))

(defun %fs-make-u8 (&rest bytes)
  (let ((out (make-array (length bytes) :element-type '(unsigned-byte 8))))
    (loop for b in bytes for i from 0 do (setf (aref out i) (logand b #xFF)))
    out))

;;; ---------------------------------------------------------------------------
;;; 2. ROM Free-Space Scanner (`chroma-find-free-space`)
;;; ---------------------------------------------------------------------------

(defun chroma-find-free-space (rom-or-machine &key (min-size 16) (bank nil)
                                                   (fill-bytes '(#xFF #x00))
                                                   (max-results 16))
  "Scan ROM-OR-MACHINE (a byte vector or GBC:GBC-MACHINE) across 16 KiB ROM banks
for maximal contiguous runs of any byte in FILL-BYTES of length >= MIN-SIZE.
Excludes Bank 0 vectors & cartridge header ($0000..$014F).
When BANK is an integer, scans only that bank.
Returns up to MAX-RESULTS plists sorted largest-first (tie-break lowest offset):
  ((:bank B :addr CPU-ADDR :offset ROM-OFF :size N :fill-byte BVAL) ...)."
  (let* ((rom (%fs-extract-rom-octets rom-or-machine))
         (total-len (length rom))
         (eff-min (max 1 (if (integerp min-size) min-size 16)))
         (eff-max (max 0 (if (integerp max-results) max-results 16)))
         (fills (%fs-normalize-fill-bytes fill-bytes)))
    (when (or (zerop total-len) (zerop eff-max) (null fills))
      (return-from chroma-find-free-space nil))
    (let* ((bank-count (ceiling total-len +fs-bank-size+))
           (banks-to-scan
             (cond
               ((integerp bank)
                (if (<= 0 bank (1- bank-count))
                    (list bank)
                    nil))
               ((null bank)
                (loop for b from 0 below bank-count collect b))
               (t
                (error 'chroma-error
                       :format-control "Invalid :bank argument ~S (expected integer or NIL)."
                       :format-arguments (list bank)))))
           (caves nil))
      (dolist (b banks-to-scan)
        (let* ((bank-base (* b +fs-bank-size+))
               (bank-end (min total-len (+ bank-base +fs-bank-size+)))
               ;; Never scan Bank 0 vectors & cartridge header ($0000..$014F)
               (scan-start (if (zerop b)
                               (min bank-end +fs-bank0-header-end+)
                               bank-base))
               (pos scan-start))
          (loop while (< pos bank-end) do
            (let ((bval (logand (aref rom pos) #xFF)))
              (if (member bval fills)
                  (let ((run-start pos))
                    (loop while (and (< pos bank-end)
                                     (= (logand (aref rom pos) #xFF) bval))
                          do (incf pos))
                    (let ((run-len (- pos run-start)))
                      (when (>= run-len eff-min)
                        (let* ((in-bank (- run-start bank-base))
                               (cpu-addr (if (zerop b) in-bank (+ #x4000 in-bank))))
                          (push (list :bank b
                                      :addr cpu-addr
                                      :offset run-start
                                      :size run-len
                                      :fill-byte bval)
                                caves)))))
                  (incf pos))))))
      (setf caves (sort caves
                        (lambda (a b)
                          (let ((sa (getf a :size))
                                (sb (getf b :size)))
                            (if (/= sa sb)
                                (> sa sb)
                                (< (getf a :offset) (getf b :offset)))))))
      (if (> (length caves) eff-max)
          (subseq caves 0 eff-max)
          caves))))

;;; ---------------------------------------------------------------------------
;;; 3. Detour Patcher (`chroma-install-detour-patch`)
;;; ---------------------------------------------------------------------------

(defun %fs-detour-trailer (base-bytes mode return-addr)
  "Build the return trailer byte vector for a detour payload."
  (cond
    ((integerp return-addr)
     (let ((ra (logand return-addr #xFFFF)))
       (%fs-make-u8 #xC3 (ldb (byte 8 0) ra) (ldb (byte 8 8) ra))))
    ((eq mode :call)
     (let ((len (length base-bytes)))
       (if (and (plusp len)
                (member (aref base-bytes (1- len)) '(#xC9 #xD9)))
           (%fs-make-u8)
           (%fs-make-u8 #xC9))))
    (t
     (%fs-make-u8))))

(defun %fs-pick-non-overlapping-cave (caves needed hook-off hook-size)
  "Pick a cave from CAVES of size >= NEEDED that does not overlap [HOOK-OFF, HOOK-OFF+HOOK-SIZE).
If a cave straddles the hook site, trims to the largest non-overlapping sub-slice that still fits."
  (let ((hook-end (+ hook-off hook-size)))
    (dolist (c caves nil)
      (let* ((c-off (getf c :offset))
             (c-size (getf c :size))
             (c-end (+ c-off c-size))
             (c-bank (getf c :bank))
             (c-fill (getf c :fill-byte)))
        (cond
          ;; Disjoint from hook site
          ((or (<= c-end hook-off) (>= c-off hook-end))
           (when (>= c-size needed)
             (return c)))
          ;; Overlaps hook site: try prefix before hook or suffix after hook
          (t
           (let ((pre-len (max 0 (- hook-off c-off)))
                 (suf-off hook-end)
                 (suf-len (max 0 (- c-end hook-end))))
             (cond
               ((and (>= pre-len needed) (>= pre-len suf-len))
                (multiple-value-bind (b a) (%fs-offset->bank-and-addr c-off)
                  (declare (ignore b))
                  (return (list :bank c-bank :addr a :offset c-off
                                :size pre-len :fill-byte c-fill))))
               ((>= suf-len needed)
                (multiple-value-bind (b a) (%fs-offset->bank-and-addr suf-off)
                  (declare (ignore b))
                  (return (list :bank c-bank :addr a :offset suf-off
                                :size suf-len :fill-byte c-fill))))))))))))

(defun chroma-install-detour-patch (ledger machine hook-addr payload-spec
                                    &key (bank 0) (cave-bank nil) (mode :jp)
                                         (return-addr nil) (hook-size 3) (label nil))
  "Assemble PAYLOAD-SPEC into a free ROM cave and patch a JP or CALL detour hook at HOOK-ADDR.
MODE is :JP (#xC3) or :CALL (#xCD). If RETURN-ADDR is an integer, appends `JP return-addr`;
else if MODE is :CALL and the payload does not end with RET (#xC9) or RETI (#xD9), appends RET.
Pads hook bytes beyond 3 with NOP (#x00) up to HOOK-SIZE.
Records two revertible patches in LEDGER (`<label> [cave]` and `<label> [hook]`).
Returns `(:ok t :cave CAVE :hook-entry E1 :payload-entry E2 :payload-bytes N)` on success,
or `(:ok nil :reason :no-free-space :needed N)` if no cave fits."
  (unless (member mode '(:jp :call))
    (error 'chroma-error
           :format-control "Invalid detour :mode ~S (expected :JP or :CALL)."
           :format-arguments (list mode)))
  (let* ((eff-hook-addr (logand hook-addr #xFFFF))
         (eff-hook-bank (if (< eff-hook-addr #x4000)
                            0
                            (max 1 (if (and (integerp bank) (>= bank 1)) bank 1))))
         (eff-cave-bank (if (integerp cave-bank)
                            cave-bank
                            (if (< eff-hook-addr #x4000) 0 (max 1 eff-hook-bank))))
         (eff-hook-size (max 3 (if (integerp hook-size) hook-size 3)))
         (hook-off (%fs-bank-and-addr->offset eff-hook-bank eff-hook-addr))
         ;; Pass 1: probe payload size
         (probe-org (if (zerop eff-cave-bank) #x0150 #x4000))
         (probe-base (chroma-assemble-patch-spec payload-spec :org probe-org))
         (probe-trailer (%fs-detour-trailer probe-base mode return-addr))
         (needed (+ (length probe-base) (length probe-trailer)))
         (caves (chroma-find-free-space machine
                                        :min-size needed
                                        :bank eff-cave-bank
                                        :max-results 16))
         (cave (%fs-pick-non-overlapping-cave caves needed hook-off eff-hook-size)))
    (unless cave
      (return-from chroma-install-detour-patch
        (list :ok nil :reason :no-free-space :needed needed)))
    ;; Pass 2: re-assemble payload at the exact cave CPU address so PC-relative/absolute refs resolve!
    (let* ((cave-addr (getf cave :addr))
           (resolved-cave-bank (getf cave :bank))
           (final-base (chroma-assemble-patch-spec payload-spec :org cave-addr))
           (final-trailer (%fs-detour-trailer final-base mode return-addr))
           (full-payload (%fs-concat-u8 final-base final-trailer))
           (plen (length full-payload)))
      (when (> plen (getf cave :size))
        (return-from chroma-install-detour-patch
          (list :ok nil :reason :no-free-space :needed plen)))
      ;; Build hook bytes: JP/CALL cave-addr + trailing NOPs up to eff-hook-size
      (let* ((hook-bytes (make-array eff-hook-size :element-type '(unsigned-byte 8)
                                                   :initial-element #x00))
             (base-lbl (or label (format nil "Detour @ $~4,'0X" eff-hook-addr))))
        (setf (aref hook-bytes 0) (if (eq mode :call) #xCD #xC3)
              (aref hook-bytes 1) (ldb (byte 8 0) cave-addr)
              (aref hook-bytes 2) (ldb (byte 8 8) cave-addr))
        (let ((payload-entry (chroma-apply-rom-patch
                              ledger machine cave-addr full-payload
                              :bank resolved-cave-bank
                              :label (format nil "~A [cave]" base-lbl)))
              (hook-entry (chroma-apply-rom-patch
                           ledger machine eff-hook-addr hook-bytes
                           :bank eff-hook-bank
                           :label (format nil "~A [hook]" base-lbl))))
          (list :ok t
                :cave cave
                :hook-entry hook-entry
                :payload-entry payload-entry
                :payload-bytes plen))))))

;;; ---------------------------------------------------------------------------
;;; 4. Blob Relocator (`chroma-relocate-blob-to-free-space`)
;;; ---------------------------------------------------------------------------

(defun chroma-relocate-blob-to-free-space (ledger machine blob-bytes
                                           &key (bank nil) (label "RelocatedBlob"))
  "Coerce BLOB-BYTES to a u8 vector, locate a free ROM cave via CHROMA-FIND-FREE-SPACE,
and write it via a revertible CHROMA-APPLY-ROM-PATCH ledger entry.
Returns `(:ok t :cave CAVE :entry ENTRY)` on success, or
`(:ok nil :reason :no-free-space :needed N)` if no cave fits."
  (let* ((bytes (cond
                  ((and (vectorp blob-bytes) (not (stringp blob-bytes)))
                   (%rp-coerce-u8-vector blob-bytes))
                  ((and (consp blob-bytes) (every #'integerp blob-bytes))
                   (%rp-coerce-u8-vector blob-bytes))
                  ((stringp blob-bytes)
                   (chroma-assemble-patch-spec blob-bytes))
                  (t
                   (error 'chroma-error
                          :format-control "Invalid blob-bytes for relocation: ~S."
                          :format-arguments (list blob-bytes)))))
         (needed (length bytes)))
    (when (zerop needed)
      (error 'chroma-error :format-control "Cannot relocate an empty 0-byte blob."))
    (let* ((caves (chroma-find-free-space machine
                                          :min-size needed
                                          :bank bank
                                          :max-results 1))
           (cave (first caves)))
      (unless cave
        (return-from chroma-relocate-blob-to-free-space
          (list :ok nil :reason :no-free-space :needed needed)))
      (let ((entry (chroma-apply-rom-patch ledger machine (getf cave :addr) bytes
                                           :bank (getf cave :bank)
                                           :label (or label "RelocatedBlob"))))
        (list :ok t :cave cave :entry entry)))))

;;; ---------------------------------------------------------------------------
;;; 5. MCP Tool #42: `chroma_find_free_space`
;;; ---------------------------------------------------------------------------

(defparameter *%chroma-freespace-mcp-tool-names*
  '("chroma_find_free_space"))

(defun %fs-jobj (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun %fs-schema-obj (properties &key required)
  (let ((ht (%fs-jobj "type" "object" "properties" properties)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %fs-arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (values (if found-p v default) found-p))
      (values default nil)))

(defun %mcp-chroma-find-free-space (machine args)
  (let* ((raw-min (%fs-arg args "min_size" 16))
         (min-size (if (or (null raw-min) (eq raw-min :null)) 16 raw-min))
         (raw-bank (%fs-arg args "bank" nil))
         (bank (if (eq raw-bank :null) nil raw-bank))
         (raw-max (%fs-arg args "max_results" 8))
         (max-results (if (or (null raw-max) (eq raw-max :null)) 8 raw-max)))
    (unless (and (integerp min-size) (>= min-size 1))
      (error "chroma_find_free_space 'min_size' must be an integer >= 1."))
    (unless (or (null bank) (and (integerp bank) (>= bank 0)))
      (error "chroma_find_free_space 'bank' must be a non-negative integer."))
    (unless (and (integerp max-results) (<= 1 max-results 128))
      (error "chroma_find_free_space 'max_results' must be an integer in 1..128."))
    (let* ((caves (chroma-find-free-space machine
                                          :min-size min-size
                                          :bank bank
                                          :max-results max-results))
           (caves-arr
             (coerce (loop for c in caves
                           collect (%fs-jobj "bank" (getf c :bank)
                                             "addr" (format nil "$~4,'0X" (getf c :addr))
                                             "offset" (getf c :offset)
                                             "size" (getf c :size)
                                             "fill_byte" (format nil "0x~2,'0X" (getf c :fill-byte))))
                     'vector)))
      (%fs-jobj "count" (length caves)
                "caves" caves-arr))))

(defun register-chroma-freespace-mcp-tools ()
  "Register Wave 8 Track 3 MCP Tool #42 (`chroma_find_free_space`)."
  (when (fboundp 'gbc:register-gbc-mcp-tool)
    (gbc:register-gbc-mcp-tool
     "chroma_find_free_space"
     "Scan active ROM banks (excluding Bank 0 header $0000..$014F) for contiguous free-space caves ($FF/$00) suitable for detour hooks or relocated assets."
     (%fs-schema-obj
      (%fs-jobj "min_size" (%fs-jobj "type" "integer" "minimum" 1 "default" 16
                                     "description" "Minimum contiguous cave length in bytes (default 16).")
                "bank" (%fs-jobj "type" "integer" "minimum" 0
                                 "description" "Optional 16 KiB ROM bank index to restrict scanning (omit to scan all banks).")
                "max_results" (%fs-jobj "type" "integer" "minimum" 1 "maximum" 128 "default" 8
                                        "description" "Maximum number of largest caves to return (1..128, default 8).")))
     #'%mcp-chroma-find-free-space))
  *%chroma-freespace-mcp-tool-names*)

(defun unregister-chroma-freespace-mcp-tools ()
  "Unregister Wave 8 Track 3 MCP Tool #42 (`chroma_find_free_space`)."
  (when (fboundp 'gbc:unregister-gbc-mcp-tool)
    (dolist (name *%chroma-freespace-mcp-tool-names*)
      (gbc:unregister-gbc-mcp-tool name)))
  t)

(when (fboundp 'gbc:register-gbc-mcp-tool)
  (register-chroma-freespace-mcp-tools))
