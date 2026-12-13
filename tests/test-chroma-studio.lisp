;;;; End-to-end test suite for CHROMA Live GBC Studio Bridge, Hot-Patching & MCP Tools.
;;;;
;;;;   HOME=/tmp/generix-test-chroma-studio sbcl --noinform --non-interactive --load tests/test-chroma-studio.lisp
;;;;
;;;; Verifies:
;;;;   1. Pure-Lisp CHROMA-DEMO compiles to a valid 32 KiB+ MBC5 CGB ROM with
;;;;      Nintendo logo, valid header/global checksums, symbols, and DemoBannerBlob in bank 1
;;;;   2. chroma-compile-and-load & zero-reset chroma-hot-patch-palette on mock-gbc-machine
;;;;   3. chroma-hot-patch-section (in-place patch <= slot capacity & :reload-required when larger),
;;;;      chroma-eval-form, and chroma-disassemble-section
;;;;   4. All 4 CHROMA MCP tools registered onto GBC Studio (20 total tools) and working via
;;;;      gbc:handle-mcp-json-line
;;;;   5. Live SameBoy end-to-end boot, WRAM frame counter, D-pad OAM movement, non-blank pixels,
;;;;      and zero-reset live CGB palette hot-patching (when gbc:sameboy-available-p is true)

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller)) caller "/tmp/generix-test-chroma-studio")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-studio-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-studio-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-studio-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-studio-test-root*))
(asdf:load-system :generix/chroma)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-studio-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:json #:generix.json)
                    (#:proto #:generix.protocol)))
(in-package #:generix.chroma-studio-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun jget (obj &rest keys)
  (let ((cur obj))
    (dolist (k keys cur)
      (setf cur (cond
                  ((hash-table-p cur) (gethash k cur))
                  ((and (vectorp cur) (integerp k) (< k (length cur))) (aref cur k))
                  (t nil))))))

(defun rpc-call (server id method &optional params)
  (let* ((req (gbc::%jobj "jsonrpc" "2.0" "id" id "method" method))
         (_ (when params (setf (gethash "params" req) params)))
         (line (gbc::%json-encode req))
         (reply (gbc:handle-mcp-json-line server line)))
    (declare (ignore _))
    (and reply (json:parse-json reply))))

(defun tool-call (server id name &optional args)
  (let ((params (gbc::%jobj "name" name)))
    (when args (setf (gethash "arguments" params) args))
    (rpc-call server id "tools/call" params)))

(defun tool-payload (resp)
  (or (jget resp "result" "structuredContent")
      (let ((text (jget resp "result" "content" 0 "text")))
        (and (stringp text) (ignore-errors (json:parse-json text))))))

(defun find-chroma-symbol-ci (prog name)
  (let ((syms (program-symbols prog)))
    (or (gethash name syms)
        (loop for k being the hash-keys of syms using (hash-value v)
              when (string-equal k name) return v))))

(defun find-blob-ci (prog name)
  (find name (program-blobs prog) :key #'blob-asset-name :test #'string-equal))

;;; ---------------------------------------------------------------------------
;;; 1. Pure-Lisp CHROMA-DEMO ROM Verification
;;; ---------------------------------------------------------------------------

(defun test-chroma-demo-rom ()
  (let* ((prog (chroma-demo))
         (rom (program-rom-octets prog))
         (symtab (program-symbol-table prog)))
    (check "chroma-demo compiles in pure Lisp to a valid 32 KiB+ MBC5 CGB ROM"
           (and (typep prog 'chroma-program)
                (typep rom '(simple-array (unsigned-byte 8) (*)))
                (>= (length rom) 32768)
                (zerop (logand (length rom) (1- (length rom))))
                (member (aref rom #x0143) '(#x80 #xC0))
                (member (aref rom #x0147) '(#x19 #x1A #x1B))))

    (check "chroma-demo ROM carries exact Nintendo logo and valid header & global checksums"
           (let* ((logo (subseq rom #x0104 #x0134))
                  (hdr-sum (compute-header-checksum rom))
                  (glb-sum (compute-global-checksum rom))
                  (rom-glb (logior (ash (aref rom #x014E) 8) (aref rom #x014F))))
             (and (equalp logo +nintendo-logo-bytes+)
                  (= (aref rom #x014D) hdr-sum)
                  (= rom-glb glb-sum))))

    (check "chroma-demo emits MainLoop, VBlankVector, wFrameCounter symbols and live gbc-symbol-table"
           (and (find-chroma-symbol-ci prog "MainLoop")
                (find-chroma-symbol-ci prog "VBlankVector")
                (find-chroma-symbol-ci prog "wFrameCounter")
                symtab
                (> (gbc:symbol-table-count symtab) 0)))

    (let* ((blob (find-blob-ci prog "DemoBannerBlob"))
           (blob-sym (find-chroma-symbol-ci prog "DemoBannerBlob")))
      (check "chroma-demo places DemoBannerBlob in ROMX bank 1"
             (and blob
                  (> (length (blob-asset-bytes blob)) 0)
                  (or (eql (blob-asset-bank blob) 1)
                      (and blob-sym (= (csym-bank blob-sym) 1))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Compile-and-Load & Zero-Reset Palette Hot-Patching on Mock Machine
;;; ---------------------------------------------------------------------------

(defun test-compile-load-and-palette-patch ()
  (let ((m (gbc:make-mock-gbc-machine)))
    (let ((prog (chroma-compile-and-load 'chroma-demo :machine m)))
      (check "chroma-compile-and-load loads ROM octets, installs symbol table, and sets *active-chroma-program*"
             (and (eq *active-chroma-program* prog)
                  (eq (gbc:gbc-symbol-table m) (program-symbol-table prog))
                  (> (gbc:symbol-table-count (gbc:gbc-symbol-table m)) 0)
                  (plusp (length (gbc:gbc-rom-title m))))))

    ;; Advance frames and hot-patch both BG and OBJ palettes without resetting
    (gbc:gbc-step-frames m 5)
    (let* ((fc-before (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
           (bg-bytes (chroma-hot-patch-palette m :bg 0 '("#FFFFFF" "#F80000" "#00F800" "#0000F8")))
           (obj-bytes (chroma-hot-patch-palette m :obj 1 '(#x7FFF #x001F #x03E0 #x7C00)))
           (fc-after (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
           (read-bg (gbc:gbc-read-region m :bgp 0 8))
           (read-obj (gbc:gbc-read-region m :obp 8 8)))
      (multiple-value-bind (bg-pals obj-pals) (gbc:gbc-palettes m)
        (let ((bg0-rgb (gbc:palette-colors-rgb555 (nth 0 bg-pals)))
              (obj1-rgb (gbc:palette-colors-rgb555 (nth 1 obj-pals))))
          (check "chroma-hot-patch-palette updates BGP/OBP RAM live with zero frame reset"
                 (and (= fc-before 5)
                      (= fc-after 5)
                      (= (length bg-bytes) 8)
                      (= (length obj-bytes) 8)
                      (equalp read-bg bg-bytes)
                      (equalp read-obj obj-bytes)
                      (= (aref bg0-rgb 0) #x7FFF)
                      (= (aref bg0-rgb 1) #x001F)
                      (= (aref bg0-rgb 2) #x03E0)
                      (= (aref bg0-rgb 3) #x7C00)
                      (= (aref obj1-rgb 0) #x7FFF)
                      (= (aref obj1-rgb 1) #x001F))))))

    ;; Test save-before-reload + restore-slot round-trip
    (chroma-compile-and-load 'chroma-demo :machine m
                             :save-before-reload "before-reload"
                             :restore-slot "before-reload")
    (check "chroma-compile-and-load preserves frame state across save-before-reload & restore-slot"
           (= (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)) 5))))

;;; ---------------------------------------------------------------------------
;;; 3. Section Hot-Patching, Live Eval & Section Disassembly
;;; ---------------------------------------------------------------------------

(defun build-patch-test-program ()
  (let ((prog (with-chroma-program (p "PATCH-TEST" :title "PATCHTEST")
                (defproc Entry (:bank :rom0 :fixed-address #x0150)
                  (emit-asm :call 'PatchTarget)
                  (emit-asm :jp 'Entry))
                (defproc PatchTarget (:bank :rom0)
                  (dotimes (i 6) (emit-asm :nop))
                  (emit-asm :ret)))))
    (assemble-program prog)))

(defun test-hot-patch-section-and-eval ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (prog (chroma-compile-and-load (build-patch-test-program) :machine m))
         (sec (find-section 'PatchTarget prog))
         (cap (section-slot-capacity sec)))
    (multiple-value-bind (insns total-cycles byte-len)
        (chroma-disassemble-section prog 'PatchTarget)
      (check "chroma-disassemble-section decodes SM83 instructions with byte length and total cycles"
             (and (= byte-len 7)
                  (= (length insns) 7)
                  (= total-cycles (+ (* 6 4) 16))
                  (stringp (getf (first insns) :formatted)))))

    ;; Smaller replacement fits inside slot capacity -> :patched
    (let* ((small-tmp (with-chroma-program (tp "SMALL")
                        (defproc PatchTarget (:bank :rom0)
                          (emit-asm :inc :a)
                          (emit-asm :inc :a)
                          (emit-asm :ret))))
           (small-sec (first (program-sections small-tmp))))
      (multiple-value-bind (status rom-off bank addr len)
          (chroma-hot-patch-section prog 'PatchTarget small-sec m)
        (let ((live-bytes (and rom-off (gbc:gbc-read-region m :rom rom-off 3))))
          (check "chroma-hot-patch-section patches proc in-place when <= slot capacity"
                 (and (eq status :patched)
                      (integerp rom-off)
                      (= bank 0)
                      (= addr (section-resolved-address sec))
                      (>= len 3)
                      (equalp live-bytes #(#x3C #x3C #xC9)))))))

    ;; Oversized replacement exceeds slot capacity -> :reload-required
    (let* ((big-tmp (with-chroma-program (tp "BIG")
                      (defproc PatchTarget (:bank :rom0)
                        (emit-space (+ cap 64) 0))))
           (big-sec (first (program-sections big-tmp))))
      (multiple-value-bind (status rom-off bank addr len)
          (chroma-hot-patch-section prog 'PatchTarget big-sec m)
        (check "chroma-hot-patch-section returns :reload-required when replacement exceeds slot capacity"
               (and (eq status :reload-required)
                    (null rom-off) (null bank) (null addr) (null len)))))

    ;; chroma-eval-form live palette patch & live defproc patch
    (let* ((pal-res (chroma-eval-form
                     "(defpalette :bg2 :bg 2 (\"#FFFFFF\" \"#F80000\" \"#0000F8\" \"#000000\"))"
                     :machine m))
           (proc-res (chroma-eval-form
                      "(defproc PatchTarget (:bank :rom0) (emit-asm :dec :a) (emit-asm :ret))"
                      :machine m :program prog)))
      (check "chroma-eval-form dispatches live defpalette and defproc hot-patches"
             (and (eq (getf pal-res :action) :palette-patched)
                  (= (getf pal-res :index) 2)
                  (eq (getf proc-res :action) :section-patched)
                  (= (aref (gbc:gbc-read-region m :rom (getf proc-res :rom-offset) 2) 0) #x3D)
                  (= (aref (gbc:gbc-read-region m :rom (getf proc-res :rom-offset) 2) 1) #xC9))))))

;;; ---------------------------------------------------------------------------
;;; 4. CHROMA MCP Extension Tools & Generix Commands
;;; ---------------------------------------------------------------------------

(defun test-chroma-mcp-tools ()
  (register-chroma-mcp-tools)
  (let* ((m (gbc:make-mock-gbc-machine))
         (srv (make-instance 'gbc:gbc-mcp-server :machine m)))
    (let* ((listed (rpc-call srv 1 "tools/list"))
           (tools (jget listed "result" "tools"))
           (names (when (vectorp tools)
                    (loop for tool across tools collect (jget tool "name")))))
      (check "tools/list exposes all 20 tools (16 built-in GBC + 4 CHROMA extension tools)"
             (and (= (length names) 20)
                  (every (lambda (n) (member n names :test #'string=))
                         '("chroma_compile" "chroma_eval"
                           "chroma_inspect_program" "chroma_disassemble_proc")))))

    ;; chroma_compile (registered chroma-demo)
    (let* ((r (tool-call srv 2 "chroma_compile" (gbc::%jobj "program" "chroma-demo")))
           (p (tool-payload r)))
      (check "chroma_compile compiles & loads chroma-demo and returns program summary"
             (and (eq (jget r "result" "isError") :false)
                  (eq (jget p "loaded") t)
                  (>= (jget p "rom_bytes") 32768)
                  (> (jget p "symbol_count") 0)
                  (vectorp (jget p "banks"))
                  (> (length (jget p "sections")) 0)
                  (> (length (jget p "palettes")) 0)
                  (> (length (jget p "tiles")) 0)
                  (> (length (jget p "blobs")) 0))))

    ;; chroma_inspect_program
    (let* ((r (tool-call srv 3 "chroma_inspect_program" (gbc::%jobj)))
           (p (tool-payload r)))
      (check "chroma_inspect_program returns active CHROMA program metadata and bank report"
             (and (eq (jget r "result" "isError") :false)
                  (string-equal (jget p "name") "CHROMA-DEMO")
                  (>= (jget p "rom_bytes") 32768)
                  (vectorp (jget p "banks")))))

    ;; chroma_disassemble_proc
    (let* ((r (tool-call srv 4 "chroma_disassemble_proc" (gbc::%jobj "section" "MainLoop")))
           (p (tool-payload r)))
      (check "chroma_disassemble_proc returns structured SM83 disassembly, byte size, and cycles"
             (and (eq (jget r "result" "isError") :false)
                  (> (jget p "instruction_count") 0)
                  (> (jget p "byte_length") 0)
                  (> (jget p "total_cycles") 0)
                  (vectorp (jget p "instructions"))
                  (stringp (jget p "text"))
                  (plusp (length (jget p "text"))))))

    ;; chroma_eval (live zero-reset palette patch)
    (let* ((r (tool-call srv 5 "chroma_eval"
                         (gbc::%jobj "source"
                                     "(defpalette :bg0 :bg 0 (\"#FFFFFF\" \"#F80000\" \"#008000\" \"#000000\"))")))
           (p (tool-payload r))
           (r-pals (tool-call srv 6 "gbc_palettes"))
           (p-pals (tool-payload r-pals)))
      (check "chroma_eval hot-patches live palette visible via gbc_palettes"
             (and (eq (jget r "result" "isError") :false)
                  (string= (jget p "action") "palette_patched")
                  (= (jget p "index") 0)
                  (= (jget p-pals "bg" 0 "rgb555" 0) #x7FFF)
                  (= (jget p-pals "bg" 0 "rgb555" 1) #x001F))))

    ;; chroma_compile with inline source
    (let* ((inline-src "(defchroma-program mcp-inline-rom (:title \"MCPINLINE\")
                          (defproc Entry (:bank :rom0 :fixed-address #x0150)
                            (emit-asm :xor :a)
                            (emit-asm :inc :a)
                            (emit-asm :jp 'Entry)))")
           (r (tool-call srv 7 "chroma_compile" (gbc::%jobj "source" inline-src)))
           (p (tool-payload r)))
      (check "chroma_compile compiles and loads inline CHROMA Lisp source"
             (and (eq (jget r "result" "isError") :false)
                  (eq (jget p "loaded") t)
                  (string-equal (jget p "name") "MCP-INLINE-ROM")
                  (>= (jget p "rom_bytes") 32768))))

    ;; Generix command registration
    (check "Generix commands chroma-build-and-run and chroma-reload-demo are registered"
           (and (proto:find-command 'chroma-build-and-run)
                (proto:find-command 'chroma-reload-demo)))))

;;; ---------------------------------------------------------------------------
;;; 5. Live SameBoy End-to-End Check (When libgenerix_gbc.so Is Available)
;;; ---------------------------------------------------------------------------

(defun test-live-sameboy-e2e ()
  (cond
    ((not (gbc:sameboy-available-p))
     (format t "~&[INFO] SameBoy shared library not built here; skipping live SameBoy E2E checks.~%"))
    (t
     (let ((sb (gbc:make-sameboy-machine :model :cgb-e)))
       (unwind-protect
            (progn
              (chroma-compile-and-load 'chroma-demo :machine sb)
              ;; Run past CGB boot ROM until CGB mode + LCD on + consecutive $C000 ticks
              ;; (SameBoy randomizes CGB WRAM on power-on).
              (let ((prev nil) (streak 0))
                (loop repeat 240
                      do (gbc:gbc-step-frame sb)
                         (let* ((cpu (gbc:gbc-snapshot-cpu sb))
                                (cur (gbc:gbc-read-u8 sb #xC000)))
                           (if (and (gbc:cpu-cgb-mode-p cpu)
                                    (logbitp 7 (gbc:cpu-lcdc cpu))
                                    (>= (gbc:cpu-pc cpu) #x0040)
                                    prev
                                    (= cur (logand (1+ prev) #xFF)))
                               (incf streak)
                               (setf streak 0))
                           (setf prev cur))
                      until (>= streak 2)))
              (gbc:gbc-step-frames sb 2)

              (let ((cpu (gbc:gbc-snapshot-cpu sb)))
                (check "SameBoy boots pure-Lisp chroma-demo in CGB mode"
                       (gbc:cpu-cgb-mode-p cpu)))

              (let ((w1 (gbc:gbc-read-u8 sb #xC000)))
                (gbc:gbc-step-frames sb 8)
                (let ((w2 (gbc:gbc-read-u8 sb #xC000)))
                  (check "SameBoy WRAM $C000 frame counter increments every frame"
                         (and (/= w1 w2)
                              (> (mod (- w2 w1) 256) 0)))))

              (let* ((sprites (gbc:gbc-oam-entries sb))
                     (visible (count-if #'gbc:sprite-visible-p sprites))
                     (octets (gbc:gbc-framebuffer-octets sb)))
                (check "SameBoy displays >= 4 visible sprites and non-blank framebuffer pixels"
                       (and (>= visible 4)
                            (> (distinct-octet-count octets) 4))))

              ;; Hold D-pad :right + :down and verify Sprite 0 moves in OAM
              (let* ((sp0-before (find 0 (gbc:gbc-oam-entries sb) :key #'gbc:sprite-index))
                     (x0 (gbc:sprite-x sp0-before))
                     (y0 (gbc:sprite-y sp0-before)))
                (setf (gbc:gbc-key-mask sb) (logior gbc:+gbc-key-right+ gbc:+gbc-key-down+))
                (gbc:gbc-step-frames sb 8)
                (setf (gbc:gbc-key-mask sb) 0)
                (gbc:gbc-step-frames sb 2)
                (let* ((sp0-after (find 0 (gbc:gbc-oam-entries sb) :key #'gbc:sprite-index))
                       (x1 (gbc:sprite-x sp0-after))
                       (y1 (gbc:sprite-y sp0-after)))
                  (check "SameBoy D-pad :right + :down moves Sprite 0 in OAM"
                         (and sp0-before sp0-after (> x1 x0) (> y1 y0)))))

              ;; Live palette hot-patch on SameBoy with ZERO frame reset
              (let ((fc-before (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu sb)))
                    (w-before (gbc:gbc-read-u8 sb #xC000)))
                (chroma-hot-patch-palette sb :bg 0 '("#F80000" "#00F800" "#0000F8" "#000000"))
                (let ((bg0-now (multiple-value-bind (bg-pals obj-pals) (gbc:gbc-palettes sb)
                                 (declare (ignore obj-pals))
                                 (gbc:palette-colors-rgb555 (first bg-pals))))
                      (fc-now (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu sb))))
                  (gbc:gbc-step-frames sb 2)
                  (let ((fc-after (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu sb)))
                        (w-after (gbc:gbc-read-u8 sb #xC000)))
                    (check "SameBoy chroma-hot-patch-palette live-changes BG palette 0 without resetting frame counter"
                           (and (= fc-now fc-before)
                                (= fc-after (+ fc-before 2))
                                (/= w-after w-before)
                                (= (aref bg0-now 0) #x001F)
                                (= (aref bg0-now 1) #x03E0)
                                (= (aref bg0-now 2) #x7C00)
                                (= (aref bg0-now 3) #x0000)))))))
         (ignore-errors (gbc:gbc-close sb)))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-studio")
  (test-chroma-demo-rom)
  (test-compile-load-and-palette-patch)
  (test-hot-patch-section-and-eval)
  (test-chroma-mcp-tools)
  (test-live-sameboy-e2e))
