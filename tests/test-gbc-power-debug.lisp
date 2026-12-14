;;;; Standalone test suite for Wave 4 Track 4:
;;;; Emulator Power Debugger (RAM Search/Watch, PPU Layer Toggles, Fast-Forward,
;;;; Motif ui-gbc-ram-search-view & MCP tools `gbc_ram_search` / `gbc_ppu_layers`).
;;;;
;;;; Works both standalone and after integration wires generix.asd.
;;;; Run with:
;;;;   sbcl --noinform --non-interactive --load tests/test-gbc-power-debug.lisp

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(let* ((root (make-pathname :name nil :type nil :version nil
                            :directory (butlast (pathname-directory *load-truename*))
                            :defaults *load-truename*)))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/gbc-studio")
  (let ((sym (find-symbol "MAKE-GBC-RAM-SEARCH" :generix.gbc-studio)))
    (unless (and sym (fboundp sym))
      (load (merge-pathnames "apps/gbc-studio/power-debug.lisp" root)))))

(defpackage #:generix.gbc-power-debug-tests
  (:use #:cl #:generix.test-helpers #:generix.gbc-studio
        #:generix.ui #:generix.canvas #:generix.theme))

(in-package #:generix.gbc-power-debug-tests)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun fnv1a-octets (octets)
  (let ((h #x811C9DC5))
    (declare (type (unsigned-byte 32) h))
    (loop for b across octets do
      (setf h (logand (* (logxor h b) #x01000193) #xFFFFFFFF)))
    h))

(defun make-layers-test-cgb-rom ()
  "Self-contained 32 KiB CGB ROM rendering blue BG tile rows ($9800) + red OAM Sprite 0 ($FE00)."
  (let ((rom (make-array 32768 :element-type '(unsigned-byte 8) :initial-element #xFF))
        (logo #(#xCE #xED #x66 #x66 #xCC #x0D #x00 #x0B #x03 #x73 #x00 #x83 #x00 #x0C #x00 #x0D
                #x00 #x08 #x11 #x1F #x88 #x89 #x00 #x0E #xDC #xCC #x6E #xE6 #xDD #xDD #xD9 #x99
                #xBB #xBB #x67 #x63 #x6E #x0E #xEC #xCC #xDD #xDC #x99 #x9F #xBB #xB9 #x33 #x3E))
        (code #(#xF3 #x31 #xFE #xFF
                ;; Safe LCD off ($0154..$0162)
                #xF0 #x40 #xCB #x7F #x28 #x09
                #xF0 #x44 #xFE #x90 #x38 #xFA
                #xAF #xE0 #x40
                ;; BG palette 0 from $01C0 ($0163..$0171)
                #x3E #x80 #xE0 #x68 #x21 #xC0 #x01 #x06 #x08
                #x2A #xE0 #x69 #x05 #x20 #xFA
                ;; OBJ palette 0 from $01C8 ($0172..$0180)
                #x3E #x80 #xE0 #x6A #x21 #xC8 #x01 #x06 #x08
                #x2A #xE0 #x6B #x05 #x20 #xFA
                ;; Solid color-3 tile #1 at $8010..$801F ($0181..$018B)
                #x21 #x10 #x80 #x06 #x10 #x3E #xFF
                #x22 #x05 #x20 #xFC
                ;; Fill $9800..$98FF with tile #1 ($018C..$0196)
                #x21 #x00 #x98 #x06 #x00 #x3E #x01
                #x22 #x05 #x20 #xFC
                ;; Sprite 0 at $FE00: Y=48, X=48, tile=1, flags=0 ($0197..$01A2)
                #x21 #x00 #xFE #x3E #x30 #x22 #x22 #x3E #x01 #x22 #xAF #x22
                ;; LCD ON ($93: LCD+BG+OBJ) & infinite loop ($01A3..$01A8)
                #x3E #x93 #xE0 #x40 #x18 #xFE))
        (bg-pal  #(#xFF #x7F #x00 #x7C #x00 #x7C #x00 #x7C))
        (obj-pal #(#x00 #x00 #x1F #x00 #x1F #x00 #x1F #x00)))
    ;; Entry stub $0100: NOP; JP $0150
    (setf (aref rom #x0100) #x00
          (aref rom #x0101) #xC3
          (aref rom #x0102) #x50
          (aref rom #x0103) #x01)
    (replace rom logo :start1 #x0104)
    (loop for i from #x0134 to #x014C do (setf (aref rom i) 0))
    (loop for ch across "LAYERTEST" for i from #x0134 do (setf (aref rom i) (char-code ch)))
    (setf (aref rom #x0143) #xC0
          (aref rom #x0147) #x19
          (aref rom #x0148) #x00
          (aref rom #x0149) #x00)
    (let ((chk 0))
      (loop for a from #x0134 to #x014C
            do (setf chk (logand (- chk (aref rom a) 1) #xFF)))
      (setf (aref rom #x014D) chk))
    (replace rom code    :start1 #x0150)
    (replace rom bg-pal  :start1 #x01C0)
    (replace rom obj-pal :start1 #x01C8)
    rom))

(defun call-mcp-tool (server tool-name args-alist)
  (let ((args (make-hash-table :test 'equal)))
    (loop for (k . v) in args-alist do (setf (gethash k args) v))
    (let* ((params (let ((ht (make-hash-table :test 'equal)))
                     (setf (gethash "name" ht) tool-name
                           (gethash "arguments" ht) args)
                     ht))
           (req (let ((ht (make-hash-table :test 'equal)))
                  (setf (gethash "jsonrpc" ht) "2.0"
                        (gethash "id" ht) 1
                        (gethash "method" ht) "tools/call"
                        (gethash "params" ht) params)
                  ht))
           (resp (dispatch-mcp-request server req))
           (result (gethash "result" resp))
           (content (and result (gethash "content" result)))
           (text (and (vectorp content) (plusp (length content))
                      (gethash "text" (aref content 0)))))
      (and text (generix.json:parse-json text)))))

;;; ---------------------------------------------------------------------------
;;; 1. RAM Search (:U8 and :U16, All 8 Ops, WRAM + HRAM)
;;; ---------------------------------------------------------------------------

(defun test-ram-search ()
  (let ((m (make-mock-gbc-machine))
        (s8 (make-gbc-ram-search :width :u8 :start #xC000 :end #xDFFF :include-hram-p t))
        (s8-nohram (make-gbc-ram-search :width :u8 :start #xC000 :end #xDFFF :include-hram-p nil))
        (s16 (make-gbc-ram-search :width :u16 :start #xC000 :end #xDFFF :include-hram-p nil)))
    ;; Seed distinct WRAM + HRAM bytes
    (gbc-write-u8 m #xC123 10)
    (gbc-write-u8 m #xC124 50)
    (gbc-write-u8 m #xC125 50)
    (gbc-write-u8 m #xFF90 77)
    (let ((init-cnt (ram-search-reset s8 m))
          (nohram-cnt (ram-search-reset s8-nohram m)))
      (run-check "ram-search-reset covers WRAM ($C000..$DFFF) + optional HRAM ($FF80..$FFFE)"
        (and (eq (ram-search-width s8) :u8)
             (= init-cnt (+ 8192 127))
             (= (ram-search-count s8) (+ 8192 127))
             (= nohram-cnt 8192))))

    ;; Mutate targets and exercise :changed, :increased, :less, :equal across sequential steps
    (gbc-write-u8 m #xC123 20)  ; changed (10 -> 20)
    (gbc-write-u8 m #xC124 40)  ; changed (50 -> 40)
    (gbc-write-u8 m #xFF90 99)  ; HRAM changed (77 -> 99)
    (run-check "ram-search-filter narrows via :changed -> :increased -> :less -> :equal to exact WRAM $C123"
      (let ((c1 (ram-search-filter s8 m :changed)))
        ;; Advance $C123 and $FF90 upward while leaving $C124 unchanged
        (gbc-write-u8 m #xC123 25)
        (gbc-write-u8 m #xFF90 110)
        (let* ((c2 (ram-search-filter s8 m :increased))
               (c3 (ram-search-filter s8 m :less 50))
               (c4 (ram-search-filter s8 m :equal 25))
               (res (ram-search-results s8 :limit 16))
               (first-row (first res)))
          (and (= c1 3)
               (= c2 2) ; $C123 (25) and $FF90 (110)
               (= c3 1) ; $C123 (25)
               (= c4 1)
               (= (length res) 1)
               (= (getf first-row :address) #xC123)
               (= (getf first-row :value) 25)
               (= (getf first-row :prev) 25)))))

    ;; Verify :unchanged, :decreased, :greater, :not-equal, and HRAM inclusion
    (ram-search-reset s8 m)
    (gbc-write-u8 m #xC124 30)  ; decreased (40 -> 30)
    (gbc-write-u8 m #xFF90 120) ; increased (99 -> 120)
    (run-check "ram-search-filter supports :decreased, :greater, :not-equal, :unchanged, and HRAM matches"
      (let* ((dec-cnt (ram-search-filter s8 m :decreased))
             (dec-row (first (ram-search-results s8))))
        ;; Reset and test :greater + :not-equal + :unchanged finding HRAM $FF90 (120)
        (ram-search-reset s8 m)
        (let* ((gt-cnt (ram-search-filter s8 m :greater 100))
               (ne-cnt (ram-search-filter s8 m :not-equal 255))
               (un-cnt (ram-search-filter s8 m :unchanged))
               (hram-row (find #xFF90 (ram-search-results s8)
                               :key (lambda (r) (getf r :address)))))
          (and (= dec-cnt 1)
               (= (getf dec-row :address) #xC124)
               (= (getf dec-row :value) 30)
               (= (getf dec-row :prev) 40)
               (>= gt-cnt 1)
               (>= ne-cnt 1)
               (= un-cnt ne-cnt)
               hram-row
               (= (getf hram-row :value) 120)))))

    ;; Verify :u16 little-endian search
    (gbc-write-u8 m #xC200 #x34)
    (gbc-write-u8 m #xC201 #x12) ; #x1234
    (ram-search-reset s16 m)
    (gbc-write-u8 m #xC200 #x50)
    (gbc-write-u8 m #xC201 #x12) ; #x1250
    (run-check "ram-search-filter supports :u16 little-endian narrowing"
      (let* ((c1 (ram-search-filter s16 m :increased))
             (c2 (ram-search-filter s16 m :equal #x1250))
             (row (first (ram-search-results s16))))
        (and (eq (ram-search-width s16) :u16)
             (>= c1 1)
             (= c2 1)
             (= (getf row :address) #xC200)
             (= (getf row :value) #x1250))))))

;;; ---------------------------------------------------------------------------
;;; 2. RAM Watch & Fast-Forward Helpers
;;; ---------------------------------------------------------------------------

(defun test-ram-watch-and-fast-forward ()
  (let ((m (make-mock-gbc-machine))
        (w (make-gbc-ram-watch)))
    (gbc-write-u8 m #xC010 42)
    (gbc-write-u8 m #xC020 #xCD)
    (gbc-write-u8 m #xC021 #xAB) ; #xABCD
    (ram-watch-add w #xC010 :label "HP" :width :u8)
    (ram-watch-add w #xC020 :label "Score" :width :u16)
    (run-check "gbc-ram-watch tracks live :u8/:u16 reads and supports update/remove"
      (let* ((entries (ram-watch-entries w))
             (vals1 (ram-watch-read-all w m)))
        (gbc-write-u8 m #xC010 99)
        (let* ((vals2 (ram-watch-read-all w m))
               (removed (ram-watch-remove w #xC010))
               (rem-miss (ram-watch-remove w #xC010)))
          (and (= (length entries) 2)
               (= (getf (first vals1) :value) 42)
               (= (getf (second vals1) :value) #xABCD)
               (= (getf (first vals2) :value) 99)
               removed
               (not rem-miss)
               (= (length (ram-watch-entries w)) 1)))))

    (run-check "*gbc-fast-forward-rates* and gbc-fast-forward-multiplier work on rates and machines"
      (let ((d0 (gbc-fast-forward-multiplier m)))
        (setf (gbc-fast-forward-multiplier m) 4)
        (let ((d4 (gbc-fast-forward-multiplier m)))
          (setf (gbc-fast-forward-multiplier m) :2x)
          (and (equalp *gbc-fast-forward-rates* #(1 2 4))
               (= d0 1)
               (= d4 4)
               (= (gbc-fast-forward-multiplier m) 2)
               (= (gbc-fast-forward-multiplier :4x) 4)
               (= (gbc-fast-forward-multiplier :normal) 1)))))))

;;; ---------------------------------------------------------------------------
;;; 3. PPU Layer Toggles (Mock + Live SameBoy Framebuffer Proof)
;;; ---------------------------------------------------------------------------

(defun test-ppu-layer-toggles ()
  (let ((m (make-mock-gbc-machine)))
    (run-check "PPU layer mask defaults to +gbc-layer-all+ (7) and toggles cleanly on mock-gbc-machine"
      (let* ((m0 (gbc-layer-mask m))
             (m1 (gbc-toggle-layer m :bg))
             (m2 (gbc-toggle-layer m :obj))
             (m3 (gbc-toggle-layer m :window))
             (m4 (setf (gbc-layer-mask m) #xFF)))
        (and (= +gbc-layer-bg+ 1)
             (= +gbc-layer-obj+ 2)
             (= +gbc-layer-window+ 4)
             (= +gbc-layer-all+ 7)
             (= m0 7)
             (= m1 6)
             (= m2 4)
             (= m3 0)
             (= m4 7)
             (= (gbc-layer-mask m) 7)))))

  (when (and (sameboy-available-p)
             (generix.gbc-studio::%layer-foreign-available-p))
    (let ((m (make-sameboy-machine :model :cgb-e)))
      (unwind-protect
           (progn
             (gbc-load-rom-octets m (make-layers-test-cgb-rom) :title "LAYERTEST")
             ;; Wait >= 90 frames for CGB boot ROM completion
             (gbc-step-frames m 90)
             (let ((mask-init (gbc-layer-mask m))
                   (h-all (fnv1a-octets (gbc-framebuffer-octets m))))
               ;; Disable BG -> only OBJ remains
               (gbc-toggle-layer m :bg)
               (gbc-step-frames m 2)
               (let ((mask-no-bg (gbc-layer-mask m))
                     (h-no-bg (fnv1a-octets (gbc-framebuffer-octets m))))
                 ;; Re-enable BG, disable OBJ -> only BG remains
                 (setf (gbc-layer-mask m) +gbc-layer-bg+)
                 (gbc-step-frames m 2)
                 (let ((mask-no-obj (gbc-layer-mask m))
                       (h-no-obj (fnv1a-octets (gbc-framebuffer-octets m))))
                   ;; Restore all layers
                   (setf (gbc-layer-mask m) +gbc-layer-all+)
                   (gbc-step-frames m 2)
                   (run-check "Live SameBoy: disabling BG and OBJ measurably alters framebuffer FNV-1a hash"
                     (and (= mask-init +gbc-layer-all+)
                          (= mask-no-bg (logior +gbc-layer-obj+ +gbc-layer-window+))
                          (= mask-no-obj +gbc-layer-bg+)
                          (= (gbc-layer-mask m) +gbc-layer-all+)
                          (/= h-all h-no-bg)
                          (/= h-all h-no-obj)
                          (/= h-no-bg h-no-obj)))))))
        (gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 4. MCP Tools (`gbc_ram_search` & `gbc_ppu_layers`)
;;; ---------------------------------------------------------------------------

(defun test-power-debug-mcp-tools ()
  (register-gbc-power-debug-mcp-tools)
  (let* ((m (make-mock-gbc-machine))
         (srv (make-instance 'gbc-mcp-server :machine m))
         (tool-names (map 'list (lambda (d) (gethash "name" d)) (gbc-mcp-tool-definitions))))
    (run-check "gbc_ram_search and gbc_ppu_layers are registered in gbc-mcp-tool-definitions"
      (and (member "gbc_ram_search" tool-names :test #'string=)
           (member "gbc_ppu_layers" tool-names :test #'string=)))

    (gbc-write-u8 m #xC050 10)
    (let ((r0 (call-mcp-tool srv "gbc_ram_search" '(("action" . "reset") ("width" . "u8")))))
      (gbc-write-u8 m #xC050 25)
      (let* ((r1 (call-mcp-tool srv "gbc_ram_search" '(("action" . "filter") ("op" . "increased"))))
             (r2 (call-mcp-tool srv "gbc_ram_search" '(("action" . "filter") ("op" . "equal") ("value" . 25))))
             (r3 (call-mcp-tool srv "gbc_ram_search" '(("action" . "results") ("limit" . 8))))
             (rows (and r3 (gethash "results" r3)))
             (row0 (and (vectorp rows) (plusp (length rows)) (aref rows 0))))
        (run-check "MCP gbc_ram_search narrows candidates via reset -> filter -> results"
          (and r0 (= (gethash "count" r0) (+ 8192 127))
               r1 (= (gethash "count" r1) 1)
               r2 (= (gethash "count" r2) 1)
               row0
               (= (gethash "address" row0) #xC050)
               (= (gethash "value" row0) 25)
               (= (gethash "prev" row0) 25)))))

    (let ((q0 (call-mcp-tool srv "gbc_ppu_layers" nil))
          (q1 (call-mcp-tool srv "gbc_ppu_layers" '(("bg" . :false))))
          (q2 (call-mcp-tool srv "gbc_ppu_layers" '(("bg" . t) ("obj" . :false)))))
      (run-check "MCP gbc_ppu_layers queries and toggles BG/OBJ/Window bits cleanly"
        (and q0 (= (gethash "mask" q0) 7) (eq (gethash "bg" q0) t)
             q1 (= (gethash "mask" q1) 6) (eq (gethash "bg" q1) :false) (eq (gethash "obj" q1) t)
             q2 (= (gethash "mask" q2) 5) (eq (gethash "bg" q2) t) (eq (gethash "obj" q2) :false)
             (= (gbc-layer-mask m) 5))))))

;;; ---------------------------------------------------------------------------
;;; 5. Motif `ui-gbc-ram-search-view` Render, Interaction & 0-B Idle Gate
;;; ---------------------------------------------------------------------------

(defun test-ui-ram-search-view ()
  (let* ((m (make-mock-gbc-machine))
         (view (make-instance 'ui-gbc-ram-search-view :machine m))
         (root (make-instance 'ui-root :children (list view)))
         (canvas (make-rgba-canvas 320 280))
         (theme (active-theme)))
    (unwind-protect
         (progn
           (gbc-write-u8 m #xC010 77)
           (ram-watch-add (generix.gbc-studio::%pd-view-watch view) #xC010 :label "TestVar")
           (ui-layout root 0 0 320 280)
           (ui-render root canvas theme root)

           ;; Verify non-blank pixels rendered
           (let* ((n (* 320 280 4))
                  (octs (make-array n :element-type '(unsigned-byte 8)))
                  (sap (canvas-sap canvas)))
             (dotimes (i n) (setf (aref octs i) (sb-sys:sap-ref-8 sap i)))
             (run-check "ui-gbc-ram-search-view lays out and renders visible Motif controls & text"
               (and (>= (ui-w view) 260)
                    (>= (ui-h view) 240)
                    (> (distinct-octet-count octs) 4))))

           ;; Click BG pill (pad=6, px = 6 + 38 = 44, py = 6) -> toggles BG off
           (ui-handle-pointer view :press (+ (ui-x view) 50) (+ (ui-y view) 12) 272 0)
           ;; Click RESET button (pad=6, bx = 6, row2 = 32) -> initializes search
           (ui-handle-pointer view :press (+ (ui-x view) 16) (+ (ui-y view) 38) 272 0)
           (ui-render root canvas theme root)
           (run-check "ui-gbc-ram-search-view pointer clicks toggle PPU layers and trigger RAM search RESET"
             (and (= (gbc-layer-mask m) 6)
                  (= (ram-search-count (generix.gbc-studio::%pd-view-search view)) (+ 8192 127))))

           ;; 0-B idle allocation gate: cache check & repeated idle render allocate 0 B
           (loop repeat 8 do
             (generix.gbc-studio::%pd-view-ensure-cache view)
             (ui-render view canvas theme root))
           (sb-ext:gc :full t)
           (let ((c0 (sb-ext:get-bytes-consed)))
             (loop repeat 1024 do
               (generix.gbc-studio::%pd-view-ensure-cache view))
             (let ((cache-bytes (- (sb-ext:get-bytes-consed) c0))
                   (r0 (sb-ext:get-bytes-consed)))
               (loop repeat 64 do
                 (ui-render view canvas theme root))
               (let ((render-bytes (- (sb-ext:get-bytes-consed) r0)))
                 (run-check "ui-gbc-ram-search-view maintains 0-B idle cache & render allocation"
                   (and (zerop cache-bytes)
                        (zerop render-bytes)))))))
      (destroy-rgba-canvas canvas))))

;;; ---------------------------------------------------------------------------
;;; Entry Point
;;; ---------------------------------------------------------------------------

(with-checks ("gbc-power-debugger")
  (test-ram-search)
  (test-ram-watch-and-fast-forward)
  (test-ppu-layer-toggles)
  (test-power-debug-mcp-tools)
  (test-ui-ram-search-view))
