;;;; SameBoy Foreign Backend (SB-ALIEN) for CHROMA Studio.
;;;;
;;;; Lazily loads build/libgenerix_gbc.so (ABI v1) and implements every generic
;;;; of GBC-MACHINE-PROTOCOL on SAMEBOY-MACHINE. Never errors at load time if
;;;; the shared library has not been built yet.

(in-package #:generix.gbc-studio)

;;; ---------------------------------------------------------------------------
;;; 1. Foreign Types & Routines (c/gbc_sameboy_shim.h, ABI v1)
;;; ---------------------------------------------------------------------------

(defconstant +gx-gbc-shim-abi-version+ 1)

(defconstant +gx-gbc-model-cgb-e+ 0)
(defconstant +gx-gbc-model-cgb-c+ 1)
(defconstant +gx-gbc-model-dmg-b+ 2)
(defconstant +gx-gbc-model-mgb+   3)
(defconstant +gx-gbc-model-agb-a+ 4)

(defconstant +gx-gbc-region-bus+      0)
(defconstant +gx-gbc-region-rom+      1)
(defconstant +gx-gbc-region-wram+     2)
(defconstant +gx-gbc-region-vram+     3)
(defconstant +gx-gbc-region-oam+      4)
(defconstant +gx-gbc-region-hram+     5)
(defconstant +gx-gbc-region-io+       6)
(defconstant +gx-gbc-region-cart-ram+ 7)
(defconstant +gx-gbc-region-bgp+      8)
(defconstant +gx-gbc-region-obp+      9)

(defconstant +gx-gbc-stop-none+             0)
(defconstant +gx-gbc-stop-frame+            1)
(defconstant +gx-gbc-stop-step+             2)
(defconstant +gx-gbc-stop-scanline+         3)
(defconstant +gx-gbc-stop-breakpoint+       4)
(defconstant +gx-gbc-stop-watchpoint-read+  5)
(defconstant +gx-gbc-stop-watchpoint-write+ 6)
(defconstant +gx-gbc-stop-cycle-limit+      7)
(defconstant +gx-gbc-stop-error+            8)

(defconstant +gx-gbc-watch-read+  1)
(defconstant +gx-gbc-watch-write+ 2)

(defconstant +gx-gbc-pal-none+ 0)
(defconstant +gx-gbc-pal-bg+   1)
(defconstant +gx-gbc-pal-obj+  2)
(defconstant +gx-gbc-pal-auto+ 3)

(sb-alien:define-alien-type gx-gbc-cpu-state
  (sb-alien:struct gx-gbc-cpu-state
    (af               (sb-alien:unsigned 16))
    (bc               (sb-alien:unsigned 16))
    (de               (sb-alien:unsigned 16))
    (hl               (sb-alien:unsigned 16))
    (sp               (sb-alien:unsigned 16))
    (pc               (sb-alien:unsigned 16))
    (ime              (sb-alien:unsigned 8))
    (halted           (sb-alien:unsigned 8))
    (cgb-mode         (sb-alien:unsigned 8))
    (double-speed     (sb-alien:unsigned 8))
    (rom-bank         (sb-alien:unsigned 16))
    (rom0-bank        (sb-alien:unsigned 16))
    (vram-bank        (sb-alien:unsigned 8))
    (wram-bank        (sb-alien:unsigned 8))
    (sram-bank        (sb-alien:unsigned 8))
    (ly               (sb-alien:unsigned 8))
    (lcdc             (sb-alien:unsigned 8))
    (stat             (sb-alien:unsigned 8))
    (scx              (sb-alien:unsigned 8))
    (scy              (sb-alien:unsigned 8))
    (wx               (sb-alien:unsigned 8))
    (wy               (sb-alien:unsigned 8))
    (if-reg           (sb-alien:unsigned 8))
    (ie-reg           (sb-alien:unsigned 8))
    (total-cycles     (sb-alien:unsigned 64))
    (frame-count      (sb-alien:unsigned 64))
    (frame-cpu-usage  sb-alien:double)
    (second-cpu-usage sb-alien:double)))

(sb-alien:define-alien-type gx-gbc-stop-info
  (sb-alien:struct gx-gbc-stop-info
    (reason     (sb-alien:unsigned 32))
    (bp-id      (sb-alien:signed 32))
    (pc         (sb-alien:unsigned 16))
    (addr       (sb-alien:unsigned 16))
    (bank       (sb-alien:unsigned 16))
    (value      (sb-alien:unsigned 8))
    (reserved   (sb-alien:unsigned 8))
    (cycles-run (sb-alien:unsigned 64))))

(sb-alien:define-alien-type gx-gbc-oam-entry
  (sb-alien:struct gx-gbc-oam-entry
    (index     (sb-alien:unsigned 8))
    (x         (sb-alien:unsigned 8))
    (y         (sb-alien:unsigned 8))
    (tile      (sb-alien:unsigned 8))
    (flags     (sb-alien:unsigned 8))
    (height    (sb-alien:unsigned 8))
    (obscured  (sb-alien:unsigned 8))
    (reserved  (sb-alien:unsigned 8))
    (oam-addr  (sb-alien:unsigned 16))
    (reserved2 (sb-alien:unsigned 16))))

(sb-alien:define-alien-type gx-gbc-vram-prov
  (sb-alien:struct gx-gbc-vram-prov
    (pc       (sb-alien:unsigned 16))
    (rom-bank (sb-alien:unsigned 16))
    (dma-src  (sb-alien:unsigned 16))
    (kind     (sb-alien:unsigned 8))
    (valid    (sb-alien:unsigned 8))))

;; ABI & lifecycle
(sb-alien:define-alien-routine ("gx_gbc_abi_version" %gx-gbc-abi-version)
    (sb-alien:unsigned 32))

(sb-alien:define-alien-routine ("gx_gbc_create" %gx-gbc-create)
    sb-sys:system-area-pointer
  (model (sb-alien:signed 32)))

(sb-alien:define-alien-routine ("gx_gbc_destroy" %gx-gbc-destroy)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

;; Boot ROM & Cartridge loading
(sb-alien:define-alien-routine ("gx_gbc_load_boot_rom" %gx-gbc-load-boot-rom)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (path (sb-alien:c-string :external-format :utf-8)))

(sb-alien:define-alien-routine ("gx_gbc_load_boot_rom_buffer" %gx-gbc-load-boot-rom-buffer)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (buf sb-sys:system-area-pointer)
  (len sb-alien:size-t))

(sb-alien:define-alien-routine ("gx_gbc_load_rom" %gx-gbc-load-rom)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (path (sb-alien:c-string :external-format :utf-8)))

(sb-alien:define-alien-routine ("gx_gbc_load_rom_buffer" %gx-gbc-load-rom-buffer)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (buf sb-sys:system-area-pointer)
  (len sb-alien:size-t))

(sb-alien:define-alien-routine ("gx_gbc_load_symbols" %gx-gbc-load-symbols)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (path (sb-alien:c-string :external-format :utf-8)))

(sb-alien:define-alien-routine ("gx_gbc_reset" %gx-gbc-reset)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (quick (sb-alien:signed 32)))

(sb-alien:define-alien-routine ("gx_gbc_switch_model" %gx-gbc-switch-model)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (model (sb-alien:signed 32)))

;; ROM metadata
(sb-alien:define-alien-routine ("gx_gbc_get_rom_title" %gx-gbc-get-rom-title)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-buf sb-sys:system-area-pointer)
  (cap sb-alien:size-t))

(sb-alien:define-alien-routine ("gx_gbc_get_rom_crc32" %gx-gbc-get-rom-crc32)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_get_model" %gx-gbc-get-model)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_is_cgb_mode" %gx-gbc-is-cgb-mode)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

;; Execution
(sb-alien:define-alien-routine ("gx_gbc_step_instruction" %gx-gbc-step-instruction)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer)
  (out-stop sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_step_frame" %gx-gbc-step-frame)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer)
  (out-stop sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_step_frames" %gx-gbc-step-frames)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer)
  (count (sb-alien:unsigned 32))
  (out-stop sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_step_scanline" %gx-gbc-step-scanline)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer)
  (out-stop sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_run_until_break" %gx-gbc-run-until-break)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer)
  (max-cycles (sb-alien:unsigned 64))
  (out-stop sb-sys:system-area-pointer))

;; Input
(sb-alien:define-alien-routine ("gx_gbc_set_key_mask" %gx-gbc-set-key-mask)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (mask (sb-alien:unsigned 8)))

(sb-alien:define-alien-routine ("gx_gbc_get_key_mask" %gx-gbc-get-key-mask)
    (sb-alien:unsigned 8)
  (ctx sb-sys:system-area-pointer))

;; CPU & hardware state
(sb-alien:define-alien-routine ("gx_gbc_get_cpu_state" %gx-gbc-get-cpu-state)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-state sb-sys:system-area-pointer))

;; Memory access
(sb-alien:define-alien-routine ("gx_gbc_read_u8" %gx-gbc-read-u8)
    (sb-alien:unsigned 8)
  (ctx sb-sys:system-area-pointer)
  (addr (sb-alien:unsigned 16)))

(sb-alien:define-alien-routine ("gx_gbc_write_u8" %gx-gbc-write-u8)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (addr (sb-alien:unsigned 16))
  (val (sb-alien:unsigned 8)))

(sb-alien:define-alien-routine ("gx_gbc_read_region" %gx-gbc-read-region)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (region (sb-alien:signed 32))
  (offset (sb-alien:unsigned 32))
  (out-buf sb-sys:system-area-pointer)
  (len (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("gx_gbc_write_region" %gx-gbc-write-region)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (region (sb-alien:signed 32))
  (offset (sb-alien:unsigned 32))
  (in-buf sb-sys:system-area-pointer)
  (len (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("gx_gbc_region_size" %gx-gbc-region-size)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer)
  (region (sb-alien:signed 32)))

;; Graphics & debug surfaces
(sb-alien:define-alien-routine ("gx_gbc_framebuffer_ptr" %gx-gbc-framebuffer-ptr)
    sb-sys:system-area-pointer
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_draw_tileset" %gx-gbc-draw-tileset)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-bgra sb-sys:system-area-pointer)
  (palette-mode (sb-alien:signed 32))
  (palette-index (sb-alien:unsigned 8)))

(sb-alien:define-alien-routine ("gx_gbc_draw_tilemap" %gx-gbc-draw-tilemap)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-bgra sb-sys:system-area-pointer)
  (palette-mode (sb-alien:signed 32))
  (palette-index (sb-alien:unsigned 8))
  (map-select (sb-alien:signed 32))
  (tileset-select (sb-alien:signed 32)))

(sb-alien:define-alien-routine ("gx_gbc_get_oam" %gx-gbc-get-oam)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-entries sb-sys:system-area-pointer)
  (max-entries (sb-alien:unsigned 32))
  (out-obj-height sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_get_palettes_bgra" %gx-gbc-get-palettes-bgra)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-bg32 sb-sys:system-area-pointer)
  (out-obj32 sb-sys:system-area-pointer))

;; Inline so the clipped blit runs with 0 B GC consing on every compositor frame.
(declaim (inline %gx-gbc-blit-scaled))
(sb-alien:define-alien-routine ("gx_gbc_blit_scaled" %gx-gbc-blit-scaled)
    sb-alien:void
  (src-bgra sb-sys:system-area-pointer)
  (src-w (sb-alien:signed 32))
  (src-h (sb-alien:signed 32))
  (dst-bgra sb-sys:system-area-pointer)
  (dst-w (sb-alien:signed 32))
  (dst-h (sb-alien:signed 32))
  (dst-x (sb-alien:signed 32))
  (dst-y (sb-alien:signed 32))
  (scale (sb-alien:signed 32))
  (clip-x0 (sb-alien:signed 32))
  (clip-y0 (sb-alien:signed 32))
  (clip-x1 (sb-alien:signed 32))
  (clip-y1 (sb-alien:signed 32)))

;; Breakpoints & watchpoints
(sb-alien:define-alien-routine ("gx_gbc_bp_add" %gx-gbc-bp-add)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (addr (sb-alien:unsigned 16))
  (bank (sb-alien:signed 32)))

(sb-alien:define-alien-routine ("gx_gbc_bp_remove" %gx-gbc-bp-remove)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (bp-id (sb-alien:signed 32)))

(sb-alien:define-alien-routine ("gx_gbc_bp_clear" %gx-gbc-bp-clear)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_wp_add" %gx-gbc-wp-add)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (addr (sb-alien:unsigned 16))
  (len (sb-alien:unsigned 16))
  (flags (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("gx_gbc_wp_remove" %gx-gbc-wp-remove)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (wp-id (sb-alien:signed 32)))

(sb-alien:define-alien-routine ("gx_gbc_wp_clear" %gx-gbc-wp-clear)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

;; Save states
(sb-alien:define-alien-routine ("gx_gbc_save_state_size" %gx-gbc-save-state-size)
    sb-alien:size-t
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_save_state_to_buffer" %gx-gbc-save-state-to-buffer)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-buf sb-sys:system-area-pointer)
  (cap sb-alien:size-t))

(sb-alien:define-alien-routine ("gx_gbc_load_state_from_buffer" %gx-gbc-load-state-from-buffer)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (buf sb-sys:system-area-pointer)
  (len sb-alien:size-t))

(sb-alien:define-alien-routine ("gx_gbc_save_state_file" %gx-gbc-save-state-file)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (path (sb-alien:c-string :external-format :utf-8)))

(sb-alien:define-alien-routine ("gx_gbc_load_state_file" %gx-gbc-load-state-file)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (path (sb-alien:c-string :external-format :utf-8)))

;; Debugger command & log capture
(sb-alien:define-alien-routine ("gx_gbc_exec_debugger_cmd" %gx-gbc-exec-debugger-cmd)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (cmd (sb-alien:c-string :external-format :utf-8))
  (out-buf sb-sys:system-area-pointer)
  (cap sb-alien:size-t))

(sb-alien:define-alien-routine ("gx_gbc_drain_log" %gx-gbc-drain-log)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-buf sb-sys:system-area-pointer)
  (cap sb-alien:size-t))

;; Bulk bus read, stereo audio, APU channel levels & battery SRAM
(sb-alien:define-alien-routine ("gx_gbc_read_bus_slice" %gx-gbc-read-bus-slice)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (start-addr (sb-alien:unsigned 16))
  (out-buf sb-sys:system-area-pointer)
  (len (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("gx_gbc_audio_sample_rate" %gx-gbc-audio-sample-rate)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_audio_available_frames" %gx-gbc-audio-available-frames)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_drain_audio" %gx-gbc-drain-audio)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer)
  (out-stereo sb-sys:system-area-pointer)
  (max-frames (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("gx_gbc_clear_audio" %gx-gbc-clear-audio)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_audio_start" %gx-gbc-audio-start)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_audio_stop" %gx-gbc-audio-stop)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_audio_running" %gx-gbc-audio-running)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_set_audio_muted" %gx-gbc-set-audio-muted)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (muted (sb-alien:signed 32)))

(sb-alien:define-alien-routine ("gx_gbc_get_audio_muted" %gx-gbc-get-audio-muted)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_get_apu_levels" %gx-gbc-get-apu-levels)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-levels sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_battery_size" %gx-gbc-battery-size)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_load_battery" %gx-gbc-load-battery)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (path (sb-alien:c-string :external-format :utf-8)))

(sb-alien:define-alien-routine ("gx_gbc_save_battery" %gx-gbc-save-battery)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (path (sb-alien:c-string :external-format :utf-8)))

;; VRAM Tile Write-Provenance Tracker (Wave 7, additive ABI v1)
(sb-alien:define-alien-routine ("gx_gbc_vram_prov_start" %gx-gbc-vram-prov-start)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_vram_prov_stop" %gx-gbc-vram-prov-stop)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_vram_prov_reset" %gx-gbc-vram-prov-reset)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_vram_prov_active" %gx-gbc-vram-prov-active)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_vram_prov_get" %gx-gbc-vram-prov-get)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (vram-bank (sb-alien:unsigned 8))
  (tile-idx (sb-alien:unsigned 16))
  (out-entry sb-sys:system-area-pointer))

;;; ---------------------------------------------------------------------------
;;; 2. Lazy Shared-Library Loading
;;; ---------------------------------------------------------------------------

(defvar *gbc-library-lock* (sb-thread:make-mutex :name "Generix GBC SameBoy shim"))
(defvar *gbc-library-loaded* nil)
(defvar *gbc-library-problem* "libgenerix_gbc.so not loaded yet")

(defun %gbc-library-candidates ()
  (remove nil
          (list *gbc-shim-library-path*
                (sb-posix:getenv "GENERIX_GBC_LIBRARY")
                "build/libgenerix_gbc.so"
                (ignore-errors
                 (namestring (asdf:system-relative-pathname :generix "build/libgenerix_gbc.so"))))))

(defun %ensure-sameboy-library (&optional explicit-path)
  "Lazily load build/libgenerix_gbc.so once. Returns T when usable, NIL otherwise."
  (sb-thread:with-mutex (*gbc-library-lock*)
    (or *gbc-library-loaded*
        (dolist (candidate (if explicit-path (list explicit-path) (%gbc-library-candidates))
                           (progn
                             (setf *gbc-library-problem*
                                   "libgenerix_gbc.so not found (build with make gbc)")
                             nil))
          (let ((file (ignore-errors (probe-file candidate))))
            (when file
              (return
                (handler-case
                    (progn
                      (sb-alien:load-shared-object (namestring file) :dont-save t)
                      (let ((abi (%gx-gbc-abi-version)))
                        (unless (= abi +gx-gbc-shim-abi-version+)
                          (error "libgenerix_gbc.so ABI mismatch: got ~D, expected ~D"
                                 abi +gx-gbc-shim-abi-version+)))
                      (setf *gbc-library-problem* nil
                            *gbc-library-loaded* t)
                      t)
                  (error (c)
                    (setf *gbc-library-problem* (format nil "~A" c))
                    nil)))))))))

(defun %sameboy-backend-available-p ()
  "Internal hook called by SAMEBOY-AVAILABLE-P in protocol.lisp."
  (and (%ensure-sameboy-library) t))

;;; ---------------------------------------------------------------------------
;;; 3. Enum / Type Conversions & Octet Helpers
;;; ---------------------------------------------------------------------------

(defun %model-keyword->code (model)
  (ecase model
    (:cgb-e +gx-gbc-model-cgb-e+)
    (:cgb-c +gx-gbc-model-cgb-c+)
    (:dmg-b +gx-gbc-model-dmg-b+)
    (:mgb   +gx-gbc-model-mgb+)
    (:agb-a +gx-gbc-model-agb-a+)))

(defun %model-code->keyword (code)
  (case code
    (0 :cgb-e)
    (1 :cgb-c)
    (2 :dmg-b)
    (3 :mgb)
    (4 :agb-a)
    (otherwise :cgb-e)))

(defun %region-keyword->code (region)
  (ecase region
    (:bus      +gx-gbc-region-bus+)
    (:rom      +gx-gbc-region-rom+)
    (:wram     +gx-gbc-region-wram+)
    (:vram     +gx-gbc-region-vram+)
    (:oam      +gx-gbc-region-oam+)
    (:hram     +gx-gbc-region-hram+)
    (:io       +gx-gbc-region-io+)
    (:cart-ram +gx-gbc-region-cart-ram+)
    (:bgp      +gx-gbc-region-bgp+)
    (:obp      +gx-gbc-region-obp+)))

(defun %stop-reason-code->keyword (code)
  (case code
    (0 :none)
    (1 :frame)
    (2 :step)
    (3 :scanline)
    (4 :breakpoint)
    (5 :watchpoint-read)
    (6 :watchpoint-write)
    (7 :cycle-limit)
    (8 :error)
    (otherwise :error)))

(defun %palette-mode->code (mode)
  (case mode
    (:none +gx-gbc-pal-none+)
    (:bg   +gx-gbc-pal-bg+)
    (:obj  +gx-gbc-pal-obj+)
    (otherwise +gx-gbc-pal-auto+)))

(defun %map-select->code (sel)
  (cond ((or (eq sel :auto) (null sel) (eql sel 0)) 0)
        ((or (eq sel :9800) (eql sel 1) (eql sel #x9800)) 1)
        ((or (eq sel :9c00) (eql sel 2) (eql sel #x9C00)) 2)
        (t 0)))

(defun %tileset-select->code (sel)
  (cond ((or (eq sel :auto) (null sel) (eql sel 0)) 0)
        ((or (eq sel :8800) (eql sel 1) (eql sel #x8800)) 1)
        ((or (eq sel :8000) (eql sel 2) (eql sel #x8000)) 2)
        (t 0)))

(defun %watch-flags->mask (flags)
  (let ((mask 0))
    (dolist (f (if (listp flags) flags (list flags)) mask)
      (case f
        (:read  (setf mask (logior mask +gx-gbc-watch-read+)))
        (:write (setf mask (logior mask +gx-gbc-watch-write+)))
        (:rw    (setf mask (logior mask +gx-gbc-watch-read+ +gx-gbc-watch-write+)))))))

(defun %ensure-simple-u8-vector (seq)
  (if (typep seq '(simple-array (unsigned-byte 8) (*)))
      seq
      (coerce seq '(simple-array (unsigned-byte 8) (*)))))

(defun %decode-c-octets (buf count)
  (if (<= count 0)
      ""
      (handler-case
          (sb-ext:octets-to-string buf :external-format :utf-8 :end count)
        (error ()
          (sb-ext:octets-to-string buf :external-format :latin-1 :end count)))))

(defun %alien-stop-info->event (st)
  (make-gbc-stop-event
   :reason     (%stop-reason-code->keyword (sb-alien:slot st 'reason))
   :bp-id      (sb-alien:slot st 'bp-id)
   :pc         (sb-alien:slot st 'pc)
   :addr       (sb-alien:slot st 'addr)
   :bank       (sb-alien:slot st 'bank)
   :value      (sb-alien:slot st 'value)
   :cycles-run (sb-alien:slot st 'cycles-run)))

;;; ---------------------------------------------------------------------------
;;; 4. Boot ROM Auto-Discovery
;;; ---------------------------------------------------------------------------

(defun %boot-rom-filenames-for-model (model)
  (case model
    (:dmg-b '("dmg_boot.bin"))
    (:mgb   '("mgb_boot.bin" "dmg_boot.bin"))
    (:agb-a '("agb_boot.bin" "cgb_boot_fast.bin" "cgb_boot.bin"))
    (otherwise '("cgb_boot_fast.bin" "cgb_boot.bin"))))

(defun %boot-rom-search-dirs ()
  (let ((env-boot (ignore-errors (sb-posix:getenv "GENERIX_GBC_BOOT_ROM_DIR")))
        (env-sameboy (ignore-errors (sb-posix:getenv "SAMEBOY_DIR"))))
    (remove nil
            (list (and *default-boot-rom-dir*
                       (uiop:ensure-directory-pathname *default-boot-rom-dir*))
                  (and env-boot (plusp (length env-boot))
                       (uiop:ensure-directory-pathname env-boot))
                  (and env-sameboy (plusp (length env-sameboy))
                       (merge-pathnames #P"build/bin/BootROMs/"
                                        (uiop:ensure-directory-pathname env-sameboy)))
                  #P"build/bootroms/"
                  (ignore-errors
                   (uiop:ensure-directory-pathname
                    (asdf:system-relative-pathname :generix "build/bootroms/")))
                  #P"/home/swatson/Repos/SameBoy/build/bin/BootROMs/"
                  (merge-pathnames #P"Repos/SameBoy/build/bin/BootROMs/"
                                   (user-homedir-pathname))))))

(defun %discover-boot-rom-path (model)
  (let ((names (%boot-rom-filenames-for-model model)))
    (dolist (dir (%boot-rom-search-dirs) nil)
      (dolist (name names)
        (let ((found (ignore-errors (probe-file (merge-pathnames name dir)))))
          (when found
            (return-from %discover-boot-rom-path (namestring found))))))))

;;; ---------------------------------------------------------------------------
;;; 5. SAMEBOY-MACHINE Class & Lifecycle
;;; ---------------------------------------------------------------------------

(defclass sameboy-machine (gbc-machine)
  ((link-pair :initform nil :accessor %link-pair)
   (handle-box    :initarg :handle-box    :reader %sameboy-handle-box)
   (fb-sap        :initarg :fb-sap        :initform nil :accessor %sameboy-fb-sap)
   (boot-rom-path :initarg :boot-rom-path :initform nil :accessor %sameboy-boot-rom-path)))

(declaim (inline %sameboy-handle))
(defun %sameboy-handle (m)
  (car (%sameboy-handle-box m)))

(defun %require-sameboy-handle (m)
  (or (%sameboy-handle m)
      (error "SAMEBOY-MACHINE ~S has been closed." m)))

(defun %sameboy-auto-load-boot-rom (m)
  (let ((path (%discover-boot-rom-path (gbc-model m))))
    (when path
      (let ((rc (%gx-gbc-load-boot-rom (%require-sameboy-handle m) path)))
        (when (zerop rc)
          (setf (%sameboy-boot-rom-path m) path)
          path)))))

(defun %sameboy-refresh-rom-metadata (m)
  (let ((h (%require-sameboy-handle m))
        (buf (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
    (let ((n (sb-sys:with-pinned-objects (buf)
               (%gx-gbc-get-rom-title h (sb-sys:vector-sap buf) (length buf)))))
      (setf (gbc-rom-title m) (if (> n 0) (%decode-c-octets buf n) "")
            (gbc-rom-crc32 m) (%gx-gbc-get-rom-crc32 h)
            (gbc-model m)     (%model-code->keyword (%gx-gbc-get-model h))))))

(defun %sameboy-auto-load-symbols (m rom-path)
  (let ((discovered
          (cond ((fboundp 'auto-discover-symbol-file)
                 (funcall 'auto-discover-symbol-file rom-path))
                (t
                 (let ((sym (make-pathname :type "sym" :defaults (pathname rom-path))))
                   (and (probe-file sym) (namestring sym)))))))
    (when discovered
      (let ((sym-str (namestring discovered)))
        (setf (gbc-sym-path m) sym-str)
        (when (fboundp 'load-symbol-file)
          (ignore-errors
            (setf (gbc-symbol-table m) (funcall 'load-symbol-file sym-str))))
        (when (string-equal (or (pathname-type (pathname sym-str)) "") "sym")
          (ignore-errors
            (%gx-gbc-load-symbols (%require-sameboy-handle m) sym-str)))))))

(defun make-sameboy-machine (&key (model :cgb-e) boot-rom-path)
  "Create a live SAMEBOY-MACHINE backed by build/libgenerix_gbc.so."
  (unless (%ensure-sameboy-library)
    (error "SameBoy backend unavailable: ~A" *gbc-library-problem*))
  (let* ((code (%model-keyword->code model))
         (handle (%gx-gbc-create code)))
    (when (sb-sys:sap= handle (sb-sys:int-sap 0))
      (error "gx_gbc_create failed for model ~S" model))
    (let* ((box (cons handle nil))
           (fb (%gx-gbc-framebuffer-ptr handle))
           (m (make-instance 'sameboy-machine
                             :model model
                             :handle-box box
                             :fb-sap (if (sb-sys:sap= fb (sb-sys:int-sap 0)) nil fb))))
      (sb-ext:finalize m (lambda ()
                           (let ((h (car box)))
                             (when h
                               (setf (car box) nil)
                               (%gx-gbc-destroy h)))))
      (if boot-rom-path
          (gbc-load-boot-rom m boot-rom-path)
          (%sameboy-auto-load-boot-rom m))
      m)))

(defmethod gbc-open-p ((m sameboy-machine))
  (not (null (%sameboy-handle m))))

(defmethod gbc-backend ((m sameboy-machine)) :sameboy)

(defmethod gbc-close ((m sameboy-machine))
  (let* ((box (%sameboy-handle-box m))
         (h (car box)))
    (when h
      (ignore-errors (gbc-save-battery m))
      (ignore-errors (%gx-gbc-audio-stop h))
      (setf (car box) nil
            (%sameboy-fb-sap m) nil
            (gbc-running-p m) nil)
      (sb-ext:cancel-finalization m)
      (%gx-gbc-destroy h)))
  (values))

;;; ---------------------------------------------------------------------------
;;; 6. ROM, Boot ROM, Reset & Model Control
;;; ---------------------------------------------------------------------------

(defmethod gbc-load-boot-rom ((m sameboy-machine) path)
  (let* ((h (%require-sameboy-handle m))
         (namestr (sb-ext:native-namestring (merge-pathnames (pathname path))))
         (rc (%gx-gbc-load-boot-rom h namestr)))
    (when (< rc 0)
      (error "Failed to load boot ROM ~A (err ~D)" namestr rc))
    (setf (%sameboy-boot-rom-path m) namestr)
    m))

(defmethod gbc-load-rom ((m sameboy-machine) path)
  (let* ((h (%require-sameboy-handle m))
         (namestr (sb-ext:native-namestring (merge-pathnames (pathname path)))))
    (let ((fsize (handler-case
                     (with-open-file (in namestr :direction :input :element-type '(unsigned-byte 8))
                       (file-length in))
                   (error () nil))))
      (cond
        ((null fsize)
         (error "ROM file not found or unreadable: ~A" namestr))
        ((zerop fsize)
         (error "ROM file is empty (0 B placeholder — e.g. shedded by rom-autoshed): ~A" namestr))
        ((< fsize 336)
         (error "ROM file too small (~D bytes) to contain a Game Boy header: ~A" fsize namestr))))
    (unless (%sameboy-boot-rom-path m)
      (%sameboy-auto-load-boot-rom m))
    (ignore-errors (gbc-save-battery m))
    (let ((rc (%gx-gbc-load-rom h namestr)))
      (when (< rc 0)
        (error "Failed to load ROM ~A (err ~D)" namestr rc)))
    (setf (gbc-rom-path m) namestr
          (gbc-sym-path m) nil
          (gbc-symbol-table m) nil
          (gbc-last-stop m) (make-gbc-stop-event :reason :none))
    (%sameboy-refresh-rom-metadata m)
    (%sameboy-auto-load-symbols m namestr)
    (ignore-errors (gbc-load-battery m))
    m))

(defmethod gbc-load-rom-octets ((m sameboy-machine) octets &key title)
  (let* ((h (%require-sameboy-handle m))
         (vec (%ensure-simple-u8-vector octets)))
    (unless (%sameboy-boot-rom-path m)
      (%sameboy-auto-load-boot-rom m))
    (let ((rc (sb-sys:with-pinned-objects (vec)
                (%gx-gbc-load-rom-buffer h (sb-sys:vector-sap vec) (length vec)))))
      (when (< rc 0)
        (error "Failed to load ROM from ~D octets (err ~D)" (length vec) rc)))
    (setf (gbc-rom-path m) nil
          (gbc-sym-path m) nil
          (gbc-symbol-table m) nil
          (gbc-last-stop m) (make-gbc-stop-event :reason :none))
    (%sameboy-refresh-rom-metadata m)
    (when (and title (zerop (length (gbc-rom-title m))))
      (setf (gbc-rom-title m) title))
    m))

(defmethod gbc-reset ((m sameboy-machine) &key quick)
  (let ((h (%require-sameboy-handle m)))
    (%gx-gbc-reset h (if quick 1 0))
    (setf (gbc-last-stop m) (make-gbc-stop-event :reason :none))
    m))

(defmethod gbc-switch-model ((m sameboy-machine) model)
  (let ((h (%require-sameboy-handle m)))
    (setf (gbc-model m) model
          (%sameboy-boot-rom-path m) nil)
    (%sameboy-auto-load-boot-rom m)
    (%gx-gbc-switch-model h (%model-keyword->code model))
    (setf (gbc-last-stop m) (make-gbc-stop-event :reason :none))
    m))

;;; ---------------------------------------------------------------------------
;;; 7. Execution & Joypad Input
;;; ---------------------------------------------------------------------------

(defmethod gbc-step-instruction ((m sameboy-machine))
  (let ((h (%require-sameboy-handle m)))
    (sb-alien:with-alien ((st gx-gbc-stop-info))
      (%gx-gbc-step-instruction h (sb-alien:alien-sap st))
      (setf (gbc-last-stop m) (%alien-stop-info->event st)))))

(defmethod gbc-step-frame ((m sameboy-machine))
  (let ((h (%require-sameboy-handle m)))
    (sb-alien:with-alien ((st gx-gbc-stop-info))
      (%gx-gbc-step-frame h (sb-alien:alien-sap st))
      (setf (gbc-last-stop m) (%alien-stop-info->event st)))))

(defmethod gbc-step-frames ((m sameboy-machine) count)
  (let ((h (%require-sameboy-handle m)))
    (sb-alien:with-alien ((st gx-gbc-stop-info))
      (%gx-gbc-step-frames h (max 0 count) (sb-alien:alien-sap st))
      (setf (gbc-last-stop m) (%alien-stop-info->event st)))))

(defmethod gbc-step-scanline ((m sameboy-machine))
  (let ((h (%require-sameboy-handle m)))
    (sb-alien:with-alien ((st gx-gbc-stop-info))
      (%gx-gbc-step-scanline h (sb-alien:alien-sap st))
      (setf (gbc-last-stop m) (%alien-stop-info->event st)))))

(defmethod gbc-run-until-break ((m sameboy-machine) &key (max-cycles 702240))
  (let ((h (%require-sameboy-handle m)))
    (sb-alien:with-alien ((st gx-gbc-stop-info))
      (%gx-gbc-run-until-break h (max 1 max-cycles) (sb-alien:alien-sap st))
      (setf (gbc-last-stop m) (%alien-stop-info->event st)))))

(defmethod gbc-key-mask ((m sameboy-machine))
  (%gx-gbc-get-key-mask (%require-sameboy-handle m)))

(defmethod (setf gbc-key-mask) (mask (m sameboy-machine))
  (let ((byte (logand mask #xFF)))
    (%gx-gbc-set-key-mask (%require-sameboy-handle m) byte)
    byte))

;;; ---------------------------------------------------------------------------
;;; 8. CPU, Memory, Graphics & Inspection
;;; ---------------------------------------------------------------------------

(defmethod gbc-snapshot-cpu ((m sameboy-machine))
  (let ((h (%require-sameboy-handle m)))
    (sb-alien:with-alien ((st gx-gbc-cpu-state))
      (let ((rc (%gx-gbc-get-cpu-state h (sb-alien:alien-sap st))))
        (when (< rc 0)
          (error "gx_gbc_get_cpu_state failed (err ~D)" rc)))
      (make-gbc-cpu-state
       :af             (sb-alien:slot st 'af)
       :bc             (sb-alien:slot st 'bc)
       :de             (sb-alien:slot st 'de)
       :hl             (sb-alien:slot st 'hl)
       :sp             (sb-alien:slot st 'sp)
       :pc             (sb-alien:slot st 'pc)
       :ime-p          (not (zerop (sb-alien:slot st 'ime)))
       :halted-p       (not (zerop (sb-alien:slot st 'halted)))
       :cgb-mode-p     (not (zerop (sb-alien:slot st 'cgb-mode)))
       :double-speed-p (not (zerop (sb-alien:slot st 'double-speed)))
       :rom-bank       (sb-alien:slot st 'rom-bank)
       :rom0-bank      (sb-alien:slot st 'rom0-bank)
       :vram-bank      (sb-alien:slot st 'vram-bank)
       :wram-bank      (sb-alien:slot st 'wram-bank)
       :sram-bank      (sb-alien:slot st 'sram-bank)
       :ly             (sb-alien:slot st 'ly)
       :lcdc           (sb-alien:slot st 'lcdc)
       :stat           (sb-alien:slot st 'stat)
       :scx            (sb-alien:slot st 'scx)
       :scy            (sb-alien:slot st 'scy)
       :wx             (sb-alien:slot st 'wx)
       :wy             (sb-alien:slot st 'wy)
       :if             (sb-alien:slot st 'if-reg)
       :ie             (sb-alien:slot st 'ie-reg)
       :total-cycles   (sb-alien:slot st 'total-cycles)
       :frame-count    (sb-alien:slot st 'frame-count)
       :frame-usage    (sb-alien:slot st 'frame-cpu-usage)
       :second-usage   (sb-alien:slot st 'second-cpu-usage)))))

(defmethod gbc-read-u8 ((m sameboy-machine) address)
  (%gx-gbc-read-u8 (%require-sameboy-handle m) (logand address #xFFFF)))

(defmethod gbc-write-u8 ((m sameboy-machine) address value)
  (let ((v (logand value #xFF)))
    (%gx-gbc-write-u8 (%require-sameboy-handle m) (logand address #xFFFF) v)
    v))

(defmethod gbc-region-size ((m sameboy-machine) region)
  (%gx-gbc-region-size (%require-sameboy-handle m) (%region-keyword->code region)))

(defmethod gbc-read-region ((m sameboy-machine) region offset length)
  (let* ((h (%require-sameboy-handle m))
         (req (max 0 length))
         (out (make-array req :element-type '(unsigned-byte 8) :initial-element 0)))
    (if (zerop req)
        out
        (let ((n (sb-sys:with-pinned-objects (out)
                   (%gx-gbc-read-region h (%region-keyword->code region)
                                        (max 0 offset) (sb-sys:vector-sap out) req))))
          (when (< n 0)
            (error "gx_gbc_read_region failed for ~S (err ~D)" region n))
          (if (= n req) out (subseq out 0 n))))))

(defmethod gbc-write-region ((m sameboy-machine) region offset octets)
  (let* ((h (%require-sameboy-handle m))
         (vec (%ensure-simple-u8-vector octets))
         (len (length vec)))
    (if (zerop len)
        0
        (let ((n (sb-sys:with-pinned-objects (vec)
                   (%gx-gbc-write-region h (%region-keyword->code region)
                                         (max 0 offset) (sb-sys:vector-sap vec) len))))
          (when (< n 0)
            (error "gx_gbc_write_region failed for ~S (err ~D)" region n))
          n))))

(defun %copy-sap-to-u8-vec (src-sap dst-vec nbytes)
  (declare (type sb-sys:system-area-pointer src-sap)
           (type (simple-array (unsigned-byte 8) (*)) dst-vec)
           (type fixnum nbytes)
           (optimize (speed 3) (safety 0)))
  (sb-sys:with-pinned-objects (dst-vec)
    (let ((dst-sap (sb-sys:vector-sap dst-vec))
          (words (ash nbytes -2)))
      (declare (type fixnum words))
      (dotimes (i words)
        (let ((off (ash i 2)))
          (setf (sb-sys:sap-ref-32 dst-sap off)
                (sb-sys:sap-ref-32 src-sap off))))
      (loop for off fixnum from (ash words 2) below nbytes
            do (setf (sb-sys:sap-ref-8 dst-sap off)
                     (sb-sys:sap-ref-8 src-sap off)))))
  dst-vec)

(defmethod gbc-framebuffer-octets ((m sameboy-machine))
  (%require-sameboy-handle m)
  (let* ((fb-sap (%sameboy-fb-sap m))
         (nbytes (* +gbc-screen-width+ +gbc-screen-height+ 4))
         (out (make-array nbytes :element-type '(unsigned-byte 8) :initial-element 0)))
    (when fb-sap
      (%copy-sap-to-u8-vec fb-sap out nbytes))
    out))

(defmethod gbc-blit-screen ((m sameboy-machine) canvas x y scale)
  (declare (type fixnum x y scale)
           (optimize (speed 3) (safety 1)))
  (let ((fb-sap (%sameboy-fb-sap m)))
    (when fb-sap
      (let* ((dst-sap (generix.canvas::canvas-sap canvas))
             (cw (the fixnum (generix.canvas::canvas-width canvas)))
             (ch (the fixnum (generix.canvas::canvas-height canvas)))
             (sc (the fixnum (if (< scale 1) 1 scale))))
        (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%clip-bounds canvas)
          (declare (type fixnum cx0 cy0 cx1 cy1))
          (%gx-gbc-blit-scaled fb-sap
                               +gbc-screen-width+ +gbc-screen-height+
                               dst-sap cw ch x y sc cx0 cy0 cx1 cy1)))))
  (values))

(defmethod gbc-render-tileset ((m sameboy-machine) &key (palette-mode :auto) (palette-index 0))
  (let* ((h (%require-sameboy-handle m))
         (out (make-array (* +gbc-tileset-width+ +gbc-tileset-height+ 4)
                          :element-type '(unsigned-byte 8) :initial-element 0)))
    (let ((rc (sb-sys:with-pinned-objects (out)
                (%gx-gbc-draw-tileset h (sb-sys:vector-sap out)
                                      (%palette-mode->code palette-mode)
                                      (logand palette-index #x07)))))
      (when (< rc 0)
        (error "gx_gbc_draw_tileset failed (err ~D)" rc)))
    out))

(defmethod gbc-render-tilemap ((m sameboy-machine) &key (palette-mode :auto) (palette-index 0)
                                                        (map-select :auto) (tileset-select :auto))
  (let* ((h (%require-sameboy-handle m))
         (out (make-array (* +gbc-tilemap-width+ +gbc-tilemap-height+ 4)
                          :element-type '(unsigned-byte 8) :initial-element 0)))
    (let ((rc (sb-sys:with-pinned-objects (out)
                (%gx-gbc-draw-tilemap h (sb-sys:vector-sap out)
                                      (%palette-mode->code palette-mode)
                                      (logand palette-index #x07)
                                      (%map-select->code map-select)
                                      (%tileset-select->code tileset-select)))))
      (when (< rc 0)
        (error "gx_gbc_draw_tilemap failed (err ~D)" rc)))
    out))

(defmethod gbc-oam-entries ((m sameboy-machine))
  (let ((h (%require-sameboy-handle m)))
    (sb-alien:with-alien ((entries (sb-alien:array gx-gbc-oam-entry 40))
                          (obj-h (sb-alien:array (sb-alien:unsigned 8) 1)))
      (let ((count (%gx-gbc-get-oam h (sb-alien:alien-sap entries)
                                    +gbc-oam-count+ (sb-alien:alien-sap obj-h))))
        (when (< count 0)
          (error "gx_gbc_get_oam failed (err ~D)" count))
        (loop for i from 0 below count
              for e = (sb-alien:deref entries i)
              collect (make-instance 'gbc-oam-sprite
                                     :index      (sb-alien:slot e 'index)
                                     :x          (sb-alien:slot e 'x)
                                     :y          (sb-alien:slot e 'y)
                                     :tile       (sb-alien:slot e 'tile)
                                     :flags      (sb-alien:slot e 'flags)
                                     :height     (sb-alien:slot e 'height)
                                     :obscured-p (not (zerop (sb-alien:slot e 'obscured)))
                                     :oam-addr   (sb-alien:slot e 'oam-addr)))))))

(defmethod gbc-palettes ((m sameboy-machine))
  (let ((h (%require-sameboy-handle m))
        (raw-bgp (gbc-read-region m :bgp 0 64))
        (raw-obp (gbc-read-region m :obp 0 64)))
    (sb-alien:with-alien ((bg-bgra (sb-alien:array (sb-alien:unsigned 32) 32))
                          (obj-bgra (sb-alien:array (sb-alien:unsigned 32) 32)))
      (let ((rc (%gx-gbc-get-palettes-bgra h
                                           (sb-alien:alien-sap bg-bgra)
                                           (sb-alien:alien-sap obj-bgra))))
        (when (< rc 0)
          (error "gx_gbc_get_palettes_bgra failed (err ~D)" rc)))
      (flet ((build-palettes (kind bgra-arr raw-bytes)
               (loop for p from 0 below 8
                     for colors-bgra = (make-array 4 :initial-element #xFF000000)
                     for colors-rgb555 = (make-array 4 :initial-element 0)
                     do (dotimes (c 4)
                          (let ((idx (+ (* p 4) c))
                                (off (+ (* p 8) (* c 2))))
                            (setf (aref colors-bgra c) (sb-alien:deref bgra-arr idx))
                            (when (< (1+ off) (length raw-bytes))
                              (setf (aref colors-rgb555 c)
                                    (logior (aref raw-bytes off)
                                            (ash (aref raw-bytes (1+ off)) 8))))))
                     collect (make-instance 'gbc-palette
                                            :kind kind
                                            :index p
                                            :colors-bgra colors-bgra
                                            :colors-rgb555 colors-rgb555))))
        (values (build-palettes :bg bg-bgra raw-bgp)
                (build-palettes :obj obj-bgra raw-obp))))))

;;; ---------------------------------------------------------------------------
;;; 9. Breakpoints & Watchpoints
;;; ---------------------------------------------------------------------------

(defmethod gbc-add-breakpoint ((m sameboy-machine) address &key (bank -1) symbol-name)
  (let* ((h (%require-sameboy-handle m))
         (addr (logand address #xFFFF))
         (id (%gx-gbc-bp-add h addr bank)))
    (when (< id 0)
      (error "Failed to add breakpoint at $~4,'0X (err ~D)" addr id))
    (let ((bp (make-instance 'gbc-breakpoint
                             :id id
                             :kind :exec
                             :address addr
                             :bank bank
                             :symbol-name symbol-name)))
      (push bp (%machine-breakpoints m))
      bp)))

(defmethod gbc-remove-breakpoint ((m sameboy-machine) id)
  (let* ((h (%require-sameboy-handle m))
         (rc (%gx-gbc-bp-remove h id)))
    (setf (%machine-breakpoints m)
          (remove id (%machine-breakpoints m) :key #'bp-id))
    (zerop rc)))

(defmethod gbc-clear-breakpoints ((m sameboy-machine))
  (%gx-gbc-bp-clear (%require-sameboy-handle m))
  (setf (%machine-breakpoints m) nil)
  t)

(defmethod gbc-add-watchpoint ((m sameboy-machine) address
                               &key (length 1) (flags '(:write)) symbol-name)
  (let* ((h (%require-sameboy-handle m))
         (addr (logand address #xFFFF))
         (len (max 1 length))
         (flag-list (if (listp flags) flags (list flags)))
         (mask (%watch-flags->mask flag-list))
         (id (%gx-gbc-wp-add h addr len mask)))
    (when (< id 0)
      (error "Failed to add watchpoint at $~4,'0X (err ~D)" addr id))
    (let ((wp (make-instance 'gbc-breakpoint
                             :id id
                             :kind :watch
                             :address addr
                             :length len
                             :flags flag-list
                             :symbol-name symbol-name)))
      (push wp (%machine-watchpoints m))
      wp)))

(defmethod gbc-remove-watchpoint ((m sameboy-machine) id)
  (let* ((h (%require-sameboy-handle m))
         (rc (%gx-gbc-wp-remove h id)))
    (setf (%machine-watchpoints m)
          (remove id (%machine-watchpoints m) :key #'bp-id))
    (zerop rc)))

(defmethod gbc-clear-watchpoints ((m sameboy-machine))
  (%gx-gbc-wp-clear (%require-sameboy-handle m))
  (setf (%machine-watchpoints m) nil)
  t)

;;; ---------------------------------------------------------------------------
;;; 10. Save States & Textual Debugger
;;; ---------------------------------------------------------------------------

(defmethod gbc-save-state ((m sameboy-machine) slot-name)
  (let* ((h (%require-sameboy-handle m))
         (key (string slot-name))
         (needed (%gx-gbc-save-state-size h)))
    (when (zerop needed)
      (error "gx_gbc_save_state_size returned 0"))
    (let* ((buf (make-array needed :element-type '(unsigned-byte 8) :initial-element 0))
           (rc (sb-sys:with-pinned-objects (buf)
                 (%gx-gbc-save-state-to-buffer h (sb-sys:vector-sap buf) needed))))
      (when (< rc 0)
        (error "gx_gbc_save_state_to_buffer failed (err ~D)" rc))
      (let* ((cpu (gbc-snapshot-cpu m))
             (slot (make-instance 'gbc-save-slot
                                  :name key
                                  :bytes buf
                                  :frame-count (cpu-frame-count cpu))))
        (setf (gethash key (%machine-save-slots m)) slot)
        slot))))

(defmethod gbc-load-state ((m sameboy-machine) slot-name)
  (let* ((h (%require-sameboy-handle m))
         (key (string slot-name))
         (slot (gethash key (%machine-save-slots m))))
    (unless slot
      (error "No save slot named ~S" key))
    (let* ((buf (%ensure-simple-u8-vector (slot-bytes slot)))
           (rc (sb-sys:with-pinned-objects (buf)
                 (%gx-gbc-load-state-from-buffer h (sb-sys:vector-sap buf) (length buf)))))
      (when (< rc 0)
        (error "gx_gbc_load_state_from_buffer failed for slot ~S (err ~D)" key rc)))
    (setf (gbc-last-stop m) (make-gbc-stop-event :reason :none))
    slot))

(defmethod gbc-save-state-file ((m sameboy-machine) path)
  (let* ((h (%require-sameboy-handle m))
         (namestr (sb-ext:native-namestring (merge-pathnames (pathname path))))
         (rc (%gx-gbc-save-state-file h namestr)))
    (when (< rc 0)
      (error "gx_gbc_save_state_file failed for ~A (err ~D)" namestr rc))
    t))

(defmethod gbc-load-state-file ((m sameboy-machine) path)
  (let* ((h (%require-sameboy-handle m))
         (namestr (sb-ext:native-namestring (merge-pathnames (pathname path))))
         (rc (%gx-gbc-load-state-file h namestr)))
    (when (< rc 0)
      (error "gx_gbc_load_state_file failed for ~A (err ~D)" namestr rc))
    (setf (gbc-last-stop m) (make-gbc-stop-event :reason :none))
    t))

(defmethod gbc-exec-debugger-cmd ((m sameboy-machine) command)
  (let* ((h (%require-sameboy-handle m))
         (buf (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))
         (n (sb-sys:with-pinned-objects (buf)
              (%gx-gbc-exec-debugger-cmd h (string command)
                                         (sb-sys:vector-sap buf) (length buf)))))
    (when (< n 0)
      (error "gx_gbc_exec_debugger_cmd failed (err ~D)" n))
    (%decode-c-octets buf n)))

(defmethod gbc-drain-log ((m sameboy-machine))
  (let* ((h (%require-sameboy-handle m))
         (buf (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))
         (n (sb-sys:with-pinned-objects (buf)
              (%gx-gbc-drain-log h (sb-sys:vector-sap buf) (length buf)))))
    (when (< n 0)
      (error "gx_gbc_drain_log failed (err ~D)" n))
    (%decode-c-octets buf n)))

;;; ---------------------------------------------------------------------------
;;; 11. Bulk Bus Read, Live Audio Sink, APU Levels & Battery SRAM (.sav)
;;; ---------------------------------------------------------------------------

(defmethod gbc-read-bus-slice-into ((m sameboy-machine) start-addr dst-vec count)
  (declare (type (simple-array (unsigned-byte 8) (*)) dst-vec)
           (type fixnum start-addr count))
  (let ((h (%require-sameboy-handle m)))
    (sb-sys:with-pinned-objects (dst-vec)
      (%gx-gbc-read-bus-slice h (logand start-addr #xFFFF)
                              (sb-sys:vector-sap dst-vec) (max 0 count)))))

(defmethod gbc-audio-start ((m sameboy-machine))
  (let ((h (%require-sameboy-handle m)))
    (zerop (%gx-gbc-audio-start h))))

(defmethod gbc-audio-stop ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (when h (%gx-gbc-audio-stop h)))
  nil)

(defmethod gbc-audio-running-p ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (and h (not (zerop (%gx-gbc-audio-running h))))))

(defmethod gbc-audio-muted-p ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (if h
        (not (zerop (%gx-gbc-get-audio-muted h)))
        (%machine-audio-muted m))))

(defmethod (setf gbc-audio-muted-p) (muted (m sameboy-machine))
  (let ((h (%sameboy-handle m))
        (flag (and muted t)))
    (setf (%machine-audio-muted m) flag)
    (when h (%gx-gbc-set-audio-muted h (if flag 1 0)))
    flag))

(defmethod gbc-audio-available-frames ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (if h (%gx-gbc-audio-available-frames h) 0)))

(defmethod gbc-audio-sample-rate ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (if h (max 1 (%gx-gbc-audio-sample-rate h)) 48000)))

(defmethod gbc-drain-audio-into ((m sameboy-machine) dst-s16 &optional max-frames)
  (declare (type (simple-array (signed-byte 16) (*)) dst-s16))
  (let ((h (%sameboy-handle m))
        (cap (floor (length dst-s16) 2)))
    (if (and h (plusp cap))
        (let ((limit (if max-frames (max 0 (min cap max-frames)) cap)))
          (if (plusp limit)
              (sb-sys:with-pinned-objects (dst-s16)
                (%gx-gbc-drain-audio h (sb-sys:vector-sap dst-s16) limit))
              0))
        0)))

(defmethod gbc-clear-audio ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (when h (%gx-gbc-clear-audio h)))
  (values))

(defmethod gbc-apu-levels-into ((m sameboy-machine) dst4)
  (declare (type (simple-array (unsigned-byte 8) (*)) dst4))
  (let ((h (%sameboy-handle m)))
    (if h
        (sb-sys:with-pinned-objects (dst4)
          (%gx-gbc-get-apu-levels h (sb-sys:vector-sap dst4)))
        (fill dst4 0)))
  dst4)

(defun %default-battery-path (m)
  (let ((rp (gbc-rom-path m)))
    (when rp
      (sb-ext:native-namestring (make-pathname :type "sav" :defaults (pathname rp))))))

(defmethod gbc-battery-size ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (if h (%gx-gbc-battery-size h) 0)))

(defmethod gbc-load-battery ((m sameboy-machine) &optional path)
  (let* ((h (%sameboy-handle m))
         (p (or (and path (sb-ext:native-namestring (merge-pathnames (pathname path))))
                (%default-battery-path m))))
    (when (and h p (> (%gx-gbc-battery-size h) 0) (probe-file p))
      (zerop (%gx-gbc-load-battery h p)))))

(defmethod gbc-save-battery ((m sameboy-machine) &optional path)
  (let* ((h (%sameboy-handle m))
         (p (or (and path (sb-ext:native-namestring (merge-pathnames (pathname path))))
                (%default-battery-path m))))
    (when (and h p (> (%gx-gbc-battery-size h) 0))
      (zerop (%gx-gbc-save-battery h p)))))

;;; ---------------------------------------------------------------------------
;;; 12. VRAM Tile Write-Provenance Tracker (Wave 7)
;;; ---------------------------------------------------------------------------

(defun %vram-prov-kind->keyword (code)
  (case code
    (1 :cpu)
    (2 :gdma)
    (3 :hdma)
    (otherwise :none)))

(defmethod gbc-vram-prov-start ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (and h (zerop (%gx-gbc-vram-prov-start h)))))

(defmethod gbc-vram-prov-stop ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (when h (%gx-gbc-vram-prov-stop h)))
  nil)

(defmethod gbc-vram-prov-reset ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (when h (%gx-gbc-vram-prov-reset h)))
  (values))

(defmethod gbc-vram-prov-active-p ((m sameboy-machine))
  (let ((h (%sameboy-handle m)))
    (and h (not (zerop (%gx-gbc-vram-prov-active h))))))

(defmethod gbc-vram-prov-entry ((m sameboy-machine) vram-bank tile-index)
  (let ((h (%sameboy-handle m)))
    (if (and h (integerp vram-bank) (<= 0 vram-bank 1)
             (integerp tile-index) (<= 0 tile-index 383))
        (sb-alien:with-alien ((st gx-gbc-vram-prov))
          (let ((rc (%gx-gbc-vram-prov-get h vram-bank tile-index (sb-alien:alien-sap st))))
            (if (> rc 0)
                (list :valid-p t
                      :kind (%vram-prov-kind->keyword (sb-alien:slot st 'kind))
                      :pc (sb-alien:slot st 'pc)
                      :rom-bank (sb-alien:slot st 'rom-bank)
                      :dma-src (sb-alien:slot st 'dma-src))
                (list :valid-p nil :kind :none :pc 0 :rom-bank 0 :dma-src 0))))
        (list :valid-p nil :kind :none :pc 0 :rom-bank 0 :dma-src 0))))
