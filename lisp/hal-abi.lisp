(in-package #:generix.hal)

;;; ---------------------------------------------------------------------------
;;; HAL Constants (must match c/hal.h)
;;; ---------------------------------------------------------------------------

(defconstant +hal-abi-version+         1)
(defconstant +hal-magic+               #x4C444548)
(defconstant +hal-handle-null+         0)
(defconstant +hal-event-ring-capacity+ 4096)
(defconstant +hal-event-ring-mask+     4095)
(defconstant +hal-string-arena-size+   65536)
(defconstant +hal-event-size+          64)
(defconstant +hal-draw-op-size+        64)
(defconstant +hal-max-draw-ops+        4096)

;; Event kinds
(defconstant +hal-ev-none+            0)
(defconstant +hal-ev-output-added+    1)
(defconstant +hal-ev-output-changed+  2)
(defconstant +hal-ev-output-removed+  3)
(defconstant +hal-ev-frame-tick+      4)
(defconstant +hal-ev-key+             16)
(defconstant +hal-ev-pointer-motion+  17)
(defconstant +hal-ev-pointer-button+  18)
(defconstant +hal-ev-pointer-axis+    19)
(defconstant +hal-ev-gesture-swipe+   20)
(defconstant +hal-ev-gesture-pinch+   21)
(defconstant +hal-gesture-begin+       0)
(defconstant +hal-gesture-update+      1)
(defconstant +hal-gesture-end+         2)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+hal-ev-gesture-swipe+ +hal-ev-gesture-pinch+ +hal-gesture-begin+
            +hal-gesture-update+ +hal-gesture-end+ hal-inject-gesture-swipe
            hal-ev-gesture-phase hal-ev-gesture-fingers hal-ev-gesture-cancelled
            hal-ev-gesture-dx hal-ev-gesture-dy hal-ev-gesture-scale hal-ev-gesture-rotation)))
(defconstant +hal-ev-surface-map+     32)
(defconstant +hal-ev-surface-unmap+   33)
(defconstant +hal-ev-surface-commit+  34)
(defconstant +hal-ev-surface-meta+    35)
(defconstant +hal-ev-surface-request+ 36)
(defconstant +hal-ev-emergency-reset+ 255)

;; Key states
(defconstant +hal-key-released+ 0)
(defconstant +hal-key-pressed+  1)
(defconstant +hal-key-repeat+   2)

;; Surface client request kinds (HAL_EV_SURFACE_REQUEST)
(defconstant +hal-req-move+       1)
(defconstant +hal-req-resize+     2)
(defconstant +hal-req-maximize+   3)
(defconstant +hal-req-fullscreen+ 4)
(defconstant +hal-req-close+      5)
(defconstant +hal-req-activate+   6)

;; Cursor shapes (HAL_CURSOR_*)
(defconstant +hal-cursor-default+ 0)
(defconstant +hal-cursor-pointer+ 1)
(defconstant +hal-cursor-text+    2)
(defconstant +hal-cursor-probe+   3)
(defconstant +hal-cursor-resize+  4)
(defconstant +hal-cursor-hidden+  5 "Hide the pointer until the next cursor shape request.")

;; Draw op kinds
(defconstant +hal-op-clear+           1)
(defconstant +hal-op-push-clip+       2)
(defconstant +hal-op-pop-clip+        3)
(defconstant +hal-op-rect+            4)
(defconstant +hal-op-textured-quad+   5)
(defconstant +hal-op-glyph-run+       6)
(defconstant +hal-op-foreign-surface+ 7)

;; Input routing grab flags
(defconstant +hal-grab-none+     0)
(defconstant +hal-grab-keyboard+ 1)
(defconstant +hal-grab-pointer+  2)

;; Texture pixel formats
(defconstant +hal-tex-fmt-rgba8888+        0)
(defconstant +hal-tex-fmt-bgra8888-premul+ 1)

;;; ---------------------------------------------------------------------------
;;; Formal Display Backend Protocol (Shared seam for wlroots & future kernel)
;;; ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(backend-set-touchpad-tap backend-get-touchpad-tap
            backend-set-touchpad-natural-scroll backend-get-touchpad-natural-scroll
            backend-set-touchpad-dwt backend-get-touchpad-dwt
            backend-set-pointer-accel-speed backend-get-pointer-accel-speed
            backend-set-pointer-accel-profile backend-get-pointer-accel-profile
            backend-set-pointer-left-handed backend-get-pointer-left-handed
            backend-set-xkb-config
            backend-set-keyboard-repeat backend-get-keyboard-repeat
            backend-set-xwayland-scale backend-get-xwayland-scale)))

(define-protocol display-backend
  "Low-level display, input, and surface compositing interface.
Implemented by the C11 wlroots/mock shim on Linux and by native drivers on a future Lisp kernel."
  (:generic backend-start (backend)
   "Initialize the backend and start its scanout/input loop.")
  (:generic backend-stop (backend)
   "Stop scanout/input and release native resources.")
  (:generic backend-wait-events (backend timeout-ms)
   "Block until events are available in the upbound ring or TIMEOUT-MS elapses.")
  (:generic backend-drain-events (backend handler-fn)
   "Drain pending upbound events, invoking (HANDLER-FN EVENT-SAP RING-STRINGS-SAP) without consing.")
  (:generic backend-begin-frame (backend output-id)
   "Acquire the writable back-buffer SAP for OUTPUT-ID.")
  (:generic backend-commit-frame (backend frame-buf-sap)
   "Atomically publish FRAME-BUF-SAP to Tier 0 for the next VSync scanout.")
  (:generic backend-configure-surface (backend surface-id width height state-flags)
   "Notify a foreign surface of its new geometry and activation flags.")
  (:generic backend-focus-surface (backend seat-id surface-id)
   "Give keyboard focus to a foreign surface.")
  (:generic backend-tap-navigation-key (backend surface-id keysym)
   "Queue one unmodified navigation tap for the focused foreign surface, or return NIL.")
  (:generic backend-close-surface (backend surface-id)
   "Request a foreign surface to close cleanly.")
  (:generic backend-create-texture (backend width height)
   "Allocate a GPU/backend texture and return its opaque handle.")
  (:generic backend-upload-texture (backend texture-id x y w h sap stride)
   "Upload RGBA8 pixels from foreign memory into TEXTURE-ID.")
  (:generic backend-destroy-texture (backend texture-id)
   "Release a previously allocated backend texture.")
  (:generic backend-display-name (backend)
   "Return the display/socket identifier (e.g. wayland-2) exposed by the backend.")
  (:generic backend-xwayland-display (backend)
   "Return the lazy XWayland DISPLAY name (e.g. :0) if active, or empty string.")
  (:generic backend-capture-rgba (backend output-id)
   "Capture the latest composited frame as (VALUES OCTETS WIDTH HEIGHT), or NIL on failure.")
  (:generic backend-set-emergency-chord (backend modifiers keycode)
   "Configure the Tier 0 hardware emergency reset key chord.")
  (:generic backend-set-touchpad-tap (backend enabled)
   "Set tap policy for attached and future touchpads. Accept T/NIL or 1/0.")
  (:generic backend-get-touchpad-tap (backend)
   "Return the requested tap policy as 1 (enabled) or 0 (disabled).")
  (:generic backend-set-touchpad-natural-scroll (backend enabled)
   "Set natural scrolling policy for attached and future libinput pointers. Accept T/NIL or 1/0.")
  (:generic backend-get-touchpad-natural-scroll (backend)
   "Return the requested natural scroll policy as 1 (enabled), 0 (disabled), or -1 (unsupported).")
  (:generic backend-set-touchpad-dwt (backend enabled)
   "Set disable-while-typing policy for attached and future touchpads. Accept T/NIL or 1/0.")
  (:generic backend-get-touchpad-dwt (backend)
   "Return the requested disable-while-typing policy as 1 (enabled), 0 (disabled), or -1 (unsupported).")
  (:generic backend-set-pointer-accel-speed (backend speed)
   "Set pointer acceleration speed in [-1.0, 1.0] for attached and future libinput pointers.")
  (:generic backend-get-pointer-accel-speed (backend)
   "Return the requested pointer acceleration speed as a double-float in [-1.0, 1.0].")
  (:generic backend-set-pointer-accel-profile (backend profile)
   "Set pointer acceleration profile (:FLAT/T/1 = flat, :ADAPTIVE/NIL/0 = adaptive).")
  (:generic backend-get-pointer-accel-profile (backend)
   "Return the pointer acceleration profile as 1 (flat), 0 (adaptive), or -1 (unsupported).")
  (:generic backend-set-pointer-left-handed (backend enabled)
   "Set left-handed pointer button mapping for attached and future pointers. Accept T/NIL or 1/0.")
  (:generic backend-get-pointer-left-handed (backend)
   "Return the left-handed pointer policy as 1 (enabled), 0 (disabled), or -1 (unsupported).")
  (:generic backend-set-xwayland-scale (backend native-p)
   "Set XWayland HiDPI scaling policy: 0/NIL = :scaled (compositor upscales), 1/T = :native (1:1 physical pixels).")
  (:generic backend-get-xwayland-scale (backend)
   "Return the XWayland HiDPI scaling policy as 1 (:native) or 0 (:scaled).")
  (:generic backend-set-input-grab (backend grab-flags)
   "Control whether Tier 0 forwards keyboard/pointer to Wayland clients or keeps them in Lisp.")
  (:generic backend-commit-count (backend)
   "Return the monotonic count of frames committed to Tier 0.")
  (:generic backend-fbuf-off-ops (backend)
   "Return the byte offset of the draw-op array inside a frame buffer.")
  (:generic backend-clipboard-set (backend text)
   "Publish UTF-8 TEXT onto the system Wayland clipboard (wlr_data_device).")
  (:generic backend-clipboard-get (backend)
   "Return current UTF-8 text from the system Wayland clipboard, or NIL if empty.")
  (:generic backend-set-cursor-shape (backend seat-id shape)
   "Set the compositor pointer cursor shape (HAL_CURSOR_*).")
  (:generic backend-set-xkb-options (backend options)
   "Apply XKB keyboard options string live (e.g. \"ctrl:nocaps\" or \"ctrl:swapcaps\").")
  (:generic backend-set-xkb-config (backend layout variant options)
   "Apply XKB layout, variant, and options strings live to attached and future keyboards.")
  (:generic backend-set-keyboard-repeat (backend rate-hz delay-ms)
   "Set keyboard repeat rate (5..120 Hz) and delay (100..1500 ms) for attached and future keyboards.")
  (:generic backend-get-keyboard-repeat (backend)
   "Return (VALUES RATE-HZ DELAY-MS) for keyboard repeat settings, or (VALUES NIL NIL) if unsupported."))

;;; ---------------------------------------------------------------------------
;;; SBCL Native FFI (sb-alien) to c/hal.h
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-type hal-config
  (sb-alien:struct hal-config
    (nested-p    (sb-alien:unsigned 32))
    (headless-p  (sb-alien:unsigned 32))
    (init-width  (sb-alien:unsigned 32))
    (init-height (sb-alien:unsigned 32))
    (refresh-hz  (sb-alien:unsigned 32))))

(sb-alien:define-alien-routine ("hal_abi_check" %hal-abi-check)
    (sb-alien:unsigned 32)
  (out-event-size      (* (sb-alien:unsigned 32)))
  (out-op-size         (* (sb-alien:unsigned 32)))
  (out-ring-off-write  (* (sb-alien:unsigned 32)))
  (out-ring-off-read   (* (sb-alien:unsigned 32)))
  (out-ring-off-events (* (sb-alien:unsigned 32)))
  (out-ring-off-strings (* (sb-alien:unsigned 32)))
  (out-swap-off-active (* (sb-alien:unsigned 32)))
  (out-swap-off-buf0   (* (sb-alien:unsigned 32)))
  (out-swap-buf-stride (* (sb-alien:unsigned 32)))
  (out-fbuf-off-ops    (* (sb-alien:unsigned 32))))

(sb-alien:define-alien-routine ("hal_create" %hal-create)
    sb-sys:system-area-pointer
  (cfg (* hal-config)))

(sb-alien:define-alien-routine ("hal_destroy" %hal-destroy)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_start" %hal-start)
    sb-alien:int
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_stop" %hal-stop)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(eval-when (:compile-toplevel :load-toplevel :execute) (export '(hal-wake +hal-hide-popups+)))
(defconstant +hal-hide-popups+ 4)
(sb-alien:define-alien-routine ("hal_wake" %hal-wake) sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_wait_events_io" %hal-wait-events-io)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (timeout-ms sb-alien:int)
  (pairs sb-alien:unsigned-long)
  (count sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("hal_wait_events" %hal-wait-events)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (timeout-ms sb-alien:int))

(sb-alien:define-alien-routine ("hal_get_event_ring" %hal-get-event-ring)
    sb-sys:system-area-pointer
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_get_frame_swap" %hal-get-frame-swap)
    sb-sys:system-area-pointer
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_begin_frame" %hal-begin-frame)
    sb-sys:system-area-pointer
  (ctx sb-sys:system-area-pointer)
  (output-id (sb-alien:unsigned 64)))

(sb-alien:define-alien-routine ("hal_commit_frame" %hal-commit-frame)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (buf sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_surface_configure" %hal-surface-configure)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (surface-id (sb-alien:unsigned 64))
  (width (sb-alien:unsigned 32))
  (height (sb-alien:unsigned 32))
  (state-flags (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_surface_focus" %hal-surface-focus)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (seat-id (sb-alien:unsigned 64))
  (surface-id (sb-alien:unsigned 64)))

(sb-alien:define-alien-routine ("hal_tap_navigation_key" %hal-tap-navigation-key)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (surface-id (sb-alien:unsigned 64))
  (keysym (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_surface_close" %hal-surface-close)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (surface-id (sb-alien:unsigned 64)))

(sb-alien:define-alien-routine ("hal_cursor_set_shape" %hal-cursor-set-shape)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (seat-id (sb-alien:unsigned 64))
  (shape (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_texture_create" %hal-texture-create)
    (sb-alien:unsigned 64)
  (ctx sb-sys:system-area-pointer)
  (width (sb-alien:unsigned 32))
  (height (sb-alien:unsigned 32))
  (format (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_texture_upload_region" %hal-texture-upload-region)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (texture-id (sb-alien:unsigned 64))
  (x (sb-alien:unsigned 32))
  (y (sb-alien:unsigned 32))
  (w (sb-alien:unsigned 32))
  (h (sb-alien:unsigned 32))
  (pixels sb-sys:system-area-pointer)
  (stride (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_texture_destroy" %hal-texture-destroy)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (texture-id (sb-alien:unsigned 64)))

(sb-alien:define-alien-routine ("hal_get_display_name" %hal-get-display-name)
    sb-alien:c-string
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_get_xwayland_display" %hal-get-xwayland-display)
    sb-alien:c-string
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_capture_rgba" %hal-capture-rgba)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (output-id (sb-alien:unsigned 64))
  (out-rgba sb-sys:system-area-pointer)
  (max-bytes (sb-alien:unsigned 32))
  (out-width (* (sb-alien:unsigned 32)))
  (out-height (* (sb-alien:unsigned 32))))

(sb-alien:define-alien-routine ("hal_set_emergency_chord" %hal-set-emergency-chord)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (modifiers (sb-alien:unsigned 32))
  (keycode (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_set_touchpad_tap" %hal-set-touchpad-tap) sb-alien:int
  (ctx sb-sys:system-area-pointer) (enabled sb-alien:int))
(sb-alien:define-alien-routine ("hal_get_touchpad_tap" %hal-get-touchpad-tap) sb-alien:int
  (ctx sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("hal_set_touchpad_natural_scroll" %hal-set-touchpad-natural-scroll) sb-alien:int
  (ctx sb-sys:system-area-pointer) (enabled sb-alien:int))
(sb-alien:define-alien-routine ("hal_get_touchpad_natural_scroll" %hal-get-touchpad-natural-scroll) sb-alien:int
  (ctx sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("hal_set_touchpad_dwt" %hal-set-touchpad-dwt) sb-alien:int
  (ctx sb-sys:system-area-pointer) (enabled sb-alien:int))
(sb-alien:define-alien-routine ("hal_get_touchpad_dwt" %hal-get-touchpad-dwt) sb-alien:int
  (ctx sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("hal_set_pointer_accel_speed" %hal-set-pointer-accel-speed) sb-alien:int
  (ctx sb-sys:system-area-pointer) (speed sb-alien:double-float))
(sb-alien:define-alien-routine ("hal_get_pointer_accel_speed" %hal-get-pointer-accel-speed) sb-alien:double-float
  (ctx sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("hal_set_pointer_accel_profile" %hal-set-pointer-accel-profile) sb-alien:int
  (ctx sb-sys:system-area-pointer) (flat-p sb-alien:int))
(sb-alien:define-alien-routine ("hal_get_pointer_accel_profile" %hal-get-pointer-accel-profile) sb-alien:int
  (ctx sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("hal_set_pointer_left_handed" %hal-set-pointer-left-handed) sb-alien:int
  (ctx sb-sys:system-area-pointer) (enabled sb-alien:int))
(sb-alien:define-alien-routine ("hal_get_pointer_left_handed" %hal-get-pointer-left-handed) sb-alien:int
  (ctx sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("hal_set_xwayland_scale" %hal-set-xwayland-scale) sb-alien:int
  (ctx sb-sys:system-area-pointer) (native-p sb-alien:int))
(sb-alien:define-alien-routine ("hal_get_xwayland_scale" %hal-get-xwayland-scale) sb-alien:int
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_set_input_grab" %hal-set-input-grab)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (grab-flags (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_inject_pointer_motion" %hal-inject-pointer-motion)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (abs-x sb-alien:single-float)
  (abs-y sb-alien:single-float))

(sb-alien:define-alien-routine ("hal_inject_pointer_button" %hal-inject-pointer-button)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (button (sb-alien:unsigned 32))
  (state (sb-alien:unsigned 32))
  (modifiers (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_inject_gesture_swipe" %hal-inject-gesture-swipe) sb-alien:void
  (ctx sb-sys:system-area-pointer) (phase (sb-alien:unsigned 32)) (fingers (sb-alien:unsigned 32))
  (dx sb-alien:single-float) (dy sb-alien:single-float) (cancelled (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_inject_key" %hal-inject-key)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (keycode (sb-alien:unsigned 32))
  (keysym (sb-alien:unsigned 32))
  (modifiers (sb-alien:unsigned 32))
  (state (sb-alien:unsigned 32)))

;; Mock helpers (present in libhal_mock.so)
(sb-alien:define-alien-routine ("hal_mock_inject_surface_map" %hal-mock-inject-surface-map)
    (sb-alien:unsigned 64)
  (ctx sb-sys:system-area-pointer)
  (app-id sb-alien:c-string)
  (title sb-alien:c-string)
  (w (sb-alien:unsigned 32))
  (h (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_mock_inject_key" %hal-mock-inject-key)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (keycode (sb-alien:unsigned 32))
  (keysym (sb-alien:unsigned 32))
  (modifiers (sb-alien:unsigned 32))
  (state (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_mock_get_scanout_count" %hal-mock-get-scanout-count)
    (sb-alien:unsigned 64)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_mock_get_last_op_count" %hal-mock-get-last-op-count)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_get_commit_count" %hal-get-commit-count)
    (sb-alien:unsigned 64)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("hal_clipboard_set_text" %hal-clipboard-set-text)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (utf8 sb-sys:system-area-pointer)
  (len (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_clipboard_get_text" %hal-clipboard-get-text)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (out-buf sb-sys:system-area-pointer)
  (cap (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_clipboard_watch_external" %hal-clipboard-watch-external)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (enabled sb-alien:int))

;; Keep VECTOR-SAP unboxed in the idle poll (otherwise 16 B per session step).
(declaim (inline %hal-clipboard-take-external))
(sb-alien:define-alien-routine ("hal_clipboard_take_external" %hal-clipboard-take-external)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (out-buf sb-sys:system-area-pointer)
  (cap (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_clipboard_set_data" %hal-clipboard-set-data)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (mime-type sb-alien:c-string)
  (data sb-sys:system-area-pointer)
  (len (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_clipboard_get_data" %hal-clipboard-get-data)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (mime-type sb-alien:c-string)
  (out-buf sb-sys:system-area-pointer)
  (cap (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("hal_set_xkb_options" %hal-set-xkb-options)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (options sb-alien:c-string))

(sb-alien:define-alien-routine ("hal_set_xkb_config" %hal-set-xkb-config)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (layout sb-alien:c-string)
  (variant sb-alien:c-string)
  (options sb-alien:c-string))

(sb-alien:define-alien-routine ("hal_set_keyboard_repeat" %hal-set-keyboard-repeat)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (rate-hz sb-alien:int)
  (delay-ms sb-alien:int))

(sb-alien:define-alien-routine ("hal_get_keyboard_repeat" %hal-get-keyboard-repeat)
    sb-alien:int
  (ctx sb-sys:system-area-pointer)
  (out-rate-hz (* sb-alien:int))
  (out-delay-ms (* sb-alien:int)))

(defvar *loaded-hal-library* nil)

(defvar *hal-library-generation* 0
  "Counts LOAD-HAL-LIBRARY calls. Loading a library that is already loaded unmaps it and
maps it again, possibly at another address. A cache of raw foreign addresses must
therefore be keyed on this counter: the library's name does not change on a reload.")

(defun load-hal-library (path)
  "Load a C11 HAL shared library (e.g. build/libhal_mock.so or build/libhal_wlroots.so).
Loading the same library again reloads it, so addresses taken from the earlier load are
no longer valid afterwards."
  (let ((truename (namestring (truename path))))
    (sb-alien:load-shared-object truename :dont-save t)
    (incf *hal-library-generation*)
    (setf *loaded-hal-library* truename)))

;;; ---------------------------------------------------------------------------
;;; Runtime-Verified Struct Offsets
;;; ---------------------------------------------------------------------------

(defstruct hal-layout
  (abi-version     0 :type (unsigned-byte 32))
  (event-size      0 :type (unsigned-byte 32))
  (op-size         0 :type (unsigned-byte 32))
  (ring-off-write  0 :type (unsigned-byte 32))
  (ring-off-read   0 :type (unsigned-byte 32))
  (ring-off-events 0 :type (unsigned-byte 32))
  (ring-off-strings 0 :type (unsigned-byte 32))
  (swap-off-active 0 :type (unsigned-byte 32))
  (swap-off-buf0   0 :type (unsigned-byte 32))
  (swap-buf-stride 0 :type (unsigned-byte 32))
  (fbuf-off-ops    0 :type (unsigned-byte 32)))

(defun verify-hal-abi ()
  "Query the loaded C shim for exact ABI version and struct offsets, asserting parity."
  (sb-alien:with-alien ((ev-sz (sb-alien:unsigned 32))
                        (op-sz (sb-alien:unsigned 32))
                        (r-wr  (sb-alien:unsigned 32))
                        (r-rd  (sb-alien:unsigned 32))
                        (r-ev  (sb-alien:unsigned 32))
                        (r-st  (sb-alien:unsigned 32))
                        (s-ac  (sb-alien:unsigned 32))
                        (s-b0  (sb-alien:unsigned 32))
                        (s-st  (sb-alien:unsigned 32))
                        (fb-op (sb-alien:unsigned 32)))
    (let ((ver (%hal-abi-check (sb-alien:addr ev-sz)
                               (sb-alien:addr op-sz)
                               (sb-alien:addr r-wr)
                               (sb-alien:addr r-rd)
                               (sb-alien:addr r-ev)
                               (sb-alien:addr r-st)
                               (sb-alien:addr s-ac)
                               (sb-alien:addr s-b0)
                               (sb-alien:addr s-st)
                               (sb-alien:addr fb-op))))
      (unless (= ver +hal-abi-version+)
        (error "HAL ABI mismatch: C=~D Lisp=~D" ver +hal-abi-version+))
      (unless (= ev-sz +hal-event-size+)
        (error "hal_event_t size mismatch: C=~D Lisp=~D" ev-sz +hal-event-size+))
      (unless (= op-sz +hal-draw-op-size+)
        (error "hal_draw_op_t size mismatch: C=~D Lisp=~D" op-sz +hal-draw-op-size+))
      (make-hal-layout :abi-version ver
                       :event-size ev-sz
                       :op-size op-sz
                       :ring-off-write r-wr
                       :ring-off-read r-rd
                       :ring-off-events r-ev
                       :ring-off-strings r-st
                       :swap-off-active s-ac
                       :swap-off-buf0 s-b0
                       :swap-buf-stride s-st
                       :fbuf-off-ops fb-op))))

;;; ---------------------------------------------------------------------------
;;; Zero-Cons Event Field Accessors (direct SAP loads matching c/hal.h)
;;; ---------------------------------------------------------------------------

(declaim (inline event-kind event-flags event-time-ns event-target
                 event-output-width event-output-height event-output-refresh-mhz
                 event-frame-seq
                 event-key-keycode event-key-keysym event-key-modifiers event-key-state
                 event-pointer-dx event-pointer-dy event-pointer-abs-x event-pointer-abs-y
                 event-pointer-button event-pointer-button-state event-pointer-button-modifiers
                 event-pointer-axis-dx event-pointer-axis-dy event-pointer-axis-discrete
                 event-surface-map-init-w event-surface-map-init-h
                 event-surface-map-app-id-off event-surface-map-app-id-len
                 event-surface-map-title-off event-surface-map-title-len
                 event-surface-meta-title-off event-surface-meta-title-len
                 event-surface-meta-app-id-off event-surface-meta-app-id-len))

(declaim (inline hal-ev-gesture-phase hal-ev-gesture-fingers hal-ev-gesture-cancelled
                 hal-ev-gesture-dx hal-ev-gesture-dy hal-ev-gesture-scale hal-ev-gesture-rotation))
(defun hal-ev-gesture-phase (sap)     (sb-sys:sap-ref-32 sap 24))
(defun hal-ev-gesture-fingers (sap)   (sb-sys:sap-ref-32 sap 28))
(defun hal-ev-gesture-cancelled (sap) (sb-sys:sap-ref-32 sap 32))
(defun hal-ev-gesture-dx (sap)        (sb-sys:sap-ref-single sap 36))
(defun hal-ev-gesture-dy (sap)        (sb-sys:sap-ref-single sap 40))
(defun hal-ev-gesture-scale (sap)     (sb-sys:sap-ref-single sap 44))
(defun hal-ev-gesture-rotation (sap)  (sb-sys:sap-ref-single sap 48))

(defun event-kind (sap)        (sb-sys:sap-ref-32 sap 0))
(defun event-flags (sap)       (sb-sys:sap-ref-32 sap 4))
(defun event-time-ns (sap)     (sb-sys:sap-ref-64 sap 8))
(defun event-target (sap)      (sb-sys:sap-ref-64 sap 16))

;; u.output at offset 24: x(24), y(28), width(32), height(36), refresh_mhz(40), scale_fp(44)
(defun event-output-x (sap)           (sb-sys:signed-sap-ref-32 sap 24))
(defun event-output-y (sap)           (sb-sys:signed-sap-ref-32 sap 28))
(defun event-output-width (sap)       (sb-sys:sap-ref-32 sap 32))
(defun event-output-height (sap)      (sb-sys:sap-ref-32 sap 36))
(defun event-output-refresh-mhz (sap) (sb-sys:sap-ref-32 sap 40))
(defun event-output-scale-fp (sap)    (sb-sys:sap-ref-32 sap 44))

;; u.frame at offset 24: frame_seq(24), present_time_ns(32), next_deadline_ns(40)
(defun event-frame-seq (sap)          (sb-sys:sap-ref-64 sap 24))

;; u.key at offset 24: keycode(24), keysym(28), modifiers(32), state(36)
(defun event-key-keycode (sap)        (sb-sys:sap-ref-32 sap 24))
(defun event-key-keysym (sap)         (sb-sys:sap-ref-32 sap 28))
(defun event-key-modifiers (sap)      (sb-sys:sap-ref-32 sap 32))
(defun event-key-state (sap)          (sb-sys:sap-ref-32 sap 36))

(defun keysym-character (ks)
  "Decode a direct ASCII, Latin-1 or Unicode keysym. Ignore controls,
function keys and invalid scalar values. Callers decide which modifiers
consume the event. This does not compose dead keys or run an input method."
  (cond ((or (<= #x20 ks #x7e) (<= #xa0 ks #xff)) (code-char ks))
        ((and (<= #x01000100 ks #x0110ffff)
              (not (<= #x0100d800 ks #x0100dfff)))
         (code-char (- ks #x01000000)))))

;; u.pointer_motion at offset 24: dx(24), dy(28), abs_x(32), abs_y(36)
(defun event-pointer-dx (sap)         (sb-sys:sap-ref-single sap 24))
(defun event-pointer-dy (sap)         (sb-sys:sap-ref-single sap 28))
(defun event-pointer-abs-x (sap)      (sb-sys:sap-ref-single sap 32))
(defun event-pointer-abs-y (sap)      (sb-sys:sap-ref-single sap 36))

;; u.pointer_button at offset 24: button(24), state(28), modifiers(32)
(defun event-pointer-button (sap)           (sb-sys:sap-ref-32 sap 24))
(defun event-pointer-button-state (sap)     (sb-sys:sap-ref-32 sap 28))
(defun event-pointer-button-modifiers (sap) (sb-sys:sap-ref-32 sap 32))

;; u.pointer_axis at offset 24: source(24), discrete(28), dx(32), dy(36)
(defun event-pointer-axis-discrete (sap)    (sb-sys:signed-sap-ref-32 sap 28))
(defun event-pointer-axis-dx (sap)          (sb-sys:sap-ref-single sap 32))
(defun event-pointer-axis-dy (sap)          (sb-sys:sap-ref-single sap 36))

;; u.surface_map at offset 24: parent(24), kind(32), init_w(36), init_h(40),
;; app_id_off(44), app_id_len(48), title_off(52), title_len(56)
(defun event-surface-map-init-w (sap)     (sb-sys:sap-ref-32 sap 36))
(defun event-surface-map-init-h (sap)     (sb-sys:sap-ref-32 sap 40))
(defun event-surface-map-app-id-off (sap) (sb-sys:sap-ref-32 sap 44))
(defun event-surface-map-app-id-len (sap) (sb-sys:sap-ref-32 sap 48))
(defun event-surface-map-title-off (sap)  (sb-sys:sap-ref-32 sap 52))
(defun event-surface-map-title-len (sap)  (sb-sys:sap-ref-32 sap 56))

;; u.surface_meta at offset 24: title_off(24), title_len(28), app_id_off(32), app_id_len(36), urgent(40)
(defun event-surface-meta-title-off (sap)  (sb-sys:sap-ref-32 sap 24))
(defun event-surface-meta-title-len (sap)  (sb-sys:sap-ref-32 sap 28))
(defun event-surface-meta-app-id-off (sap) (sb-sys:sap-ref-32 sap 32))
(defun event-surface-meta-app-id-len (sap) (sb-sys:sap-ref-32 sap 36))

;; u.surface_request at offset 24: request_kind(24), edges(28)
(defun event-surface-request-kind (sap)  (sb-sys:sap-ref-32 sap 24))
(defun event-surface-request-edges (sap) (sb-sys:sap-ref-32 sap 28))

(defun ring-decode-utf8 (strings-sap offset len)
  "Decode a slice from the ring-backed UTF-8 string arena into a Lisp string."
  (declare (type sb-sys:system-area-pointer strings-sap)
           (type (unsigned-byte 32) offset len))
  (if (or (zerop len) (> (+ offset len) +hal-string-arena-size+))
      ""
      (let ((octets (make-array len :element-type '(unsigned-byte 8))))
        (sb-kernel:copy-ub8-from-system-area strings-sap offset octets 0 len)
        (sb-ext:octets-to-string octets :external-format :utf-8))))

;;; ---------------------------------------------------------------------------
;;; Zero-Cons Draw-Op Writers (direct SAP stores into hal_frame_buffer_t)
;;; ---------------------------------------------------------------------------

(declaim (inline frame-buffer-op-count %write-draw-op
                 frame-buffer-emit-clear frame-buffer-emit-rect
                 frame-buffer-emit-textured-quad frame-buffer-emit-foreign-surface))

(defun frame-buffer-op-count (fbuf-sap)
  (declare (type sb-sys:system-area-pointer fbuf-sap))
  (sb-sys:sap-ref-32 fbuf-sap 16))

(defun %write-draw-op (fbuf-sap fbuf-off-ops kind flags handle
                       x y w h u0 v0 u1 v1 color-rgba border-rgba aux0 aux1)
  (declare (type sb-sys:system-area-pointer fbuf-sap)
           (type (unsigned-byte 32) fbuf-off-ops kind flags color-rgba border-rgba aux0 aux1)
           (type (unsigned-byte 64) handle)
           (type single-float x y w h u0 v0 u1 v1)
           (optimize (speed 3) (safety 0)))
  (let ((count (sb-sys:sap-ref-32 fbuf-sap 16)))
    (when (< count +hal-max-draw-ops+)
      (let ((off (+ fbuf-off-ops (the (unsigned-byte 32) (* count +hal-draw-op-size+)))))
        (setf (sb-sys:sap-ref-32 fbuf-sap (+ off 0))  kind
              (sb-sys:sap-ref-32 fbuf-sap (+ off 4))  flags
              (sb-sys:sap-ref-64 fbuf-sap (+ off 8))  handle
              (sb-sys:sap-ref-single fbuf-sap (+ off 16)) x
              (sb-sys:sap-ref-single fbuf-sap (+ off 20)) y
              (sb-sys:sap-ref-single fbuf-sap (+ off 24)) w
              (sb-sys:sap-ref-single fbuf-sap (+ off 28)) h
              (sb-sys:sap-ref-single fbuf-sap (+ off 32)) u0
              (sb-sys:sap-ref-single fbuf-sap (+ off 36)) v0
              (sb-sys:sap-ref-single fbuf-sap (+ off 40)) u1
              (sb-sys:sap-ref-single fbuf-sap (+ off 44)) v1
              (sb-sys:sap-ref-32 fbuf-sap (+ off 48)) color-rgba
              (sb-sys:sap-ref-32 fbuf-sap (+ off 52)) border-rgba
              (sb-sys:sap-ref-32 fbuf-sap (+ off 56)) aux0
              (sb-sys:sap-ref-32 fbuf-sap (+ off 60)) aux1)
        (setf (sb-sys:sap-ref-32 fbuf-sap 16) (1+ count))))
    count))

(defun frame-buffer-emit-clear (fbuf-sap fbuf-off-ops color-rgba)
  (%write-draw-op fbuf-sap fbuf-off-ops +hal-op-clear+ 0 0
                  0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0
                  color-rgba 0 0 0))

(defun frame-buffer-emit-rect (fbuf-sap fbuf-off-ops x y w h
                               &key (fill-rgba #x222630FF) (border-rgba #x64B5F6FF)
                                    (border-w 2.0) (radius 0.0))
  (%write-draw-op fbuf-sap fbuf-off-ops +hal-op-rect+ 0 0
                  x y w h border-w radius 0.0 0.0
                  fill-rgba border-rgba 0 0))

(defun frame-buffer-emit-textured-quad (fbuf-sap fbuf-off-ops texture-id x y w h
                                        &key (tint-rgba #xFFFFFFFF))
  (%write-draw-op fbuf-sap fbuf-off-ops +hal-op-textured-quad+ 0 texture-id
                  x y w h 0.0 0.0 1.0 1.0
                  tint-rgba 0 0 0))

(defun frame-buffer-emit-foreign-surface (fbuf-sap fbuf-off-ops surface-id x y w h
                                          &key (opacity 1.0))
  (%write-draw-op fbuf-sap fbuf-off-ops +hal-op-foreign-surface+ 0 surface-id
                  x y w h opacity 0.0 0.0 0.0
                  #xFFFFFFFF 0 0 0))

;;; ---------------------------------------------------------------------------
;;; C11 HAL Backend Implementation of DISPLAY-BACKEND Protocol
;;; ---------------------------------------------------------------------------

(defclass c-hal-backend ()
  ((ctx            :initarg :ctx :reader c-hal-backend-ctx)
   (layout         :initarg :layout :reader c-hal-backend-layout)
   (ring-sap       :initarg :ring-sap :reader c-hal-backend-ring-sap)
   (events-sap     :initarg :events-sap :reader c-hal-backend-events-sap)
   (event-slots    :reader c-hal-backend-event-slots)
   (strings-sap    :initarg :strings-sap :reader c-hal-backend-strings-sap)
   (fbuf-off-ops   :initarg :fbuf-off-ops :reader c-hal-backend-fbuf-off-ops)))

;; An indirect callback takes a boxed SAP. The ring never moves: box each
;; address once, including when this class is updated in a running image.
(defmethod shared-initialize :after ((backend c-hal-backend) slot-names &key)
  (declare (ignore slot-names))
  (unless (slot-boundp backend 'event-slots)
    (sb-vm:without-arena
      (let ((slots (make-array +hal-event-ring-capacity+))
            (base (c-hal-backend-events-sap backend)))
        (dotimes (i (length slots))
          (setf (svref slots i) (sb-sys:sap+ base (* i +hal-event-size+))))
        (setf (slot-value backend 'event-slots) slots)))))

(defun make-c-hal-backend (&key (nested-p nil) (headless-p t)
                                (width 1920) (height 1080) (refresh-hz 120))
  (let ((layout (verify-hal-abi)))
    (sb-alien:with-alien ((cfg hal-config))
      (setf (sb-alien:slot cfg 'nested-p)    (if nested-p 1 0)
            (sb-alien:slot cfg 'headless-p)  (if headless-p 1 0)
            (sb-alien:slot cfg 'init-width)  width
            (sb-alien:slot cfg 'init-height) height
            (sb-alien:slot cfg 'refresh-hz)  refresh-hz)
      (let ((ctx (%hal-create (sb-alien:addr cfg))))
        (when (sb-sys:sap= ctx (sb-sys:int-sap 0))
          (error "hal_create returned NULL"))
        (let* ((ring-sap (%hal-get-event-ring ctx))
               (events-sap (sb-sys:sap+ ring-sap (hal-layout-ring-off-events layout)))
               (strings-sap (sb-sys:sap+ ring-sap (hal-layout-ring-off-strings layout))))
          (make-instance 'c-hal-backend
                         :ctx ctx
                         :layout layout
                         :ring-sap ring-sap
                         :events-sap events-sap
                         :strings-sap strings-sap
                         :fbuf-off-ops (hal-layout-fbuf-off-ops layout)))))))

(defun destroy-c-hal-backend (backend)
  (%hal-destroy (c-hal-backend-ctx backend)))

(defmethod backend-start ((backend c-hal-backend))
  (let ((rc (%hal-start (c-hal-backend-ctx backend))))
    (unless (zerop rc)
      (error "hal_start failed with code ~D" rc))
    t))

(defmethod backend-stop ((backend c-hal-backend))
  (%hal-stop (c-hal-backend-ctx backend)))

(defun hal-wake (backend)
  "Interrupt a wlroots backend wait from another thread. Join producers before destroying BACKEND."
  (%hal-wake (c-hal-backend-ctx backend)))

(defmethod backend-wait-events ((backend c-hal-backend) timeout-ms)
  (%hal-wait-events (c-hal-backend-ctx backend) timeout-ms))

(defgeneric backend-wait-io (backend timeout-ms pairs count)
  (:documentation "Wait for display input or any of COUNT (fd, watch-write) pairs in a signed 32-bit vector."))

(defmethod backend-wait-io (backend timeout-ms pairs count)
  ;; Backends without Unix descriptor support still service live transports.
  (declare (ignore pairs))
  (backend-wait-events backend (if (plusp count) (min timeout-ms 16) timeout-ms)))

(defmethod backend-wait-io ((backend c-hal-backend) timeout-ms pairs count)
  (declare (type (simple-array (signed-byte 32) (*)) pairs)
           (type fixnum count))
  (assert (<= 0 count (ash (length pairs) -1)))
  (sb-sys:with-pinned-objects (pairs)
    (%hal-wait-events-io (c-hal-backend-ctx backend) timeout-ms
                         (sb-sys:sap-int (sb-sys:vector-sap pairs)) count)))

(defmethod backend-drain-events ((backend c-hal-backend) handler-fn)
  (declare (type function handler-fn)
           (optimize (speed 3) (safety 1)))
  (let* ((layout (c-hal-backend-layout backend))
         (ring-sap (c-hal-backend-ring-sap backend))
         (off-write (hal-layout-ring-off-write layout))
         (off-read (hal-layout-ring-off-read layout))
         (w (sb-sys:sap-ref-32 ring-sap off-write))
         (r (sb-sys:sap-ref-32 ring-sap off-read)))
    (declare (type (unsigned-byte 32) off-write off-read w r))
    (when (= r w)
      (return-from backend-drain-events 0))
    (let ((event-slots (the simple-vector (c-hal-backend-event-slots backend)))
          (strings-sap (c-hal-backend-strings-sap backend))
          (count 0))
      (declare (type fixnum count))
      (sb-thread:barrier (:read))
      (unwind-protect
           (loop while (/= r w) do
             (let ((slot (logand r +hal-event-ring-mask+)))
               ;; Advance the local consumer cursor before dispatching so a
               ;; non-local exit still commits ring-sap[off-read] past the
               ;; failing event once the handler unwinds (never wedging/replaying
               ;; the ring, while keeping the slot protected until after unwind).
               (setf r (logand (1+ r) #xFFFFFFFF))
               (incf count)
               (funcall handler-fn (svref event-slots slot) strings-sap)))
        (when (> count 0)
          (sb-thread:barrier (:write))
          (setf (sb-sys:sap-ref-32 ring-sap off-read) r)))
      count)))

(defmethod backend-begin-frame ((backend c-hal-backend) output-id)
  (%hal-begin-frame (c-hal-backend-ctx backend) output-id))

(defmethod backend-commit-frame ((backend c-hal-backend) frame-buf-sap)
  (%hal-commit-frame (c-hal-backend-ctx backend) frame-buf-sap))

(defmethod backend-configure-surface ((backend c-hal-backend) surface-id width height state-flags)
  (%hal-surface-configure (c-hal-backend-ctx backend) surface-id width height state-flags))

(defmethod backend-focus-surface ((backend c-hal-backend) seat-id surface-id)
  (%hal-surface-focus (c-hal-backend-ctx backend) seat-id surface-id))

(defmethod backend-tap-navigation-key (backend surface-id keysym)
  (declare (ignore backend surface-id keysym)) nil)

(defmethod backend-tap-navigation-key ((backend c-hal-backend) surface-id keysym)
  (and (sb-sys:find-foreign-symbol-address "hal_tap_navigation_key")
       (plusp (%hal-tap-navigation-key (c-hal-backend-ctx backend) surface-id keysym))))

(defmethod backend-close-surface ((backend c-hal-backend) surface-id)
  (%hal-surface-close (c-hal-backend-ctx backend) surface-id))

(defmethod backend-create-texture ((backend c-hal-backend) width height)
  (%hal-texture-create (c-hal-backend-ctx backend) width height +hal-tex-fmt-bgra8888-premul+))

(defmethod backend-upload-texture ((backend c-hal-backend) texture-id x y w h sap stride)
  (%hal-texture-upload-region (c-hal-backend-ctx backend) texture-id x y w h sap stride))

(defmethod backend-destroy-texture ((backend c-hal-backend) texture-id)
  (%hal-texture-destroy (c-hal-backend-ctx backend) texture-id))

(defmethod backend-display-name ((backend c-hal-backend))
  (%hal-get-display-name (c-hal-backend-ctx backend)))

(defmethod backend-xwayland-display ((backend c-hal-backend))
  (%hal-get-xwayland-display (c-hal-backend-ctx backend)))

(defgeneric backend-bridge-socket (backend)
  (:documentation "Return the Unix SEQPACKET socket path for the optional Phase C out-of-process Wayland/X11 bridge, or \"\" when unsupported."))

(defmethod backend-bridge-socket (backend)
  (declare (ignore backend))
  "")

(sb-alien:define-alien-routine ("hal_kms_get_bridge_socket" %hal-kms-get-bridge-socket)
    sb-alien:c-string
  (ctx sb-sys:system-area-pointer))

(defmethod backend-bridge-socket ((backend c-hal-backend))
  (if (sb-sys:find-foreign-symbol-address "hal_kms_get_bridge_socket")
      (or (%hal-kms-get-bridge-socket (c-hal-backend-ctx backend)) "")
      ""))

(defgeneric backend-probe-outputs (backend))

(defun %probe-capture-bytes (backend output-id)
  "Query physical pixel byte size for OUTPUT-ID (or first enabled output) via hal_probe_output, or NIL."
  (when (sb-sys:find-foreign-symbol-address "hal_probe_output")
    (let* ((heads (ignore-errors (backend-probe-outputs backend)))
           (head (if (and output-id (/= output-id +hal-handle-null+))
                     (find output-id heads :key (lambda (h) (getf h :id)))
                     (find-if (lambda (h) (getf h :enabled)) heads))))
      (when head
        (let ((w (getf head :width))
              (h (getf head :height)))
          (when (and (integerp w) (integerp h) (> w 0) (> h 0))
            (* w h 4)))))))

(defmethod backend-capture-rgba ((backend c-hal-backend) output-id)
  (let ((probed-bytes (%probe-capture-bytes backend output-id)))
    (when (and probed-bytes (> probed-bytes 0))
      (let ((out (make-array probed-bytes :element-type '(unsigned-byte 8))))
        (sb-alien:with-alien ((w (sb-alien:unsigned 32))
                              (h (sb-alien:unsigned 32)))
          (let ((rc (sb-sys:with-pinned-objects (out)
                      (%hal-capture-rgba (c-hal-backend-ctx backend)
                                         output-id
                                         (sb-sys:vector-sap out)
                                         probed-bytes
                                         (sb-alien:addr w)
                                         (sb-alien:addr h)))))
            (when (zerop rc)
              (let ((nbytes (* w h 4)))
                (return-from backend-capture-rgba
                  (values (if (= nbytes probed-bytes)
                              out
                              (subseq out 0 nbytes))
                          w h))))
            (when (or (= rc -2)
                      (>= probed-bytes (* 4096 2160 4))
                      (string= (backend-display-name backend) "mock"))
              (return-from backend-capture-rgba (values nil 0 0)))))))
    (let* ((max-w 4096)
           (max-h 2160)
           (max-bytes (* max-w max-h 4))
           (buf (sb-alien:make-alien (sb-alien:unsigned 8) max-bytes)))
      (unwind-protect
           (sb-alien:with-alien ((w (sb-alien:unsigned 32))
                                 (h (sb-alien:unsigned 32)))
             (let ((rc (%hal-capture-rgba (c-hal-backend-ctx backend)
                                          output-id
                                          (sb-alien:alien-sap buf)
                                          max-bytes
                                          (sb-alien:addr w)
                                          (sb-alien:addr h))))
               (if (zerop rc)
                   (let* ((nbytes (* w h 4))
                          (out (make-array nbytes :element-type '(unsigned-byte 8))))
                     (sb-kernel:copy-ub8-from-system-area (sb-alien:alien-sap buf) 0 out 0 nbytes)
                     (values out w h))
                   (values nil 0 0))))
        (sb-alien:free-alien buf)))))

(defmethod backend-set-emergency-chord ((backend c-hal-backend) modifiers keycode)
  (%hal-set-emergency-chord (c-hal-backend-ctx backend) modifiers keycode))

;; Backends without configurable touchpads report unsupported.
(defmethod backend-set-touchpad-tap (backend enabled)
  (declare (ignore backend enabled)) -1)

(defmethod backend-get-touchpad-tap (backend)
  (declare (ignore backend)) -1)

(defmethod backend-set-touchpad-tap ((backend c-hal-backend) enabled)
  (%hal-set-touchpad-tap (c-hal-backend-ctx backend)
                         (ecase enabled ((t 1) 1) ((nil 0) 0))))

(defmethod backend-get-touchpad-tap ((backend c-hal-backend))
  (%hal-get-touchpad-tap (c-hal-backend-ctx backend)))

(defmethod backend-set-touchpad-natural-scroll (backend enabled)
  (declare (ignore backend enabled)) -1)

(defmethod backend-get-touchpad-natural-scroll (backend)
  (declare (ignore backend)) -1)

(defmethod backend-set-touchpad-natural-scroll ((backend c-hal-backend) enabled)
  (if (sb-sys:find-foreign-symbol-address "hal_set_touchpad_natural_scroll")
      (%hal-set-touchpad-natural-scroll (c-hal-backend-ctx backend)
                                        (ecase enabled ((t 1) 1) ((nil 0) 0)))
      -1))

(defmethod backend-get-touchpad-natural-scroll ((backend c-hal-backend))
  (if (sb-sys:find-foreign-symbol-address "hal_get_touchpad_natural_scroll")
      (%hal-get-touchpad-natural-scroll (c-hal-backend-ctx backend))
      -1))

(defmethod backend-set-touchpad-dwt (backend enabled)
  (declare (ignore backend enabled)) -1)

(defmethod backend-get-touchpad-dwt (backend)
  (declare (ignore backend)) -1)

(defmethod backend-set-touchpad-dwt ((backend c-hal-backend) enabled)
  (if (sb-sys:find-foreign-symbol-address "hal_set_touchpad_dwt")
      (%hal-set-touchpad-dwt (c-hal-backend-ctx backend)
                             (ecase enabled ((t 1) 1) ((nil 0) 0)))
      -1))

(defmethod backend-get-touchpad-dwt ((backend c-hal-backend))
  (if (sb-sys:find-foreign-symbol-address "hal_get_touchpad_dwt")
      (%hal-get-touchpad-dwt (c-hal-backend-ctx backend))
      -1))

(defmethod backend-set-pointer-accel-speed (backend speed)
  (declare (ignore backend speed)) -1)

(defmethod backend-get-pointer-accel-speed (backend)
  (declare (ignore backend)) 0.0d0)

(defmethod backend-set-pointer-accel-speed ((backend c-hal-backend) speed)
  (if (sb-sys:find-foreign-symbol-address "hal_set_pointer_accel_speed")
      (%hal-set-pointer-accel-speed (c-hal-backend-ctx backend)
                                    (float (or speed 0.0d0) 1.0d0))
      -1))

(defmethod backend-get-pointer-accel-speed ((backend c-hal-backend))
  (if (sb-sys:find-foreign-symbol-address "hal_get_pointer_accel_speed")
      (%hal-get-pointer-accel-speed (c-hal-backend-ctx backend))
      0.0d0))

(defmethod backend-set-pointer-accel-profile (backend profile)
  (declare (ignore backend profile)) -1)

(defmethod backend-get-pointer-accel-profile (backend)
  (declare (ignore backend)) -1)

(defmethod backend-set-pointer-accel-profile ((backend c-hal-backend) profile)
  (if (sb-sys:find-foreign-symbol-address "hal_set_pointer_accel_profile")
      (%hal-set-pointer-accel-profile (c-hal-backend-ctx backend)
                                      (ecase profile ((t 1 :flat) 1) ((nil 0 :adaptive) 0)))
      -1))

(defmethod backend-get-pointer-accel-profile ((backend c-hal-backend))
  (if (sb-sys:find-foreign-symbol-address "hal_get_pointer_accel_profile")
      (%hal-get-pointer-accel-profile (c-hal-backend-ctx backend))
      -1))

(defmethod backend-set-pointer-left-handed (backend enabled)
  (declare (ignore backend enabled)) -1)

(defmethod backend-get-pointer-left-handed (backend)
  (declare (ignore backend)) -1)

(defmethod backend-set-pointer-left-handed ((backend c-hal-backend) enabled)
  (if (sb-sys:find-foreign-symbol-address "hal_set_pointer_left_handed")
      (%hal-set-pointer-left-handed (c-hal-backend-ctx backend)
                                    (ecase enabled ((t 1) 1) ((nil 0) 0)))
      -1))

(defmethod backend-get-pointer-left-handed ((backend c-hal-backend))
  (if (sb-sys:find-foreign-symbol-address "hal_get_pointer_left_handed")
      (%hal-get-pointer-left-handed (c-hal-backend-ctx backend))
      -1))

(defmethod backend-set-xwayland-scale (backend native-p)
  (declare (ignore backend native-p)) -1)

(defmethod backend-get-xwayland-scale (backend)
  (declare (ignore backend)) -1)

(defmethod backend-set-xwayland-scale ((backend c-hal-backend) native-p)
  (%hal-set-xwayland-scale (c-hal-backend-ctx backend)
                           (ecase native-p ((t 1 :native) 1) ((nil 0 :scaled) 0))))

(defmethod backend-get-xwayland-scale ((backend c-hal-backend))
  (%hal-get-xwayland-scale (c-hal-backend-ctx backend)))

(defmethod backend-set-input-grab ((backend c-hal-backend) grab-flags)
  (%hal-set-input-grab (c-hal-backend-ctx backend) grab-flags))

(defmethod backend-commit-count ((backend c-hal-backend))
  (%hal-get-commit-count (c-hal-backend-ctx backend)))

(defmethod backend-fbuf-off-ops ((backend c-hal-backend))
  (c-hal-backend-fbuf-off-ops backend))

(defmethod backend-clipboard-set ((backend c-hal-backend) text)
  (let* ((octets (sb-ext:string-to-octets (or text "") :external-format :utf-8))
         (len (length octets)))
    (sb-sys:with-pinned-objects (octets)
      (%hal-clipboard-set-text (c-hal-backend-ctx backend)
                               (sb-sys:vector-sap octets)
                               len))))

(defvar *clipboard-copy-hook* nil
  "Optional observer of accepted high-level text copies. Raw backend writes stay private.")

(defun copy-clipboard-text (backend text &key (history :native))
  "Return T only if BACKEND accepts all of nonempty TEXT, otherwise NIL.
Use :HISTORY NIL for sensitive or separately recorded typed copies and
:EXTERNAL for browser-originated text. Use BACKEND-CLIPBOARD-SET directly
for private writes and clears. Acceptance does not guarantee later paste."
  (when (and backend (stringp text) (plusp (length text)))
    (handler-case
        (let ((accepted (backend-clipboard-set backend text)))
          (when (typecase accepted
                  (integer (= accepted (length (sb-ext:string-to-octets text :external-format :utf-8))))
                  (string (string= accepted text)))
            ;; A history error cannot undo a completed copy or cause a retry.
            (when (and *clipboard-copy-hook* (member history '(:native :external)))
              (ignore-errors (funcall *clipboard-copy-hook* backend text history)))
            t))
      (error () nil))))

(defgeneric backend-watch-external-clipboard (backend enabled)
  (:documentation "Start a new external text capture interval, discarding pending history.
Return true on success. Disabling capture leaves the ordinary clipboard alone.")
  (:method (backend enabled) nil))

(defgeneric backend-take-external-clipboard (backend buffer)
  (:documentation "Consume one completed external offer into octet BUFFER. Return its byte count or zero.")
  (:method (backend buffer) 0))

(defmethod backend-watch-external-clipboard ((backend c-hal-backend) enabled)
  (and (sb-sys:find-foreign-symbol-address "hal_clipboard_watch_external")
       (sb-sys:find-foreign-symbol-address "hal_clipboard_take_external")
       (zerop (%hal-clipboard-watch-external (c-hal-backend-ctx backend) (if enabled 1 0)))))

(defmethod backend-take-external-clipboard ((backend c-hal-backend) buffer)
  ;; This method runs only after a successful opt-in on a supporting backend.
  (check-type buffer (simple-array (unsigned-byte 8) (*)))
  (sb-sys:with-pinned-objects (buffer)
    (max 0 (%hal-clipboard-take-external (c-hal-backend-ctx backend)
                                         (sb-sys:vector-sap buffer) (length buffer)))))

(defmethod backend-clipboard-get ((backend c-hal-backend))
  (let* ((cap 65536)
         (octets (make-array cap :element-type '(unsigned-byte 8)))
         (n (sb-sys:with-pinned-objects (octets)
              (%hal-clipboard-get-text (c-hal-backend-ctx backend)
                                       (sb-sys:vector-sap octets)
                                       cap))))
    (when (> n 0)
      ;; A foreign text/plain provider can send malformed UTF-8. Show
      ;; the bad byte in the destination instead of unwinding a key event.
      (sb-ext:octets-to-string octets :end n
                               :external-format (list :utf-8 :replacement (code-char #xfffd))))))

(defgeneric backend-clipboard-set-data (backend mime-type octets)
  (:documentation "Publish OCTETS with MIME-TYPE. Return the accepted byte count, or a negative value on rejection."))

(defgeneric backend-clipboard-get-data (backend mime-type)
  (:documentation "Return binary octets for MIME-TYPE from the Wayland clipboard, or NIL if absent."))

;; An independent fallback cache cannot observe native ownership changes.
;; Backends without MIME support must decline the write.
(defmethod backend-clipboard-set-data (backend mime-type octets)
  (declare (ignore backend mime-type octets))
  -1)

(defmethod backend-clipboard-get-data (backend mime-type)
  (declare (ignore backend mime-type))
  nil)

(defmethod backend-clipboard-set-data ((backend c-hal-backend) mime-type octets)
  (let* ((bytes (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                    octets
                    (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (len (length bytes))
         (mime (or mime-type "application/octet-stream")))
    (if (sb-sys:find-foreign-symbol-address "hal_clipboard_set_data")
        (sb-sys:with-pinned-objects (bytes)
          (%hal-clipboard-set-data (c-hal-backend-ctx backend)
                                   mime
                                   (sb-sys:vector-sap bytes)
                                   len))
        (call-next-method))))

(defmethod backend-clipboard-get-data ((backend c-hal-backend) mime-type)
  (let ((mime (or mime-type "")))
    (if (sb-sys:find-foreign-symbol-address "hal_clipboard_get_data")
        (let ((total (%hal-clipboard-get-data (c-hal-backend-ctx backend) mime (sb-sys:int-sap 0) 0)))
          (when (> total 0)
            (let* ((out (make-array total :element-type '(unsigned-byte 8)))
                   (n (sb-sys:with-pinned-objects (out)
                        (%hal-clipboard-get-data (c-hal-backend-ctx backend)
                                                 mime
                                                 (sb-sys:vector-sap out)
                                                 total))))
              (when (> n 0)
                (if (= n total) out (subseq out 0 n))))))
        (call-next-method))))

(defmethod backend-set-cursor-shape ((backend c-hal-backend) seat-id shape)
  (%hal-cursor-set-shape (c-hal-backend-ctx backend) seat-id shape))

(defmethod backend-set-xkb-options ((backend c-hal-backend) options)
  (%hal-set-xkb-options (c-hal-backend-ctx backend) (or options "")))

(defmethod backend-set-xkb-config (backend layout variant options)
  (declare (ignore layout variant))
  (backend-set-xkb-options backend (or options "")))

(defmethod backend-set-xkb-config ((backend c-hal-backend) layout variant options)
  (if (sb-sys:find-foreign-symbol-address "hal_set_xkb_config")
      (%hal-set-xkb-config (c-hal-backend-ctx backend)
                           (or layout "")
                           (or variant "")
                           (or options ""))
      (backend-set-xkb-options backend (or options ""))))

(defmethod backend-set-keyboard-repeat (backend rate-hz delay-ms)
  (declare (ignore backend rate-hz delay-ms)) -1)

(defmethod backend-get-keyboard-repeat (backend)
  (declare (ignore backend)) (values nil nil))

(defmethod backend-set-keyboard-repeat ((backend c-hal-backend) rate-hz delay-ms)
  (if (sb-sys:find-foreign-symbol-address "hal_set_keyboard_repeat")
      (%hal-set-keyboard-repeat (c-hal-backend-ctx backend)
                                (truncate (or rate-hz 35))
                                (truncate (or delay-ms 250)))
      -1))

(defmethod backend-get-keyboard-repeat ((backend c-hal-backend))
  (if (sb-sys:find-foreign-symbol-address "hal_get_keyboard_repeat")
      (sb-alien:with-alien ((rate sb-alien:int)
                            (delay sb-alien:int))
        (if (zerop (%hal-get-keyboard-repeat (c-hal-backend-ctx backend)
                                             (sb-alien:addr rate)
                                             (sb-alien:addr delay)))
            (values rate delay)
            (values nil nil)))
      (values nil nil)))

;; Mock test helpers
(defun hal-mock-inject-surface-map (backend app-id title w h)
  (%hal-mock-inject-surface-map (c-hal-backend-ctx backend) app-id title w h))

(defun hal-mock-inject-key (backend keycode keysym modifiers state)
  (%hal-mock-inject-key (c-hal-backend-ctx backend) keycode keysym modifiers state))

(defun hal-mock-get-scanout-count (backend)
  (%hal-mock-get-scanout-count (c-hal-backend-ctx backend)))

(defun hal-mock-get-last-op-count (backend)
  (%hal-mock-get-last-op-count (c-hal-backend-ctx backend)))

;; General synthetic input injection (works on both mock and wlroots backends)
(defun hal-inject-pointer-motion (backend abs-x abs-y)
  (%hal-inject-pointer-motion (c-hal-backend-ctx backend)
                              (float abs-x 1.0f0)
                              (float abs-y 1.0f0)))

(defun hal-inject-pointer-button (backend button state &optional (modifiers 0))
  (%hal-inject-pointer-button (c-hal-backend-ctx backend) button state modifiers))

(defun hal-inject-gesture-swipe (backend phase fingers dx dy cancelled)
  (%hal-inject-gesture-swipe (c-hal-backend-ctx backend) phase fingers
                             (float dx 1f0) (float dy 1f0)
                             (if (or (null cancelled) (eql cancelled 0)) 0 1)))

(defun hal-inject-key (backend keycode keysym modifiers state)
  (%hal-inject-key (c-hal-backend-ctx backend) keycode keysym modifiers state))

;;; Output transactions are cold-path operations. All coordinates are logical,
;;; while mode dimensions and refresh rates are physical pixels and millihertz.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(backend-probe-outputs backend-apply-output-config
            backend-set-output-power backend-get-output-power)))

(sb-alien:define-alien-type output-config
  (sb-alien:struct output-config
    (id (sb-alien:unsigned 64)) (x sb-alien:int) (y sb-alien:int)
    (width sb-alien:int) (height sb-alien:int) (refresh-mhz sb-alien:int)
    (scale sb-alien:float) (transform (sb-alien:unsigned 32)) (enabled (sb-alien:unsigned 32))))
(sb-alien:define-alien-type output-mode
  (sb-alien:struct output-mode (width sb-alien:int) (height sb-alien:int)
                               (refresh-mhz sb-alien:int) (preferred sb-alien:int)))
(sb-alien:define-alien-type output-info
  (sb-alien:struct output-info (config output-config)
    (name (array sb-alien:char 128)) (make (array sb-alien:char 128))
    (model (array sb-alien:char 128)) (serial (array sb-alien:char 128))))
(sb-alien:define-alien-routine ("hal_probe_output" %probe-output) sb-alien:int
  (ctx sb-sys:system-area-pointer) (index (sb-alien:unsigned 32)) (info (* output-info))
  (modes (* output-mode)) (capacity (sb-alien:unsigned 32)))
(sb-alien:define-alien-routine ("hal_apply_output_config" %apply-output-config) sb-alien:int
  (ctx sb-sys:system-area-pointer) (configs (* output-config)) (count (sb-alien:unsigned 32)))
(sb-alien:define-alien-routine ("hal_set_output_power" %set-output-power) sb-alien:int
  (ctx sb-sys:system-area-pointer) (output-id (sb-alien:unsigned 64)) (on sb-alien:int))
(sb-alien:define-alien-routine ("hal_get_output_power" %get-output-power) sb-alien:int
  (ctx sb-sys:system-area-pointer) (output-id (sb-alien:unsigned 64)))

(defgeneric backend-apply-output-config (backend configs))

(defgeneric backend-set-output-power (backend output-id on-p)
  (:documentation "Set DPMS display power state for OUTPUT-ID (or 0 / +HAL-HANDLE-NULL+ for all outputs). Returns T on success."))

(defgeneric backend-get-output-power (backend output-id)
  (:documentation "Return T if OUTPUT-ID (or primary output when 0) is powered on, NIL if blanked, or :UNSUPPORTED."))

(defmethod backend-set-output-power (backend output-id on-p)
  (declare (ignore backend output-id on-p))
  nil)

(defmethod backend-get-output-power (backend output-id)
  (declare (ignore backend output-id))
  :unsupported)

(defun probe-head (backend index)
  (sb-alien:with-alien ((info output-info))
    (loop with capacity = 16
          for modes = (sb-alien:make-alien output-mode capacity)
          do (unwind-protect
                 (let ((n (%probe-output (c-hal-backend-ctx backend) index (sb-alien:addr info) modes capacity)))
                   (cond ((minusp n) (return nil))
                         ((> n capacity) (setf capacity n))
                         (t (let ((config (sb-alien:slot info 'config)))
                              (macrolet ((value (key) `(sb-alien:slot config ',key))
                                         (label (key) `(sb-alien:cast (sb-alien:slot info ',key) sb-alien:c-string)))
                                (return
                                  (list :id (value id) :x (value x) :y (value y)
                                        :width (value width) :height (value height)
                                        :refresh-mhz (value refresh-mhz) :scale (value scale)
                                        :transform (value transform) :enabled (plusp (value enabled))
                                        :name (label name) :make (label make) :model (label model) :serial (label serial)
                                        :modes (loop for i below n for m = (sb-alien:deref modes i)
                                                     collect (list (sb-alien:slot m 'width) (sb-alien:slot m 'height)
                                                                   (sb-alien:slot m 'refresh-mhz)
                                                                   (plusp (sb-alien:slot m 'preferred)))))))))))
               (sb-alien:free-alien modes)))))

(defmethod backend-probe-outputs ((backend c-hal-backend))
  (loop for i below 16 for head = (probe-head backend i) when head collect head))

(defmethod backend-apply-output-config ((backend c-hal-backend) configs)
  (let* ((n (length configs)) (heads (sb-alien:make-alien output-config (max 1 n))))
    (unwind-protect
         (progn
           (loop for spec in configs for i from 0 for h = (sb-alien:deref heads i)
                 do (macrolet ((assign (&rest names)
                                 `(setf ,@(loop for name in names append
                                                `((sb-alien:slot h ',name) (getf spec ,(intern (string name) :keyword)))))))
                      (assign id x y width height refresh-mhz transform))
                    (setf (sb-alien:slot h 'scale) (float (getf spec :scale) 1f0)
                          (sb-alien:slot h 'enabled) (if (getf spec :enabled) 1 0)))
           (zerop (%apply-output-config (c-hal-backend-ctx backend) heads n)))
      (sb-alien:free-alien heads))))

(defmethod backend-set-output-power ((backend c-hal-backend) output-id on-p)
  (if (sb-sys:find-foreign-symbol-address "hal_set_output_power")
      (zerop (%set-output-power (c-hal-backend-ctx backend)
                                (or output-id +hal-handle-null+)
                                (if on-p 1 0)))
      nil))

(defmethod backend-get-output-power ((backend c-hal-backend) output-id)
  (if (sb-sys:find-foreign-symbol-address "hal_get_output_power")
      (let ((rc (%get-output-power (c-hal-backend-ctx backend)
                                   (or output-id +hal-handle-null+))))
        (cond ((= rc 1) t)
              ((= rc 0) nil)
              (t :unsupported)))
      :unsupported))
