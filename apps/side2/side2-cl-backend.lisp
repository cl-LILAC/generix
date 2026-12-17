(in-package #:generix.side2)

;;; Phase 2.3 opt-in cl-side2 transport adapter & thin versioned C ABI grid/painter adapter.
;;;
;;; - Retains the existing :SHIM backend as default/fallback without modifying side2_shim.cpp.
;;; - Selects :CL-SIDE2 via *SIDE2-BACKEND*, GENERIX_SIDE2_BACKEND=cl-side2, or
;;;   (side2-connect :backend :cl-side2 ...).
;;; - Loads build/libgenerix_side2_grid.so (versioned C ABI v1, zero dependency on side2_shim.cpp)
;;;   for direct "S2F2" binary frame ingestion and per-view damage painting at 0 B steady-state alloc.
;;; - Projects cl-side2:side2-fleet state (spaces, tabs, panes, sessions, lifecycle events, prompts,
;;;   and daemon-side TranscriptStream monotonic rev upserts) into Generix's interned CLOS model.

(export '(;; Backend selection
          *side2-backend*
          side2-active-backend
          side2-cl-backend-available-p
          side2-cl-endpoint
          side2-cl-endpoint-p
          cl-endpoint-client
          cl-endpoint-transport
          cl-endpoint-peer-id
          cl-endpoint-binary-frames-p
          side2-cl-terminal-p
          side2-terminal-lifecycle
          ;; Thin versioned C ABI grid/painter adapter (libgenerix_side2_grid.so)
          +side2-grid-cabi-expected-version+
          load-side2-grid-library
          side2-grid-cabi-available-p
          side2-grid-cabi-version
          side2-grid-create
          side2-grid-destroy
          side2-grid-apply-s2f2
          side2-grid-paint
          side2-grid-release-view
          side2-grid-dirty-count
          side2-grid-dims
          side2-grid-generation
          side2-grid-session-id
          side2-grid-info
          side2-grid-read-text
          side2-grid-read-cell
          side2-grid-set-state
          side2-grid-scroll
          side2-release-terminal-view
          ;; Daemon-side TranscriptStream bridge
          side2-transcript-stream-available-p
          side2-transcript-subscribe
          side2-transcript-unsubscribe
          side2-terminal-transcript-entries
          side2-register-transcript-stream-listener
          side2-unregister-transcript-stream-listener
          ;; Dual-run read-only parity snapshot helper
          side2-daemon-parity-snapshot))

;;; ---------------------------------------------------------------------------
;;; 1. Backend Selection & Thin Versioned C ABI Grid/Painter FFI
;;; ---------------------------------------------------------------------------

(defconstant +side2-grid-cabi-expected-version+ 1
  "Expected C ABI version exported by libgenerix_side2_grid.so.")

(defvar *side2-backend*
  (let ((env (sb-posix:getenv "GENERIX_SIDE2_BACKEND")))
    (if (and env (or (string-equal env "cl-side2") (string-equal env "cl_side2")))
        :cl-side2
        :shim))
  "Active Side2 transport backend: :SHIM (default legacy C++ shim) or :CL-SIDE2
(pure-CL cl-side2 WebSocket transport + thin C ABI grid/painter adapter).
Initialized from GENERIX_SIDE2_BACKEND when set to \"cl-side2\".")

(defun side2-active-backend ()
  "Return the active Side2 transport backend keyword (:SHIM or :CL-SIDE2)."
  (if (eq *side2-backend* :cl-side2) :cl-side2 :shim))

(defvar *grid-library-loaded* nil
  "True once libgenerix_side2_grid.so has been loaded and ABI-verified.")
(defvar *grid-library-problem* "side2 grid C ABI library not loaded"
  "Human-readable reason why libgenerix_side2_grid.so is unavailable.")
(defvar *grid-library-lock* (sb-thread:make-mutex :name "Side2 grid C ABI library"))

(sb-alien:define-alien-routine ("side2_grid_cabi_version" %grid-cabi-version) sb-alien:unsigned-int)
(sb-alien:define-alien-routine ("side2_grid_serial_ptr" %grid-serial-ptr) sb-sys:system-area-pointer)
(sb-alien:define-alien-routine ("side2_grid_create" %grid-create) sb-sys:system-area-pointer
  (cols sb-alien:unsigned-short) (rows sb-alien:unsigned-short))
(sb-alien:define-alien-routine ("side2_grid_destroy" %grid-destroy) sb-alien:void
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("side2_grid_apply_s2f2" %grid-apply-s2f2) sb-alien:int
  (handle (sb-alien:unsigned 64)) (buf (sb-alien:unsigned 64)) (len sb-alien:size-t))
(sb-alien:define-alien-routine ("side2_grid_paint" %grid-paint) sb-alien:int
  (handle (sb-alien:unsigned 64)) (view-id sb-alien:unsigned-int)
  (bgra (sb-alien:unsigned 64)) (canvas-w sb-alien:int) (canvas-h sb-alien:int)
  (view (sb-alien:unsigned 64)) (full sb-alien:int) (out-rect (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("side2_grid_release_view" %grid-release-view) sb-alien:int
  (handle (sb-alien:unsigned 64)) (view-id sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("side2_grid_dirty_count" %grid-dirty-count) sb-alien:int
  (handle (sb-alien:unsigned 64)) (view-id sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("side2_grid_dims" %grid-dims) sb-alien:int
  (handle (sb-alien:unsigned 64))
  (out-cols sb-sys:system-area-pointer) (out-rows sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("side2_grid_generation" %grid-generation) (sb-alien:unsigned 64)
  (handle (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("side2_grid_session_id" %grid-session-id) (sb-alien:unsigned 64)
  (handle (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("side2_grid_info" %grid-info) sb-alien:int
  (handle (sb-alien:unsigned 64)) (out (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("side2_grid_read_text" %grid-read-text) sb-alien:int
  (handle (sb-alien:unsigned 64)) (row sb-alien:unsigned-int)
  (out (sb-alien:unsigned 64)) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("side2_grid_read_cell" %grid-read-cell) sb-alien:int
  (handle (sb-alien:unsigned 64)) (row sb-alien:unsigned-int) (col sb-alien:unsigned-int)
  (out4 (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("side2_grid_set_state" %grid-set-state) sb-alien:int
  (handle (sb-alien:unsigned 64)) (state sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("side2_grid_scroll" %grid-scroll) (sb-alien:signed 64)
  (handle (sb-alien:unsigned 64)) (mode sb-alien:int) (amount (sb-alien:signed 64)))

;; Raw POSIX poll(2) binding using a preallocated 8-byte struct pollfd scratch (0 B idle check).
(sb-alien:define-alien-routine ("poll" %unix-poll) sb-alien:int
  (fds (sb-alien:unsigned 64)) (nfds sb-alien:unsigned-long) (timeout-ms sb-alien:int))

(defvar *pollfd-scratch* nil
  "Preallocated 8-byte struct pollfd off-heap buffer for 0 B idle readiness checks.")
(declaim (type (unsigned-byte 64) *pollfd-scratch-addr*))
(defvar *pollfd-scratch-addr* 0
  "Integer address of *POLLFD-SCRATCH* for zero-allocation alien calls.")

(defun %ensure-pollfd-scratch ()
  (unless *pollfd-scratch*
    (let ((sap (sb-alien:alien-sap (sb-alien:make-alien (sb-alien:unsigned 8) 8))))
      (setf *pollfd-scratch* sap
            *pollfd-scratch-addr* (sb-sys:sap-int sap))))
  *pollfd-scratch*)

(declaim (inline %fd-readable-now-p))
(defun %fd-readable-now-p (fd)
  "Non-blocking 0-timeout poll(2) check for FD readability/hangup. Allocates 0 bytes."
  (declare (type fixnum fd))
  (let ((sap *pollfd-scratch*))
    (when (null sap)
      (setf sap (%ensure-pollfd-scratch)))
    (setf (sb-sys:signed-sap-ref-32 sap 0) fd
          (sb-sys:sap-ref-16 sap 4) #x0019 ; POLLIN | POLLERR | POLLHUP
          (sb-sys:sap-ref-16 sap 6) 0)
    (> (%unix-poll *pollfd-scratch-addr* 1 0) 0)))

(defun %grid-library-candidates ()
  (remove nil
          (list (sb-posix:getenv "GENERIX_SIDE2_GRID_LIBRARY")
                "build/libgenerix_side2_grid.so"
                (ignore-errors
                  (namestring (asdf:system-relative-pathname :generix "build/libgenerix_side2_grid.so"))))))

(defun load-side2-grid-library (&optional path)
  "Load the standalone thin C ABI grid/painter adapter (libgenerix_side2_grid.so) once.
Returns T when loaded and ABI version matches +SIDE2-GRID-CABI-EXPECTED-VERSION+."
  (sb-thread:with-mutex (*grid-library-lock*)
    (or *grid-library-loaded*
        (dolist (candidate (if path (list path) (%grid-library-candidates))
                           (progn (setf *grid-library-problem*
                                        "libgenerix_side2_grid.so is not built (run make side2-grid)")
                                  nil))
          (let ((file (probe-file candidate)))
            (when file
              (return
                (handler-case
                    (progn
                      (sb-alien:load-shared-object (namestring file) :dont-save t)
                      (let ((ver (%grid-cabi-version)))
                        (unless (= ver +side2-grid-cabi-expected-version+)
                          (error "side2 grid C ABI version ~D, expected ~D"
                                 ver +side2-grid-cabi-expected-version+))
                        (setf *grid-serial-sap* (%grid-serial-ptr)
                              *grid-library-problem* nil
                              *grid-library-loaded* t)))
                  (error (c)
                    (setf *grid-library-problem* (format nil "~A" c))
                    nil)))))))))

(defun side2-grid-cabi-available-p ()
  "True when libgenerix_side2_grid.so is loaded and ready for direct S2F2 ingestion and painting."
  (and (load-side2-grid-library) t))

(defun side2-grid-cabi-version ()
  "Return the C ABI version reported by libgenerix_side2_grid.so, or 0 if unavailable."
  (if (load-side2-grid-library) (%grid-cabi-version) 0))

(defun side2-cl-backend-available-p ()
  "True when the optional pure-CL cl-side2 library is loaded in this image."
  #+generix-cl-side2 t
  #-generix-cl-side2 nil)

;;; Wrapper struct storing both SAP and unboxed integer address so steady-state
;;; FFI calls allocate 0 bytes.
(defstruct (native-grid-ref (:constructor %make-native-grid-ref))
  (sap (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
  (addr 0 :type (unsigned-byte 64)))

(declaim (inline %grid-addr))
(defun %grid-addr (handle)
  (cond ((typep handle 'native-grid-ref) (native-grid-ref-addr handle))
        ((integerp handle) handle)
        ((sb-sys:system-area-pointer-p handle) (sb-sys:sap-int handle))
        (t 0)))

(defun side2-grid-create (cols rows)
  "Create a native C ABI terminal grid handle preallocated for COLS x ROWS cells, or NIL."
  (when (load-side2-grid-library)
    (let* ((sap (%grid-create cols rows))
           (addr (sb-sys:sap-int sap)))
      (when (plusp addr)
        (%make-native-grid-ref :sap sap :addr addr)))))

(defun side2-grid-destroy (handle)
  "Destroy a native C ABI terminal grid handle created by SIDE2-GRID-CREATE."
  (when (and handle *grid-library-loaded*)
    (let ((addr (%grid-addr handle)))
      (when (plusp addr)
        (%grid-destroy (if (typep handle 'native-grid-ref)
                           (native-grid-ref-sap handle)
                           (sb-sys:int-sap addr)))
        (when (typep handle 'native-grid-ref)
          (setf (native-grid-ref-addr handle) 0
                (native-grid-ref-sap handle) (sb-sys:int-sap 0))))))
  nil)

(declaim (inline side2-grid-apply-s2f2))
(defun side2-grid-apply-s2f2 (handle octets &optional (length (length octets)))
  "Validate and apply an S2F2 binary frame OCTETS directly into native grid HANDLE.
Pins OCTETS in place and performs zero Lisp heap allocation in steady state.
Returns 0 on success or a negative error code."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum length))
  (let ((addr (%grid-addr handle)))
    (if (zerop addr)
        -1
        (sb-sys:with-pinned-objects (octets)
          (%grid-apply-s2f2 addr (sb-sys:sap-int (sb-sys:vector-sap octets)) length)))))

(declaim (inline side2-grid-paint))
(defun side2-grid-paint (handle view-id pixels width height view full rectangle)
  "Paint native grid HANDLE for VIEW-ID into premultiplied BGRA canvas at PIXELS.
PIXELS, VIEW, and RECTANGLE are integer addresses (0 B allocation per frame).
Each VIEW-ID maintains independent dirty-row damage tracking."
  (let ((addr (%grid-addr handle)))
    (if (zerop addr)
        -1
        (%grid-paint addr view-id pixels width height view (if full 1 0) rectangle))))

(defun side2-grid-release-view (handle view-id)
  "Release per-view damage tracking state for VIEW-ID on native grid HANDLE."
  (let ((addr (%grid-addr handle)))
    (if (zerop addr) -1 (%grid-release-view addr view-id))))

(defun side2-grid-dirty-count (handle &optional (view-id 0))
  "Return the number of dirty rows currently pending for VIEW-ID on native grid HANDLE."
  (let ((addr (%grid-addr handle)))
    (if (zerop addr) -1 (%grid-dirty-count addr view-id))))

(defun side2-grid-dims (handle)
  "Return (VALUES cols rows) for native grid HANDLE, or (VALUES 0 0)."
  (let ((addr (%grid-addr handle))
        (sap (%terminal-scratch)))
    (if (and (plusp addr)
             (zerop (%grid-dims addr sap (sb-sys:sap+ sap 4))))
        (values (sb-sys:sap-ref-32 sap 0) (sb-sys:sap-ref-32 sap 4))
        (values 0 0))))

(defun side2-grid-generation (handle)
  "Return the latest applied frame generation of native grid HANDLE."
  (let ((addr (%grid-addr handle)))
    (if (zerop addr) 0 (%grid-generation addr))))

(defun side2-grid-session-id (handle)
  "Return the session id recorded in native grid HANDLE."
  (let ((addr (%grid-addr handle)))
    (if (zerop addr) 0 (%grid-session-id addr))))

(defun side2-grid-info (handle)
  "Return native grid HANDLE's gx_term_info plist (matching SIDE2-TERMINAL-INFO)."
  (let ((addr (%grid-addr handle))
        (sap (%terminal-scratch)))
    (when (and (plusp addr) (zerop (%grid-info addr (sb-sys:sap-int sap))))
      (flet ((u32 (offset) (sb-sys:sap-ref-32 sap offset))
             (u64 (offset) (sb-sys:sap-ref-64 sap offset)))
        (list :state (svref *terminal-states* (min 4 (u32 0)))
              :columns (u32 4) :rows (u32 8)
              :cursor (list (u32 12) (u32 16) (plusp (u32 20)) (u32 24))
              :dirty-rows (u32 32) :history-known (plusp (u32 36))
              :history-waiting (plusp (u32 40))
              :generation (u64 48) :history (u64 56) :offset (u64 64)
              :frames (u64 72) :full-frames (u64 80) :rows-updated (u64 88)
              :input-errors (u64 96) :history-reads (u64 104))))))

(defun side2-grid-read-text (handle row)
  "Read UTF-8 text of view row ROW from native grid HANDLE (trailing blanks stripped), or NIL."
  (let ((addr (%grid-addr handle))
        (sap (%terminal-scratch)))
    (when (plusp addr)
      (let ((len (%grid-read-text addr row (sb-sys:sap-int sap) +terminal-scratch-size+)))
        (and (>= len 0) (%scratch-string len))))))

(defun side2-grid-read-cell (handle row col)
  "Read cell (ROW, COL) from native grid HANDLE as (VALUES cp fg bg attrs), matching SIDE2-TERMINAL-CELL."
  (let ((addr (%grid-addr handle))
        (sap (%terminal-scratch)))
    (when (and (plusp addr) (zerop (%grid-read-cell addr row col (sb-sys:sap-int sap))))
      (flet ((color (word)
               (cons (svref #(:default :palette :rgb) (min 2 (ash word -24)))
                     (logand word #xffffff))))
        (let ((flags (sb-sys:sap-ref-32 sap 12)))
          (values (sb-sys:sap-ref-32 sap 0)
                  (color (sb-sys:sap-ref-32 sap 4))
                  (color (sb-sys:sap-ref-32 sap 8))
                  (append (loop for (bit name) in '((0 :bold) (1 :italic) (2 :inverse)
                                                    (3 :strike) (4 :faint))
                                when (logbitp bit flags) collect name)
                          (let ((underline (ldb (byte 3 5) flags)))
                            (and (plusp underline)
                                 (list (svref #(:underline :underline :double-underline
                                                :curly-underline :dotted-underline
                                                :dashed-underline :underline :underline)
                                              underline))))
                          (and (= 1 (ldb (byte 2 8) flags)) '(:wide)))))))))

(defun side2-grid-set-state (handle state)
  "Set native grid HANDLE's state (:ATTACHING, :LIVE, :MISSING, or :STALE)."
  (let ((addr (%grid-addr handle))
        (code (ecase state (:attaching 1) (:live 2) (:missing 3) (:stale 4))))
    (if (zerop addr) -1 (%grid-set-state addr code))))

(defun side2-grid-scroll (handle how &optional (amount 1))
  "Scroll native grid HANDLE's scrollback viewport (:LINES, :TAIL, :PAGES, or :TOP)."
  (let ((addr (%grid-addr handle)))
    (when (plusp addr)
      (let ((off (%grid-scroll addr (ecase how (:lines 0) (:tail 1) (:pages 2) (:top 3)) amount)))
        (and (>= off 0) off)))))

;;; ---------------------------------------------------------------------------
;;; 2. SIDE2-CL-ENDPOINT Class & TranscriptStream Listener Registry
;;; ---------------------------------------------------------------------------

(defclass side2-cl-endpoint (side2-endpoint)
  ((cl-client       :initarg :cl-client       :initform nil :accessor cl-endpoint-client)
   (cl-transport    :initarg :cl-transport    :initform nil :accessor cl-endpoint-transport)
   (peer-id         :initarg :peer-id         :initform ""  :accessor cl-endpoint-peer-id)
   (binary-frames-p :initarg :binary-frames-p :initform t   :accessor cl-endpoint-binary-frames-p)
   (grids           :initform (make-hash-table :test #'eql) :reader cl-endpoint-grids)
   (transcript-subs :initform (make-hash-table :test #'eql) :reader cl-endpoint-transcript-subs)
   (next-deadline   :initform nil :accessor cl-endpoint-next-deadline))
  (:documentation "Side2 endpoint driven by pure-CL cl-side2 transport + thin C ABI grid/painter adapter."))

(setf (documentation 'cl-endpoint-client 'function)
      "Underlying cl-side2:side2-client instance owned by a SIDE2-CL-ENDPOINT."
      (documentation 'cl-endpoint-transport 'function)
      "Underlying cl-side2 transport (ws-unix-transport or mock-transport) for a SIDE2-CL-ENDPOINT."
      (documentation 'cl-endpoint-peer-id 'function)
      "Primary peer identifier reported by the cl-side2 welcome snapshot for this endpoint."
      (documentation 'cl-endpoint-binary-frames-p 'function)
      "True when this endpoint requests binary S2F2 terminal frames from side2d."
      (documentation 'side2-terminal-lifecycle 'function)
      "Current side2.v2 lifecycle state of a SIDE2-TERMINAL (:ACTIVE, :EXITED, :DETACHED, or :REMOVED).")

(defvar *transcript-stream-listeners* nil
  "Registered (KEY . FN) listeners invoked as (FN ENDPOINT EVENT) on side2.v2 transcript.entries updates.")

(defun side2-register-transcript-stream-listener (key fn)
  "Register FN of (ENDPOINT EVENT) under KEY for daemon-side TranscriptStream updates."
  (setf *transcript-stream-listeners*
        (cons (cons key fn) (remove key *transcript-stream-listeners* :key #'car :test #'eq)))
  key)

(defun side2-unregister-transcript-stream-listener (key)
  "Unregister any TranscriptStream listener stored under KEY."
  (setf *transcript-stream-listeners*
        (remove key *transcript-stream-listeners* :key #'car :test #'eq))
  nil)

(defun %dispatch-transcript-stream (endpoint event)
  (dolist (entry *transcript-stream-listeners*)
    (handler-case (funcall (cdr entry) endpoint event)
      (error (c) (format *error-output* "~&[generix.side2] transcript-stream listener: ~A~%" c)))))

(declaim (inline side2-cl-endpoint-p side2-cl-terminal-p))
(defun side2-cl-endpoint-p (obj)
  "True when OBJ is a SIDE2-CL-ENDPOINT (0 B check)."
  (typep obj 'side2-cl-endpoint))

(defun side2-cl-terminal-p (terminal)
  "True when TERMINAL belongs to a SIDE2-CL-ENDPOINT (0 B check)."
  (and (typep terminal 'side2-terminal)
       (let* ((daemon (side2-object-daemon terminal))
              (ep (and daemon (side2-daemon-endpoint daemon))))
         (typep ep 'side2-cl-endpoint))))

(declaim (inline %cl-terminal-grid))
(defun %cl-terminal-grid (terminal)
  "Return the NATIVE-GRID-REF for attached cl-side2 TERMINAL, or NIL (0 B)."
  (when (and (typep terminal 'side2-terminal) (side2-terminal-attached-p terminal))
    (let* ((daemon (side2-object-daemon terminal))
           (ep (and daemon (side2-daemon-endpoint daemon))))
      (when (typep ep 'side2-cl-endpoint)
        (gethash (side2-object-id terminal) (cl-endpoint-grids ep))))))

(defun side2-release-terminal-view (terminal view-id)
  "Release per-view damage slot VIEW-ID for TERMINAL when backed by the C ABI grid adapter."
  (let ((grid (%cl-terminal-grid terminal)))
    (when grid
      (side2-grid-release-view grid view-id))))

(defun %cl-terminal-geometry (terminal)
  "Zero-allocation geometry query for a cl-side2 terminal (matching SIDE2-TERMINAL-GEOMETRY)."
  (let ((grid (%cl-terminal-grid terminal))
        (sap (%terminal-scratch)))
    (if (and grid (zerop (%grid-info (native-grid-ref-addr grid) (sb-sys:sap-int sap))))
        (values (sb-sys:sap-ref-32 sap 4) (sb-sys:sap-ref-32 sap 8) (sb-sys:sap-ref-32 sap 0)
                (ldb (byte 48 0) (sb-sys:sap-ref-64 sap 64))
                (ldb (byte 48 0) (sb-sys:sap-ref-64 sap 56)))
        (values 0 0 0 0 0))))

(defun %cl-terminal-frames (terminal)
  "Zero-allocation applied frame count for a cl-side2 terminal."
  (let ((grid (%cl-terminal-grid terminal))
        (sap (%terminal-scratch)))
    (if (and grid (zerop (%grid-info (native-grid-ref-addr grid) (sb-sys:sap-int sap))))
        (ldb (byte 48 0) (sb-sys:sap-ref-64 sap 72))
        0)))

(defun %cl-paint-terminal (terminal pixels width height view full rectangle view-id)
  "Zero-allocation HiDPI-aware paint path for a cl-side2 terminal using side2_grid_paint."
  (let ((grid (%cl-terminal-grid terminal)))
    (unless grid
      (return-from %cl-paint-terminal -1))
    (let ((meta (generix.canvas::%lookup-hidpi-meta-by-sap pixels)))
      (if (and meta
               (= width (generix.canvas::chm-logical-w meta))
               (= height (generix.canvas::chm-logical-h meta)))
          (let* ((sfp (generix.canvas::chm-scale-fp meta))
                 (pw (generix.canvas::chm-pixel-width meta))
                 (ph (generix.canvas::chm-pixel-height meta))
                 (src (sb-sys:int-sap view))
                 (dst (%side2-hidpi-view-sap)))
            (dotimes (i 20)
              (let ((off (* i 8)))
                (setf (sb-sys:sap-ref-64 dst off) (sb-sys:sap-ref-64 src off))))
            (setf (sb-sys:sap-ref-64 dst 0)
                  (generix.canvas::%scale-font-sap-int (sb-sys:sap-ref-64 src 0) sfp)
                  (sb-sys:sap-ref-64 dst 8)
                  (generix.canvas::%scale-font-sap-int (sb-sys:sap-ref-64 src 8) sfp))
            (loop for off from 24 to 72 by 4 do
              (let* ((v (sb-sys:signed-sap-ref-32 src off))
                     (sv (generix.canvas:canvas-scale-px v sfp)))
                (setf (sb-sys:signed-sap-ref-32 dst off)
                      (if (>= off 64) (max 1 sv) sv))))
            (let ((painted (side2-grid-paint grid view-id pixels pw ph
                                             (sb-sys:sap-int dst) full rectangle)))
              (when (and (plusp painted) (not full) (not (zerop rectangle)))
                (let* ((rsap (sb-sys:int-sap rectangle))
                       (rx (sb-sys:signed-sap-ref-32 rsap 0))
                       (ry (sb-sys:signed-sap-ref-32 rsap 4))
                       (rw (sb-sys:signed-sap-ref-32 rsap 8))
                       (rh (sb-sys:signed-sap-ref-32 rsap 12))
                       (lx0 (max 0 (floor (* rx generix.canvas:+canvas-scale-fp-one+) sfp)))
                       (ly0 (max 0 (floor (* ry generix.canvas:+canvas-scale-fp-one+) sfp)))
                       (lx1 (min width (ceiling (* (+ rx rw) generix.canvas:+canvas-scale-fp-one+) sfp)))
                       (ly1 (min height (ceiling (* (+ ry rh) generix.canvas:+canvas-scale-fp-one+) sfp))))
                  (setf (sb-sys:signed-sap-ref-32 rsap 0) lx0
                        (sb-sys:signed-sap-ref-32 rsap 4) ly0
                        (sb-sys:signed-sap-ref-32 rsap 8) (max 0 (- lx1 lx0))
                        (sb-sys:signed-sap-ref-32 rsap 12) (max 0 (- ly1 ly0)))))
              painted))
          (side2-grid-paint grid view-id pixels width height view full rectangle)))))

;;; ---------------------------------------------------------------------------
;;; 3. cl-side2 -> Generix CLOS Model Projection
;;; ---------------------------------------------------------------------------

#+generix-cl-side2
(progn

(defun %cl-agent-state-keyword (state-str alive-p)
  (cond
    ((not alive-p) :exited)
    ((not (stringp state-str)) :unknown)
    ((string-equal state-str "working") :working)
    ((string-equal state-str "running") :working)
    ((string-equal state-str "blocked") :blocked)
    ((string-equal state-str "waiting") :blocked)
    ((string-equal state-str "idle") :idle)
    ((string-equal state-str "exited") :exited)
    (t :unknown)))

(defun %cl-pane-kind-keyword (kind-str)
  (cond
    ((not (stringp kind-str)) :terminal)
    ((string-equal kind-str "terminal") :terminal)
    ((string-equal kind-str "editor") :editor)
    (t :custom)))

(defun %cl-ensure-daemon (endpoint fleet)
  (let* ((peer (cl-side2:fleet-default-peer-id fleet))
         (host (and (plusp (length peer)) (cl-side2:fleet-find-host fleet peer)))
         (raw-id (and host (cl-side2:host-daemon-id host)))
         (id (if (and (integerp raw-id) (plusp raw-id))
                 raw-id
                 (max 1 (sxhash (or peer (endpoint-socket-path endpoint))))))
         (existing (endpoint-daemon endpoint))
         (daemon (or (and existing (= (side2-daemon-id existing) id) existing)
                     (gethash id *daemons*)
                     (setf (gethash id *daemons*)
                           (make-instance 'side2-daemon :id id :endpoint endpoint)))))
    (setf (cl-endpoint-peer-id endpoint) (or peer "")
          (side2-daemon-endpoint daemon) endpoint
          (side2-daemon-version daemon)
          (if (eq (cl-side2:client-protocol (cl-endpoint-client endpoint)) :v2) 8 7)
          (endpoint-daemon endpoint) daemon)
    daemon))

(defun %cl-project-session (daemon s &key lifecycle-override)
  "Project one cl-side2:side2-session into interned SIDE2-TERMINAL and SIDE2-AGENT."
  (let* ((sid (cl-side2:session-id s))
         (lifecycle (or lifecycle-override (cl-side2:session-lifecycle s)))
         (removed-p (eq lifecycle :removed)))
    (if removed-p
        (let ((term (%lookup daemon 'side2-terminal sid))
              (agent (%lookup daemon 'side2-agent sid))
              (ep (side2-daemon-endpoint daemon)))
          (when term
            (setf (side2-terminal-alive-p term) nil
                  (side2-terminal-lifecycle term) :removed
                  (side2-terminal-attached-p term) nil
                  (side2-daemon-terminals daemon)
                  (remove term (side2-daemon-terminals daemon)))
            (remhash (cons 'side2-terminal sid) (%daemon-tables daemon)))
          (when agent
            (setf (side2-agent-state agent) :exited
                  (side2-daemon-agents daemon)
                  (remove agent (side2-daemon-agents daemon)))
            (remhash (cons 'side2-agent sid) (%daemon-tables daemon)))
          (when (typep ep 'side2-cl-endpoint)
            (let ((grid (gethash sid (cl-endpoint-grids ep))))
              (when grid
                (side2-grid-destroy grid)
                (remhash sid (cl-endpoint-grids ep)))))
          nil)
        (let* ((term (%ensure-terminal daemon sid))
               (was-unread (side2-terminal-unread-p term))
               (was-attention (side2-terminal-attention-p term))
               (now-unread (and (cl-side2:session-unread s) t))
               (now-attention (and (cl-side2:session-attention s) t))
               (alive-p (and (cl-side2:session-alive s) (not (eq lifecycle :exited)) t)))
          (setf (side2-terminal-cols term) (cl-side2:session-cols s)
                (side2-terminal-rows term) (cl-side2:session-rows s)
                (side2-terminal-alive-p term) alive-p
                (side2-terminal-exit-status term) (cl-side2:session-exit-status s)
                (side2-terminal-attention-p term) now-attention
                (side2-terminal-unread-p term) now-unread
                (side2-terminal-lifecycle term) lifecycle)
          (when (and *side2-terminal-unread-cleared-hook*
                     (or (and was-unread (not now-unread))
                         (and was-attention (not now-attention) (not now-unread))))
            (ignore-errors (funcall *side2-terminal-unread-cleared-hook* term)))
          ;; Project agent status onto interned SIDE2-AGENT only for actual agents
          ;; (plain shells with harness="shell" and unknown state stay shell-only, matching :shim).
          (let* ((harness (or (cl-side2:session-harness s) ""))
                 (detail (or (cl-side2:session-detail s) ""))
                 (new-state (%cl-agent-state-keyword (cl-side2:session-state s) alive-p))
                 (plain-shell-p (and (or (zerop (length harness))
                                         (string-equal harness "shell"))
                                     (zerop (length detail))
                                     (eq new-state :unknown)))
                 (existing-agent (%lookup daemon 'side2-agent sid)))
            (when (or existing-agent (not plain-shell-p))
              (multiple-value-bind (agent new-p) (%intern daemon 'side2-agent sid)
                (let ((prev-state (side2-agent-state agent)))
                  (setf (side2-agent-state agent) new-state
                        (side2-agent-harness agent) (if (string-equal harness "shell") "" harness)
                        (side2-agent-detail agent) detail
                        (side2-agent-source agent) "cl-side2")
                  (when new-p
                    (setf (side2-daemon-agents daemon)
                          (append (side2-daemon-agents daemon) (list agent))))
                  (when (and (eq new-state :blocked) (not (eq prev-state :blocked)))
                    (%signal :agent-blocked agent))
                  (unless (eq new-state prev-state)
                    (%fire :on-agent-state-change agent prev-state))))))
          term))))

(defun %cl-wire-id (client id)
  (if (eq (cl-side2:client-protocol client) :v2)
      (format nil "~D" id)
      id))

(defun %cl-tab-shell-list (ctab)
  "Return CTAB's ordered shell/pane list, supporting both CL-SIDE2:TAB-SHELLS and CL-SIDE2:TAB-PANES."
  (let* ((pkg (find-package "CL-SIDE2"))
         (shells-fn (and pkg (find-symbol "TAB-SHELLS" pkg))))
    (if (and shells-fn (fboundp shells-fn))
        (or (funcall shells-fn ctab) (cl-side2:tab-panes ctab))
        (cl-side2:tab-panes ctab))))

(defun %cl-tab-active-index (ctab cpane-list)
  "Resolve active shell index (0-based) for CTAB from tab-active-shell-index / tab-active-session-id / tab-active-leaf when available."
  (let* ((pkg (find-package "CL-SIDE2"))
         (active-shell-idx-fn (and pkg (find-symbol "TAB-ACTIVE-SHELL-INDEX" pkg)))
         (active-sid-fn (and pkg (find-symbol "TAB-ACTIVE-SESSION-ID" pkg)))
         (active-leaf-fn (and pkg (find-symbol "TAB-ACTIVE-LEAF" pkg)))
         (pane-active-fn (and pkg (find-symbol "PANE-ACTIVE-P" pkg)))
         (count (length cpane-list)))
    (cond
      ((zerop count) 0)
      ((and active-shell-idx-fn (fboundp active-shell-idx-fn)
            (let ((ai (funcall active-shell-idx-fn ctab)))
              (and (integerp ai) (<= 0 ai (1- count)))))
       (funcall active-shell-idx-fn ctab))
      ((and active-sid-fn (fboundp active-sid-fn))
       (let* ((asid (funcall active-sid-fn ctab))
              (pos (and (integerp asid) (plusp asid)
                        (position asid cpane-list :key #'cl-side2:pane-session-id :test #'eql))))
         (or pos 0)))
      ((and active-leaf-fn (fboundp active-leaf-fn))
       (let ((al (funcall active-leaf-fn ctab)))
         (if (and (integerp al) (<= 0 al (1- count))) al 0)))
      ((and pane-active-fn (fboundp pane-active-fn))
       (or (position-if (lambda (p) (funcall pane-active-fn p)) cpane-list) 0))
      (t 0))))

(defun %cl-project-workspace (daemon fleet)
  "Project cl-side2 spaces, tabs, and flat shells/panes into DAEMON while preserving object identity."
  (let* ((previous-id (side2-daemon-active-space-id daemon))
         (previous (side2-find-space daemon previous-id))
         (tabs nil) (panes nil) (spaces nil) (renamed nil))
    (dolist (ctab (cl-side2:fleet-list-tabs fleet))
      (let* ((tid (cl-side2:tab-id ctab))
             (tab (%intern daemon 'side2-tab tid))
             (cpane-list (%cl-tab-shell-list ctab))
             (count (length cpane-list))
             (active-idx (%cl-tab-active-index ctab cpane-list))
             (nodes (make-array count :initial-element nil))
             (tab-panes nil))
        (setf (side2-tab-title tab) (or (cl-side2:tab-title ctab) "")
              (side2-tab-pinned-p tab) (and (cl-side2:tab-pinned ctab) t)
              (side2-tab-labels tab) (cl-side2:tab-labels ctab)
              (side2-tab-space tab) nil)
        (loop for cp in cpane-list
              for idx from 0
              do (let* ((pane (%intern daemon 'side2-pane (cons tid idx)))
                        (kind (%cl-pane-kind-keyword (cl-side2:pane-kind cp)))
                        (sid (cl-side2:pane-session-id cp))
                        (term (when (and (eq kind :terminal) (integerp sid) (plusp sid))
                                (%ensure-terminal daemon sid)))
                        (new-name (or (cl-side2:pane-name cp) "")))
                   (setf (side2-pane-tab pane) tab
                         (side2-pane-index pane) idx
                         (%pane-wire-index pane) idx
                         (side2-pane-kind pane) kind
                         (side2-pane-name pane) new-name
                         (side2-pane-harness pane) (or (cl-side2:pane-harness cp) "")
                         (side2-pane-cwd pane) (or (cl-side2:pane-cwd cp) "")
                         (side2-pane-active-p pane) (= idx active-idx)
                         (side2-pane-terminal pane) term
                         (side2-pane-buffer pane)
                         (let ((bid (cl-side2:pane-buffer-id cp)))
                           (when (and (integerp bid) (plusp bid))
                             (%lookup daemon 'side2-buffer bid)))
                         (svref nodes idx) pane)
                   (when term
                     (let ((old-name (%terminal-last-pane-name term)))
                       (unless (string= old-name new-name)
                         (setf (%terminal-last-pane-name term) new-name)
                         (push (list term old-name new-name) renamed))))
                   (push pane tab-panes)
                   (push pane panes)))
        (setf (side2-tab-panes tab) (nreverse tab-panes)
              (side2-tab-nodes tab) nodes
              (side2-tab-active-leaf tab) active-idx
              (side2-tab-tree-p tab) (plusp count))
        (push tab tabs)))
    (dolist (csp (cl-side2:fleet-list-spaces fleet))
      (let* ((spid (cl-side2:space-id csp))
             (space (%intern daemon 'side2-space spid))
             (order (cl-side2:space-tab-order csp))
             (matched-tabs
               (if order
                   (loop for tid in order
                         for tab = (%lookup daemon 'side2-tab tid)
                         when (and tab (member tab tabs))
                           do (setf (side2-tab-space tab) space) and collect tab)
                   (loop for ctab in (cl-side2:fleet-list-tabs fleet :space-id spid)
                         for tab = (%lookup daemon 'side2-tab (cl-side2:tab-id ctab))
                         when (and tab (member tab tabs))
                           do (setf (side2-tab-space tab) space) and collect tab))))
        (setf (side2-space-name space) (or (cl-side2:space-name csp) "")
              (side2-space-cwd space) (or (cl-side2:space-cwd csp) "")
              (side2-space-active-tab-id space) (or (cl-side2:space-active-tab-id csp) 0)
              (side2-space-labels space) (cl-side2:space-labels csp)
              (side2-space-tabs space) matched-tabs)
        (push space spaces)))
    (setf (side2-daemon-spaces daemon) (nreverse spaces)
          (side2-daemon-workspace-rev daemon) (cl-side2:fleet-workspace-rev fleet)
          (side2-daemon-active-space-id daemon) (or (cl-side2:fleet-active-space-id fleet) 0))
    (%retain daemon 'side2-space (side2-daemon-spaces daemon))
    (%retain daemon 'side2-tab tabs)
    (%retain daemon 'side2-pane panes)
    (when (and renamed *side2-pane-name-hook*)
      (dolist (entry (nreverse renamed))
        (handler-case (funcall *side2-pane-name-hook* (first entry) (second entry) (third entry))
          (error (c) (format *error-output* "~&[generix.side2] pane name hook: ~A~%" c)))))
    (let ((space (side2-daemon-active-space daemon)))
      (when (and space (/= (side2-object-id space) previous-id))
        (%fire :on-space-change space previous)
        (when (plusp previous-id) (%space-selected daemon space))))))

(defun %cl-project-questions (daemon fleet)
  "Project cl-side2 questions into DAEMON's SIDE2-PROMPT list."
  (let ((seen nil))
    (dolist (q (cl-side2:fleet-list-questions fleet))
      (let* ((pid (cl-side2:question-prompt-id q))
             (epoch (cl-side2:question-prompt-epoch q))
             (prompt (%lookup daemon 'side2-prompt pid)))
        (unless (and prompt (= (side2-prompt-epoch prompt) epoch))
          (when prompt
            (setf (side2-daemon-prompts daemon) (remove prompt (side2-daemon-prompts daemon)))
            (remhash (cons 'side2-prompt pid) (%daemon-tables daemon)))
          (setf prompt (%intern daemon 'side2-prompt pid :epoch epoch)
                (side2-prompt-session-id prompt) (cl-side2:question-session-id q)
                (side2-prompt-question prompt) (or (cl-side2:question-text q) "")
                (side2-prompt-options prompt) (cl-side2:question-options q)
                (side2-prompt-status prompt) :open
                (side2-daemon-prompts daemon) (append (side2-daemon-prompts daemon) (list prompt)))
          (%signal :prompt-opened prompt)
          (%fire :on-prompt-open prompt (side2-prompt-agent prompt)))
        (push prompt seen)))
    (dolist (prompt (copy-list (side2-daemon-prompts daemon)))
      (unless (member prompt seen)
        (when (side2-prompt-open-p prompt)
          (setf (side2-prompt-status prompt) "resolved")
          (%signal :prompt-resolved prompt)
          (%fire :on-prompt-close prompt "resolved"))
        (remhash (cons 'side2-prompt (side2-object-id prompt)) (%daemon-tables daemon))))
    (setf (side2-daemon-prompts daemon) (nreverse seen))
    (%retain daemon 'side2-prompt seen)))

(defun %cl-project-full-fleet (endpoint)
  "Synchronize all spaces, tabs, panes, sessions, agents, and prompts from cl-side2 into Generix."
  (let* ((client (cl-endpoint-client endpoint))
         (fleet (cl-side2:client-fleet client))
         (daemon (%cl-ensure-daemon endpoint fleet))
         (live-terms nil)
         (live-agents nil))
    (dolist (s (cl-side2:fleet-list-sessions fleet))
      (let ((term (%cl-project-session daemon s)))
        (when term
          (push term live-terms)
          (let ((ag (%lookup daemon 'side2-agent (side2-object-id term))))
            (when ag (push ag live-agents))))))
    (setf (side2-daemon-terminals daemon) (nreverse live-terms)
          (side2-daemon-agents daemon) (nreverse live-agents))
    (%retain daemon 'side2-terminal (side2-daemon-terminals daemon))
    (%retain daemon 'side2-agent (side2-daemon-agents daemon))
    (%cl-project-workspace daemon fleet)
    (%cl-project-questions daemon fleet)
    daemon))

(defun %cl-handle-event (endpoint kind payload)
  "Reducer callback registered on cl-side2:side2-client for ENDPOINT."
  (let* ((client (cl-endpoint-client endpoint))
         (fleet (and client (cl-side2:client-fleet client)))
         (daemon (endpoint-daemon endpoint)))
    (case kind
      (:open
       (let ((prev (endpoint-state endpoint)))
         (setf (endpoint-state endpoint) :connecting
               (endpoint-message endpoint) "")
         (unless (eq prev :connecting)
           (%signal :link endpoint)
           (%fire :on-endpoint-state endpoint prev))))
      (:welcome
       (let ((prev (endpoint-state endpoint)))
         (%cl-project-full-fleet endpoint)
         (setf (endpoint-state endpoint) :connected
               (endpoint-synced-p endpoint) t
               (endpoint-message endpoint) ""
               (endpoint-capabilities endpoint)
               (logior +wire-cap-compact-frames+ +wire-cap-event-replay+
                       +wire-cap-transcript-push+ +wire-cap-terminal-rename+))
         (unless (eq prev :connected)
           (%signal :link endpoint)
           (%fire :on-endpoint-state endpoint prev))))
      (:workspace-updated
       (when (and daemon fleet)
         (%cl-project-workspace daemon fleet)))
      ((:terminal-created :terminal-status :terminal-exited :terminal-detached :terminal-removed)
       (when (and daemon payload)
         (%cl-project-session daemon payload
                              :lifecycle-override
                              (case kind
                                (:terminal-created :active)
                                (:terminal-exited :exited)
                                (:terminal-detached :detached)
                                (:terminal-removed :removed)
                                (otherwise nil)))))
      (:prompt-created
       (when (and daemon fleet)
         (%cl-project-questions daemon fleet)))
      (:prompt-resolved
       (when (and daemon fleet)
         (%cl-project-questions daemon fleet)))
      (:transcript-entries
       (when (and daemon payload)
         (let* ((sid (cl-side2:session-id payload))
                (entries (cl-side2:session-transcript-list payload))
                (ev (list :kind :transcript-stream
                          :session-id sid
                          :epoch (cl-side2:session-transcript-epoch payload)
                          :cursor (cl-side2:session-transcript-cursor payload)
                          :entries entries)))
           (%dispatch-transcript-stream endpoint ev))))
      (:disconnected
       (let ((prev (endpoint-state endpoint)))
         (setf (endpoint-state endpoint) :disconnected
               (endpoint-synced-p endpoint) nil
               (endpoint-message endpoint) (if (stringp payload) payload "disconnected"))
         (maphash (lambda (sid grid)
                    (declare (ignore sid))
                    (side2-grid-set-state grid :stale))
                  (cl-endpoint-grids endpoint))
         (%fail-continuations endpoint (endpoint-message endpoint))
         (unless (eq prev :disconnected)
           (%signal :link endpoint)
           (%fire :on-endpoint-state endpoint prev)))))
    (%touch)))

;;; Direct S2F2 Binary Ingestion (Zero Lisp-Heap Grid Consing!)
(defun %cl-apply-binary-s2f2 (endpoint octets)
  "Route an incoming S2F2 binary WebSocket frame straight into libgenerix_side2_grid.so."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((len (length octets)))
    (when (and (>= len 32)
               (= (aref octets 0) #x53)
               (= (aref octets 1) #x32)
               (= (aref octets 2) #x46)
               (= (aref octets 3) #x32))
      (let* ((sid (logior (aref octets 16)
                          (ash (aref octets 17) 8)
                          (ash (aref octets 18) 16)
                          (ash (aref octets 19) 24)
                          (ash (aref octets 20) 32)
                          (ash (aref octets 21) 40)
                          (ash (aref octets 22) 48)
                          (ash (aref octets 23) 56)))
             (cols (logior (aref octets 6) (ash (aref octets 7) 8)))
             (rows (logior (aref octets 8) (ash (aref octets 9) 8)))
             (grids (cl-endpoint-grids endpoint))
             (grid (gethash sid grids)))
        (unless grid
          (when (side2-grid-cabi-available-p)
            (setf grid (side2-grid-create (max 1 cols) (max 1 rows)))
            (when grid
              (setf (gethash sid grids) grid))))
        (when grid
          (let ((rc (side2-grid-apply-s2f2 grid octets len)))
            (when (zerop rc)
              (let* ((daemon (endpoint-daemon endpoint))
                     (term (and daemon (%lookup daemon 'side2-terminal sid))))
                (when (and term (or (/= (side2-terminal-cols term) cols)
                                    (/= (side2-terminal-rows term) rows)))
                  (setf (side2-terminal-cols term) cols
                        (side2-terminal-rows term) rows)))
              (return-from %cl-apply-binary-s2f2 t)))))))
  nil)

(defun %cl-transport-idle-p (tr now-ms)
  "Return T when TR has no queued inbox events, no readable FD, no pending TX, and no due deadline.
Allocates 0 bytes so idle session-step loops pass the strict 0 B gate."
  (cond
    ((typep tr 'cl-side2:mock-transport)
     (null (cl-side2::mock-inbox tr)))
    ((typep tr 'cl-side2:ws-socket-transport)
     (let ((state (cl-side2::%tr-state tr)))
       (cond
         ((member state '(:disconnected :failed)) t)
         ((cl-side2::%tr-tx-queue tr) nil)
         (t
          (let* ((sock (cl-side2::%tr-socket tr))
                 (fd (and sock (sb-bsd-sockets:socket-file-descriptor sock))))
            (if (and (typep fd 'fixnum) (>= fd 0) (%fd-readable-now-p fd))
                nil
                (let ((deadline (case state
                                  (:handshaking (cl-side2::%tr-handshake-deadline tr))
                                  (:open
                                   (let ((ps (cl-side2::%tr-ping-sent-ms tr)))
                                     (cond
                                       (ps (+ ps (cl-side2::%tr-pong-timeout-ms tr)))
                                       ((and (cl-side2::%tr-ping-interval-ms tr)
                                             (> (cl-side2::%tr-ping-interval-ms tr) 0))
                                        (+ (cl-side2::%tr-last-rx-ms tr)
                                           (cl-side2::%tr-ping-interval-ms tr)))
                                       (t nil))))
                                  (otherwise nil))))
                  (or (null deadline) (< now-ms deadline)))))))))
    (t nil)))

(defun %cl-poll-endpoint (endpoint now-ms)
  "Poll one SIDE2-CL-ENDPOINT. Allocates 0 bytes when transport is idle."
  (let* ((client (cl-endpoint-client endpoint))
         (tr (and client (cl-side2:client-transport client))))
    (when (and client tr)
      (when (%cl-transport-idle-p tr now-ms)
        (return-from %cl-poll-endpoint nil))
      (let ((events (cl-side2:transport-poll tr now-ms))
            (changed nil))
        (dolist (ev events)
          (setf changed t)
          (case (first ev)
            (:open
             (let ((proto (second ev)))
               (setf (cl-side2:client-connected-p client) t
                     (cl-side2:client-conn-generation client) (cl-side2:transport-generation tr)
                     (cl-side2:fleet-conn-generation (cl-side2:client-fleet client))
                     (cl-side2:transport-generation tr))
               (cond
                 ((and (stringp proto) (string= proto cl-side2:+ws-subprotocol-v2+))
                  (setf (cl-side2:client-protocol client) :v2))
                 ((and (stringp proto) (string= proto cl-side2:+ws-subprotocol-v1+))
                  (setf (cl-side2:client-protocol client) :v1)))
               (cl-side2:backoff-note-connected (cl-side2::client-backoff client) now-ms)
               (%cl-handle-event endpoint :open proto)))
            (:text
             (handler-case (cl-side2:client-handle-text-message client (second ev))
               (error (c)
                 (incf (endpoint-decode-faults endpoint))
                 (format *error-output* "~&[generix.side2] cl-side2 text decode error: ~A~%" c))))
            (:binary
             (let ((octets (second ev)))
               (unless (and (typep octets '(simple-array (unsigned-byte 8) (*)))
                            (%cl-apply-binary-s2f2 endpoint octets))
                 (handler-case (cl-side2:client-handle-binary-frame client octets)
                   (error (c)
                     (incf (endpoint-decode-faults endpoint))
                     (format *error-output* "~&[generix.side2] cl-side2 binary decode error: ~A~%" c))))))
            (:close
             (cl-side2:client-handle-disconnect
              client :reason (format nil "closed (~D ~A)" (second ev) (third ev)) :now-ms now-ms))
            (:error
             (cl-side2:client-handle-disconnect
              client :reason (princ-to-string (second ev)) :now-ms now-ms))))
        changed))))

(defun %poll-cl-side2-endpoints ()
  "Poll every active SIDE2-CL-ENDPOINT. Allocates 0 bytes when all endpoints are idle."
  (let ((eps *cl-side2-endpoints*))
    (when eps
      (let ((now-ms (cl-side2:monotonic-ms))
            (changed nil))
        (dolist (ep eps changed)
          (when (%cl-poll-endpoint ep now-ms)
            (setf changed t)))))))

(defun %connect-cl-side2-endpoint (&key socket-path (name "local") endpoint transport
                                        (protocol :v2) (binary-frames-p t))
  "Connect (or return) a SIDE2-CL-ENDPOINT using cl-side2 (ws-unix-transport or explicit TRANSPORT)."
  (load-side2-grid-library)
  (let* ((resolved-path (or socket-path
                            (and endpoint (endpoint-socket-path endpoint))
                            (cl-side2:default-side2-ws-unix-path)))
         (ep (or (and (typep endpoint 'side2-cl-endpoint) endpoint)
                 (find-if (lambda (existing)
                            (and (typep existing 'side2-cl-endpoint)
                                 (null transport)
                                 (string= resolved-path (endpoint-socket-path existing))))
                          *cl-side2-endpoints*)
                 (make-instance 'side2-cl-endpoint
                                :name name
                                :socket-path resolved-path
                                :binary-frames-p binary-frames-p))))
    (unless (cl-endpoint-client ep)
      (let* ((tr (or transport
                     (cl-side2:make-ws-unix-transport :socket-path resolved-path)))
             (client (cl-side2:make-client
                      :transport tr
                      :protocol protocol
                      :event-hook (lambda (kind payload)
                                    (%cl-handle-event ep kind payload)))))
        (setf (cl-endpoint-transport ep) tr
              (cl-endpoint-client ep) client
              (endpoint-state ep) :connecting
              (endpoint-message ep) "")
        (handler-case
            (cl-side2:client-connect client)
          (error (c)
            (setf (endpoint-state ep) :disconnected
                  (endpoint-message ep) (princ-to-string c)))))
      (unless (member ep *endpoints*)
        (setf *endpoints* (append *endpoints* (list ep))))
      (unless (member ep *cl-side2-endpoints*)
        (setf *cl-side2-endpoints* (append *cl-side2-endpoints* (list ep))))
      (%touch))
    ep))

(defun %disconnect-cl-side2-endpoint (endpoint)
  "Disconnect a SIDE2-CL-ENDPOINT and destroy all native C ABI terminal grids owned by it."
  (let ((client (shiftf (cl-endpoint-client endpoint) nil)))
    (when client
      (ignore-errors (cl-side2:client-disconnect client))))
  (setf (cl-endpoint-transport endpoint) nil)
  (maphash (lambda (sid grid)
             (declare (ignore sid))
             (side2-grid-destroy grid))
           (cl-endpoint-grids endpoint))
  (clrhash (cl-endpoint-grids endpoint))
  (clrhash (cl-endpoint-transcript-subs endpoint))
  (let ((daemon (endpoint-daemon endpoint)))
    (when daemon
      (dolist (terminal (side2-daemon-terminals daemon))
        (setf (side2-terminal-attached-p terminal) nil))))
  (%fail-continuations endpoint "closed")
  (setf (endpoint-state endpoint) :closed
        (endpoint-synced-p endpoint) nil
        (endpoint-capabilities endpoint) 0
        *endpoints* (remove endpoint *endpoints*)
        *cl-side2-endpoints* (remove endpoint *cl-side2-endpoints*))
  (%touch)
  endpoint)

;;; ---------------------------------------------------------------------------
;;; 4. cl-side2 Terminal & Control-Plane Action Dispatchers
;;; ---------------------------------------------------------------------------

(defun %cl-attach-terminal (terminal)
  (let* ((daemon (side2-object-daemon terminal))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep)))
         (sid (side2-object-id terminal)))
    (cond
      ((not (side2-grid-cabi-available-p))
       (values nil *grid-library-problem*))
      ((not (and client (cl-side2:client-connected-p client)))
       (values nil "side2d is not connected"))
      ((side2-terminal-attached-p terminal) t)
      (t
       (let ((grid (or (gethash sid (cl-endpoint-grids ep))
                       (let ((g (side2-grid-create (max 1 (side2-terminal-cols terminal))
                                                   (max 1 (side2-terminal-rows terminal)))))
                         (when g (setf (gethash sid (cl-endpoint-grids ep)) g))
                         g))))
         (unless grid
           (return-from %cl-attach-terminal (values nil "could not allocate native terminal grid")))
         (handler-case
             (progn
               (cl-side2:attach-terminal client sid
                                         :sizing-policy "observer"
                                         :binary-frames-p (cl-endpoint-binary-frames-p ep))
               (setf (side2-terminal-attached-p terminal) t)
               (%touch)
               t)
           (error (c)
             (values nil (princ-to-string c)))))))))

(defun %cl-detach-terminal (terminal)
  (let* ((daemon (side2-object-daemon terminal))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep)))
         (sid (side2-object-id terminal)))
    (when (side2-terminal-attached-p terminal)
      (setf (side2-terminal-attached-p terminal) nil)
      (when (and client (cl-side2:client-connected-p client))
        (ignore-errors (cl-side2:detach-terminal client sid)))
      (let ((grid (gethash sid (cl-endpoint-grids ep))))
        (when grid
          (side2-grid-destroy grid)
          (remhash sid (cl-endpoint-grids ep))))
      (%touch)
      t)))

(defun %cl-send-terminal-key (terminal keysym mods repeat)
  (declare (ignore repeat))
  (let* ((daemon (side2-object-daemon terminal))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep)))
         (key (ghostty-key keysym))
         (text (keysym-text keysym)))
    (cond
      ((not (side2-terminal-attached-p terminal)) (values nil "the terminal is not attached"))
      ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
      ((not (and client (cl-side2:client-connected-p client))) (values nil "side2d is not connected"))
      ((and (zerop key) (zerop (length text))) nil)
      (t
       (handler-case
           (progn
             (if (and (plusp (length text)) (zerop (logand mods (logior 4 8 #x40))))
                 (cl-side2:send-input client (side2-object-id terminal) text)
                 (cl-side2:send-key client (side2-object-id terminal)
                                    (if (plusp (length text)) text (format nil "key-~D" key))
                                    :mods (ghostty-mods mods)))
             t)
         (error (c) (values nil (princ-to-string c))))))))

(defun %cl-send-terminal-text (terminal text)
  (let* ((daemon (side2-object-daemon terminal))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep))))
    (cond
      ((not (side2-terminal-attached-p terminal)) (values nil "the terminal is not attached"))
      ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
      ((zerop (length text)) (values nil "there is nothing to send"))
      ((not (and client (cl-side2:client-connected-p client))) (values nil "side2d is not connected"))
      (t
       (handler-case
           (progn (cl-side2:send-input client (side2-object-id terminal) text) t)
         (error (c) (values nil (princ-to-string c))))))))

(defun %cl-paste-to-terminal (terminal text continuation)
  (let* ((daemon (side2-object-daemon terminal))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep))))
    (cond
      ((zerop (length text)) (values nil "there is nothing to paste"))
      ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
      ((not (and client (cl-side2:client-connected-p client))) (values nil "side2d is not connected"))
      (t
       (handler-case
           (progn
             (cl-side2:send-paste client (side2-object-id terminal) text
                                  :on-success (lambda (res)
                                                (declare (ignore res))
                                                (when continuation
                                                  (funcall continuation (list :kind :ack))))
                                  :on-error (lambda (err)
                                              (when continuation
                                                (funcall continuation
                                                         (list :kind :error :message (princ-to-string err))))))
             t)
         (error (c) (values nil (princ-to-string c))))))))

(defun %cl-claim-terminal-size (terminal cols rows continuation)
  (let* ((daemon (side2-object-daemon terminal))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep))))
    (cond
      ((not (and (typep cols '(integer 2 512)) (typep rows '(integer 1 512)) (<= (* cols rows) 65536)))
       (values nil "terminal dimensions exceed the Side2 grid limit"))
      ((not (side2-terminal-attached-p terminal)) (values nil "the terminal is not attached"))
      ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
      ((not (and client (cl-side2:client-connected-p client))) (values nil "side2d is not connected"))
      (t
       (handler-case
           (progn
             (cl-side2:resize-terminal
              client (side2-object-id terminal) cols rows
              :on-success (lambda (res)
                            (declare (ignore res))
                            (when continuation (funcall continuation (list :kind :ack))))
              :on-error (lambda (err)
                          (when continuation
                            (funcall continuation
                                     (list :kind :error :message (princ-to-string err))))))
             t)
         (error (c) (values nil (princ-to-string c))))))))

(defun %cl-send-prompt-answer (prompt option-index continuation)
  (let* ((daemon (side2-object-daemon prompt))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep))))
    (cond
      ((not (and client (cl-side2:client-connected-p client)))
       (values nil "side2d is not connected"))
      ((not (eq (side2-prompt-status prompt) :open))
       (values nil "prompt is no longer open"))
      ((not (and (integerp option-index)
                 (< -2 option-index (length (side2-prompt-options prompt)))))
       (values nil "no such option"))
      (t
       (handler-case
           (progn
             (setf (side2-prompt-status prompt) :answering)
             (cl-side2:answer-question
              client (side2-object-id prompt) (side2-prompt-epoch prompt)
              :option-index (when (>= option-index 0) option-index)
              :cancel (< option-index 0)
              :on-success (lambda (res)
                            (declare (ignore res))
                            (when (eq (side2-prompt-status prompt) :answering)
                              (setf (side2-prompt-status prompt) "answered"
                                    (side2-prompt-choice prompt) option-index))
                            (when continuation
                              (funcall continuation
                                       (list :kind :prompt-result :status "answered" :option option-index))))
              :on-error (lambda (err)
                          (when (eq (side2-prompt-status prompt) :answering)
                            (setf (side2-prompt-status prompt) :open))
                          (when continuation
                            (funcall continuation
                                     (list :kind :error :message (princ-to-string err))))))
             (%touch)
             t)
         (error (c)
           (setf (side2-prompt-status prompt) :open)
           (values nil (princ-to-string c))))))))

(defun %cl-clear-terminal-flags (terminal continuation)
  (let* ((daemon (side2-object-daemon terminal))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep))))
    (if (and client (cl-side2:client-connected-p client))
        (handler-case
            (progn
              (cl-side2:clear-flags
               client (side2-object-id terminal)
               :on-success (lambda (res)
                             (declare (ignore res))
                             (when continuation (funcall continuation t nil)))
               :on-error (lambda (err)
                           (when continuation (funcall continuation nil (princ-to-string err)))))
              (setf (side2-terminal-attention-p terminal) nil
                    (side2-terminal-unread-p terminal) nil)
              (%touch)
              t)
          (error (c) (%refuse continuation (princ-to-string c))))
        (%refuse continuation "side2d is not connected"))))

;;; Flat Shell & Tab RPCs over cl-side2 (uses new cl-side2 helpers when present,
;;; gracefully falling back to cl-side2:client-send-request).

(defun %cl-find-helper (names)
  (let ((pkg (find-package "CL-SIDE2")))
    (when pkg
      (loop for name in names
            for sym = (find-symbol name pkg)
            when (and sym (fboundp sym)) return sym))))

(defun %cl-create-tab (space &key (title "shell") cwd template continuation)
  (let* ((daemon (side2-object-daemon space))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and ep (cl-endpoint-client ep))))
    (if (and client (cl-side2:client-connected-p client))
        (handler-case
            (progn
              (cl-side2:create-tab
               client (side2-object-id space)
               :template (or template "shell")
               :cwd (when (and (stringp cwd) (plusp (length cwd))) cwd)
               :title title
               :on-success (lambda (res)
                             (declare (ignore res))
                             (when continuation
                               (funcall continuation (or (side2-space-active-tab space) t) nil)))
               :on-error (lambda (err)
                           (when continuation (funcall continuation nil (princ-to-string err)))))
              (%touch)
              t)
          (error (c) (%refuse continuation (princ-to-string c))))
        (%refuse continuation "side2d is not connected"))))

(defun %cl-close-tab (tab continuation)
  (let* ((daemon (side2-object-daemon tab))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and ep (cl-endpoint-client ep))))
    (if (and client (cl-side2:client-connected-p client))
        (handler-case
            (progn
              (cl-side2:close-tab
               client (side2-object-id tab)
               :on-success (lambda (res)
                             (declare (ignore res))
                             (when continuation (funcall continuation t nil)))
               :on-error (lambda (err)
                           (when continuation (funcall continuation nil (princ-to-string err)))))
              (%touch)
              t)
          (error (c) (%refuse continuation (princ-to-string c))))
        (%refuse continuation "side2d is not connected"))))

(defun %cl-select-tab (tab continuation)
  (let* ((space (side2-tab-space tab))
         (daemon (side2-object-daemon tab))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and ep (cl-endpoint-client ep))))
    (if (and client (cl-side2:client-connected-p client) space)
        (handler-case
            (let ((helper (%cl-find-helper '("SELECT-TAB" "TAB-SELECT")))
                  (on-ok (lambda (res)
                           (declare (ignore res))
                           (setf (side2-space-active-tab-id space) (side2-object-id tab))
                           (%touch)
                           (when continuation (funcall continuation tab nil))))
                  (on-err (lambda (err)
                            (when continuation (funcall continuation nil (princ-to-string err))))))
              (if helper
                  (funcall helper client (side2-object-id tab) :on-success on-ok :on-error on-err)
                  (cl-side2:client-send-request
                   client "tab.select"
                   (list "space_id" (%cl-wire-id client (side2-object-id space))
                         "tab_id" (%cl-wire-id client (side2-object-id tab)))
                   :on-success on-ok :on-error on-err))
              (%touch)
              t)
          (error (c) (%refuse continuation (princ-to-string c))))
        (%refuse continuation "side2d is not connected"))))

(defun %cl-add-shell (tab &key cwd template argv continuation)
  (let* ((daemon (side2-object-daemon tab))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and ep (cl-endpoint-client ep))))
    (if (and client (cl-side2:client-connected-p client))
        (handler-case
            (let* ((helper (%cl-find-helper '("ADD-SHELL" "TAB-ADD-SHELL")))
                   (tid (side2-object-id tab))
                   (name-opt (when (and (stringp template) (plusp (length template))) template))
                   (cwd-opt (when (and (stringp cwd) (plusp (length cwd))) cwd))
                   (cmd-opt (cond ((and (stringp argv) (plusp (length argv))) argv)
                                  ((and (consp argv) (every #'stringp argv))
                                   (format nil "~{~A~^ ~}" argv))
                                  (t nil)))
                   (on-ok (lambda (res)
                            (declare (ignore res))
                            (when continuation
                              (funcall continuation (or (side2-find-tab daemon tid) tab) nil))))
                   (on-err (lambda (err)
                             (when continuation (funcall continuation nil (princ-to-string err))))))
              (if helper
                  (funcall helper client tid
                           :name name-opt :cwd cwd-opt :command cmd-opt
                           :on-success on-ok :on-error on-err)
                  (cl-side2:client-send-request
                   client "tab.add_shell"
                   (list "tab_id" (%cl-wire-id client tid)
                         "name" name-opt
                         "cwd" cwd-opt
                         "command" cmd-opt)
                   :non-idempotent-p t
                   :on-success on-ok :on-error on-err))
              (%touch)
              t)
          (error (c) (%refuse continuation (princ-to-string c))))
        (%refuse continuation "side2d is not connected"))))

(defun %cl-select-shell (pane &key (select-tab t) continuation)
  (let* ((tab (side2-pane-tab pane))
         (space (and tab (side2-tab-space tab)))
         (term (side2-pane-terminal pane))
         (daemon (and tab (side2-object-daemon tab)))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and ep (cl-endpoint-client ep))))
    (if (and client (cl-side2:client-connected-p client) tab)
        (handler-case
            (let* ((helper (%cl-find-helper '("SELECT-SHELL" "TAB-SELECT-SHELL")))
                   (tid (side2-object-id tab))
                   (idx (side2-pane-index pane))
                   (sid (and term (side2-object-id term)))
                   (on-ok (lambda (res)
                            (declare (ignore res))
                            (setf (side2-tab-active-leaf tab) idx)
                            (dolist (p (side2-tab-panes tab))
                              (setf (side2-pane-active-p p) (eq p pane)))
                            (when (and select-tab space)
                              (setf (side2-space-active-tab-id space) tid))
                            (%touch)
                            (when continuation
                              (funcall continuation (or (side2-find-tab daemon tid) tab) nil))))
                   (on-err (lambda (err)
                             (when continuation (funcall continuation nil (princ-to-string err))))))
              (if helper
                  (funcall helper client tid :session-id sid :index idx
                           :on-success on-ok :on-error on-err)
                  (cl-side2:client-send-request
                   client "tab.select_shell"
                   (list "tab_id" (%cl-wire-id client tid)
                         "session_id" (when sid (%cl-wire-id client sid))
                         "index" idx)
                   :on-success on-ok :on-error on-err))
              (%touch)
              t)
          (error (c) (%refuse continuation (princ-to-string c))))
        (%refuse continuation "side2d is not connected"))))

(defun %cl-close-shell (pane continuation)
  (let* ((tab (side2-pane-tab pane))
         (term (side2-pane-terminal pane))
         (daemon (and tab (side2-object-daemon tab)))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and ep (cl-endpoint-client ep))))
    (cond
      ((not (and client (cl-side2:client-connected-p client) tab))
       (%refuse continuation "side2d is not connected"))
      ((<= (length (side2-tab-panes tab)) 1)
       (%cl-close-tab tab continuation))
      (t
       (handler-case
           (let* ((helper (%cl-find-helper '("CLOSE-SHELL" "TAB-CLOSE-SHELL")))
                  (tid (side2-object-id tab))
                  (idx (side2-pane-index pane))
                  (sid (and term (side2-object-id term)))
                  (on-ok (lambda (res)
                           (declare (ignore res))
                           (when continuation
                             (funcall continuation (or (side2-find-tab daemon tid) t) nil))))
                  (on-err (lambda (err)
                            (when continuation (funcall continuation nil (princ-to-string err))))))
             (if helper
                 (funcall helper client tid (or sid idx) :on-success on-ok :on-error on-err)
                 (cl-side2:client-send-request
                  client "tab.close_shell"
                  (list "tab_id" (%cl-wire-id client tid)
                        "shell_index" idx
                        "session_id" (when sid (%cl-wire-id client sid)))
                  :non-idempotent-p t
                  :on-success on-ok :on-error on-err))
             (%touch)
             t)
         (error (c) (%refuse continuation (princ-to-string c))))))))

;;; Daemon-side TranscriptStream API
(defun side2-transcript-stream-available-p (&optional daemon)
  "True when DAEMON (or the active cl-side2 backend) supports daemon-side TranscriptStream."
  (if daemon
      (let ((ep (side2-daemon-endpoint daemon)))
        (and (typep ep 'side2-cl-endpoint)
             (cl-endpoint-client ep)
             (eq (cl-side2:client-protocol (cl-endpoint-client ep)) :v2)))
      t))

(defun side2-transcript-subscribe (terminal &key cursor epoch limit continuation)
  "Subscribe to daemon-side TranscriptStream entries for TERMINAL over cl-side2."
  (let* ((daemon (and (typep terminal 'side2-terminal) (side2-object-daemon terminal)))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and (typep ep 'side2-cl-endpoint) (cl-endpoint-client ep))))
    (if (and client (cl-side2:client-connected-p client))
        (handler-case
            (let ((sid (side2-object-id terminal)))
              (setf (gethash sid (cl-endpoint-transcript-subs ep)) t)
              (cl-side2:subscribe-transcript
               client sid :cursor cursor :epoch epoch :limit limit
               :on-success (lambda (res)
                             (when continuation
                               (funcall continuation (list :kind :transcript-subscribed :result res))))
               :on-error (lambda (err)
                           (when continuation
                             (funcall continuation (list :kind :error :message (princ-to-string err))))))
              t)
          (error (c) (values nil (princ-to-string c))))
        (values nil "TranscriptStream requires a connected cl-side2 v2 endpoint"))))

(defun side2-transcript-unsubscribe (terminal)
  "Unsubscribe from daemon-side TranscriptStream entries for TERMINAL."
  (let* ((daemon (and (typep terminal 'side2-terminal) (side2-object-daemon terminal)))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and (typep ep 'side2-cl-endpoint) (cl-endpoint-client ep))))
    (when (and ep (typep ep 'side2-cl-endpoint))
      (let ((sid (side2-object-id terminal)))
        (remhash sid (cl-endpoint-transcript-subs ep))
        (when (and client (cl-side2:client-connected-p client))
          (ignore-errors (cl-side2:unsubscribe-transcript client sid)))
        t))))

(defun side2-terminal-transcript-entries (terminal)
  "Return the ordered list of cl-side2:side2-chat-entry objects cached for TERMINAL, or NIL."
  (let* ((daemon (and (typep terminal 'side2-terminal) (side2-object-daemon terminal)))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and (typep ep 'side2-cl-endpoint) (cl-endpoint-client ep))))
    (when client
      (let ((s (cl-side2:fleet-find-session (cl-side2:client-fleet client)
                                            (side2-object-id terminal))))
        (when s
          (cl-side2:session-transcript-list s))))))

) ; end #+generix-cl-side2

;;; Graceful fallbacks when cl-side2 is not installed alongside Generix.
#-generix-cl-side2
(progn
  (defun %poll-cl-side2-endpoints () nil)
  (defun %connect-cl-side2-endpoint (&key socket-path (name "local") endpoint transport
                                          (protocol :v2) (binary-frames-p t))
    (declare (ignore transport protocol binary-frames-p))
    (let ((ep (or endpoint
                  (make-instance 'side2-cl-endpoint
                                 :name name
                                 :socket-path (or socket-path (default-socket-path))))))
      (setf (endpoint-state ep) :unavailable
            (endpoint-message ep) "cl-side2 is not installed (clone ../cl-side2 or use :shim backend)")
      ep))
  (defun %disconnect-cl-side2-endpoint (endpoint)
    (setf (endpoint-state endpoint) :closed
          *endpoints* (remove endpoint *endpoints*)
          *cl-side2-endpoints* (remove endpoint *cl-side2-endpoints*))
    endpoint)
  (defun %cl-attach-terminal (terminal)
    (declare (ignore terminal))
    (values nil "cl-side2 is not installed"))
  (defun %cl-detach-terminal (terminal)
    (declare (ignore terminal))
    nil)
  (defun %cl-send-terminal-key (terminal keysym mods repeat)
    (declare (ignore terminal keysym mods repeat))
    (values nil "cl-side2 is not installed"))
  (defun %cl-send-terminal-text (terminal text)
    (declare (ignore terminal text))
    (values nil "cl-side2 is not installed"))
  (defun %cl-paste-to-terminal (terminal text continuation)
    (declare (ignore terminal text continuation))
    (values nil "cl-side2 is not installed"))
  (defun %cl-claim-terminal-size (terminal cols rows continuation)
    (declare (ignore terminal cols rows continuation))
    (values nil "cl-side2 is not installed"))
  (defun %cl-send-prompt-answer (prompt option-index continuation)
    (declare (ignore prompt option-index continuation))
    (values nil "cl-side2 is not installed"))
  (defun %cl-clear-terminal-flags (terminal continuation)
    (declare (ignore terminal))
    (%refuse continuation "cl-side2 is not installed"))
  (defun %cl-create-tab (space &key title cwd template continuation)
    (declare (ignore space title cwd template))
    (%refuse continuation "cl-side2 is not installed"))
  (defun %cl-close-tab (tab continuation)
    (declare (ignore tab))
    (%refuse continuation "cl-side2 is not installed"))
  (defun %cl-select-tab (tab continuation)
    (declare (ignore tab))
    (%refuse continuation "cl-side2 is not installed"))
  (defun %cl-add-shell (tab &key cwd template argv continuation)
    (declare (ignore tab cwd template argv))
    (%refuse continuation "cl-side2 is not installed"))
  (defun %cl-select-shell (pane &key select-tab continuation)
    (declare (ignore pane select-tab))
    (%refuse continuation "cl-side2 is not installed"))
  (defun %cl-close-shell (pane continuation)
    (declare (ignore pane))
    (%refuse continuation "cl-side2 is not installed"))
  (defun side2-transcript-stream-available-p (&optional daemon)
    (declare (ignore daemon))
    nil)
  (defun side2-transcript-subscribe (terminal &key cursor epoch limit continuation)
    (declare (ignore terminal cursor epoch limit continuation))
    (values nil "cl-side2 is not installed"))
  (defun side2-transcript-unsubscribe (terminal)
    (declare (ignore terminal))
    nil)
  (defun side2-terminal-transcript-entries (terminal)
    (declare (ignore terminal))
    nil))

;;; ---------------------------------------------------------------------------
;;; 5. Dual-Run Read-Only Parity Snapshot Helper
;;; ---------------------------------------------------------------------------

(defun side2-daemon-parity-snapshot (daemon)
  "Extract a canonical, backend-independent read-only summary plist of DAEMON's
spaces, tabs, sessions/terminals, agent statuses, and open prompts for dual-run
parity verification between :SHIM and :CL-SIDE2."
  (when daemon
    (list
     :active-space-id (side2-daemon-active-space-id daemon)
     :spaces
     (sort (loop for sp in (side2-daemon-spaces daemon)
                 collect (list :id (side2-object-id sp)
                               :name (side2-space-name sp)
                               :cwd (side2-space-cwd sp)
                               :active-tab-id (side2-space-active-tab-id sp)
                               :tabs (sort (loop for tb in (side2-space-tabs sp)
                                                 collect (list :id (side2-object-id tb)
                                                               :title (side2-tab-title tb)
                                                               :pinned (and (side2-tab-pinned-p tb) t)
                                                               :pane-sids
                                                               (loop for p in (side2-tab-panes tb)
                                                                     when (side2-pane-terminal p)
                                                                       collect (side2-object-id (side2-pane-terminal p)))))
                                           #'< :key (lambda (x) (getf x :id)))))
           #'< :key (lambda (x) (getf x :id)))
     :terminals
     (sort (loop for term in (side2-daemon-terminals daemon)
                 for ag = (side2-terminal-agent term)
                 collect (list :id (side2-object-id term)
                               :cols (side2-terminal-cols term)
                               :rows (side2-terminal-rows term)
                               :alive (and (side2-terminal-alive-p term) t)
                               :exit-status (side2-terminal-exit-status term)
                               :attention (and (side2-terminal-attention-p term) t)
                               :unread (and (side2-terminal-unread-p term) t)
                               :agent-state (if ag (side2-agent-state ag) :unknown)
                               :agent-harness (if ag (side2-agent-harness ag) "")
                               :agent-detail (if ag (side2-agent-detail ag) "")))
           #'< :key (lambda (x) (getf x :id)))
     :prompts
     (sort (loop for p in (side2-daemon-prompts daemon)
                 when (side2-prompt-open-p p)
                   collect (list :id (side2-object-id p)
                                 :epoch (side2-prompt-epoch p)
                                 :session-id (side2-prompt-session-id p)
                                 :question (side2-prompt-question p)
                                 :options (side2-prompt-options p)))
           #'< :key (lambda (x) (getf x :id))))))
