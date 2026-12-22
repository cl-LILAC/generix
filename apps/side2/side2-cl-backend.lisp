(in-package #:generix.side2)

(export '(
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
          side2-terminal-dirty-rows
          ;; Daemon-side TranscriptStream bridge
          side2-transcript-stream-available-p
          side2-transcript-subscribe
          side2-transcript-unsubscribe
          side2-terminal-transcript-entries
          side2-register-transcript-stream-listener
          side2-unregister-transcript-stream-listener
))

(defconstant +side2-grid-cabi-expected-version+ 1
  "Expected C ABI version exported by libgenerix_side2_grid.so.")

(defun side2-active-backend () "The shared Workbench client." :cl-side2)
(defun side2-cl-backend-available-p () "cl-side2 is a required dependency." t)

(defvar *grid-library-loaded* nil
  "True once libgenerix_side2_grid.so has been loaded and ABI-verified.")
(defvar *grid-library-problem* "side2 grid C ABI library not loaded"
  "Human-readable reason why libgenerix_side2_grid.so is unavailable.")
(defvar *grid-library-lock* (sb-thread:make-mutex :name "Side2 grid C ABI library"))
(defvar *grid-dirty-rows-available-p* nil)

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
(sb-alien:define-alien-routine ("side2_grid_dirty_rows" %grid-dirty-rows) sb-alien:int
  (handle (sb-alien:unsigned 64)) (view-id sb-alien:unsigned-int)
  (bounds sb-sys:system-area-pointer))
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
                              ;; Older ABI 1 libraries still support whole-widget damage.
                              *grid-dirty-rows-available-p*
                              (not (null (sb-sys:find-dynamic-foreign-symbol-address "side2_grid_dirty_rows")))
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

(defun side2-terminal-dirty-rows (terminal view-id)
  "Return the first and exclusive end row pending for VIEW-ID without
consuming damage. Return 0, 0 for a clean view or NIL if a full paint is needed."
  (let ((grid (%cl-terminal-grid terminal)))
    (when (and grid *grid-dirty-rows-available-p*)
      (let ((sap (%terminal-scratch)))
        (unless (minusp (%grid-dirty-rows (native-grid-ref-addr grid) view-id sap))
          (values (sb-sys:sap-ref-32 sap 0) (sb-sys:sap-ref-32 sap 4)))))))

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

(defun %release-grids (endpoint)
  (maphash (lambda (sid grid)
             (declare (ignore sid))
             (side2-grid-destroy grid))
           (cl-endpoint-grids endpoint))
  (clrhash (cl-endpoint-grids endpoint))
  (clrhash (terminal-errors endpoint))
  (let ((daemon (endpoint-daemon endpoint)))
    (when daemon
      (dolist (terminal (side2-daemon-terminals daemon))
        (setf (side2-terminal-attached-p terminal) nil)))))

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
    (when (and existing (not (eq existing daemon)))
      ;; IDs are only meaningful inside one daemon. A new server on the
      ;; socket must never inherit the old server's session subscriptions.
      (%release-grids endpoint)
      (clrhash (cl-endpoint-transcript-subs endpoint)))
    (setf (cl-endpoint-peer-id endpoint) (or peer "")
          (side2-daemon-endpoint daemon) endpoint
          (side2-daemon-version daemon)
          (if (eq (cl-side2:client-protocol (cl-endpoint-client endpoint)) :v2) 8 7)
          (endpoint-daemon endpoint) daemon)
    daemon))

(defconstant +completion-window-ms+ 60000
  "Continuous, unseen idle required for both the unread badge and the finished toast.")
(defvar *poll-clock* #'cl-side2:monotonic-ms
  "Monotonic millisecond clock for scheduling and polling SIDE2 deadlines.")
(defvar *next-completion-ms* nil
  "Earliest possible idle deadline. Cancelled deadlines cost at most one extra scan.")

(defun %schedule-completion (deadline)
  (when (or (null *next-completion-ms*) (< deadline *next-completion-ms*))
    (setf *next-completion-ms* deadline))
  nil)

(defun %track-agent-turn (term agent previous snapshot)
  ;; Observe each status, even when several arrive in a single client poll.
  ;; SIDE2 v2 supplies no turn id. Only work arms the next idle notification.
  (let ((state (side2-agent-state agent)))
    (when (or (eq snapshot :welcome) (not (eq state previous)))
      (setf (%terminal-idle-deadline term) nil)
      (case state
        (:working (setf (%terminal-turn term) :working))
        (:blocked
         (unless (or snapshot (eq :blocked (%terminal-turn term)))
           (%signal :agent-blocked agent))
         (setf (%terminal-turn term) :blocked))
        (:exited (setf (%terminal-turn term) nil))
        ((:idle :unknown)
         ;; side2d can send unread before idle, even for UNKNOWN. Keep
         ;; that flag for read receipts. Restore an unread snapshot or a
         ;; previously confirmed result silently after another full window.
         (cond (snapshot
                (setf (%terminal-turn term) (and (side2-terminal-unread-p term) :restored)))
               ((eq :working (%terminal-turn term))
                (setf (%terminal-turn term) :pending))
               ((eq :finished (%terminal-turn term))
                (setf (%terminal-turn term) :restored)))
         ;; UNKNOWN interrupted any previous deadline. Wait for fresh idle.
         (when (and (eq state :idle)
                    (member (%terminal-turn term) '(:pending :restored)))
           (%schedule-completion
            (setf (%terminal-idle-deadline term)
                  (+ (funcall *poll-clock*) +completion-window-ms+)))))))))

(defun %confirm-completion (term now)
  (let ((due (%terminal-idle-deadline term)))
    (when due
      (if (> due now)
          (%schedule-completion due)
          (let ((agent (side2-terminal-agent term)))
            (setf (%terminal-idle-deadline term) nil)
            (when (and agent (eq :idle (side2-session-display-state agent))
                       (side2-terminal-alive-p term))
              (let ((notify (eq :pending (%terminal-turn term))))
                (setf (%terminal-turn term) :finished)
                (when notify (%signal :agent-finished term)))
              t))))))

(defun %poll-completions (now)
  "Confirm idle only after draining incoming statuses. Wake the UI even on a silent socket."
  (when (and *next-completion-ms* (>= now *next-completion-ms*))
    (setf *next-completion-ms* nil)
    (let ((changed nil))
      (dolist (ep *endpoints*)
        (let ((daemon (endpoint-daemon ep)))
          (when (and daemon (side2-daemon-live-p daemon))
            (dolist (term (side2-daemon-terminals daemon))
              (when (%confirm-completion term now)
                (setf changed t))))))
      (when changed (%touch) t))))

(defun %cl-project-session (daemon s &key lifecycle-override snapshot)
  "Project one cl-side2:side2-session into interned SIDE2-TERMINAL and SIDE2-AGENT."
  (let* ((sid (cl-side2:session-id s))
         (lifecycle (or lifecycle-override (cl-side2:session-lifecycle s)))
         (removed-p (eq lifecycle :removed)))
    (if removed-p
        (let ((term (%lookup daemon 'side2-terminal sid))
              (agent (%lookup daemon 'side2-agent sid))
              (ep (side2-daemon-endpoint daemon)))
          (%forget-terminal-activity (side2-daemon-id daemon) sid)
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
            (remhash sid (cl-endpoint-transcript-subs ep))
            (remhash sid (terminal-errors ep))
            (let ((grid (gethash sid (cl-endpoint-grids ep))))
              (when grid
                (side2-grid-destroy grid)
                (remhash sid (cl-endpoint-grids ep)))))
          nil)
        (let* ((term (%ensure-terminal daemon sid))
               (prev-alive (side2-terminal-alive-p term))
               (prev-lifecycle (side2-terminal-lifecycle term))
               (prev-turn (%terminal-turn term))
               (was-unread (side2-terminal-unread-p term))
               (was-attention (side2-terminal-attention-p term))
               (now-unread (and (cl-side2:session-unread s) t))
               (now-attention (and (cl-side2:session-attention s) t))
               (alive-p (and (cl-side2:session-alive s) (not (eq lifecycle :exited)) t))
               (agent-changed-p nil))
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
          ;; (plain shells with harness="shell" and unknown state stay shell-only, with no agent assigned).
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
                (let ((prev-state (side2-agent-state agent))
                      (was-asking (side2-agent-question-pending-p agent))
                      (asking (and alive-p (cl-side2:session-question-pending s))))
                  (setf (side2-agent-state agent) new-state
                        (side2-agent-question-pending-p agent) asking
                        (side2-agent-harness agent) (if (string-equal harness "shell") "" harness)
                        (side2-agent-external-session-id agent) (cl-side2:session-external-id s)
                        (side2-agent-detail agent) detail
                        (side2-agent-source agent) "cl-side2")
                  (when new-p
                    (setf (side2-daemon-agents daemon)
                          (append (side2-daemon-agents daemon) (list agent))))
                  ;; A peer status can be projected before the list that
                  ;; seeded it. Treat the first unread idle sample like a
                  ;; welcome, so reconnect restores a badge without a toast.
                  ;; Repeated samples must never rearm a viewed result.
                  (%track-agent-turn term agent prev-state
                                     (if (and new-p now-unread (member new-state '(:idle :unknown)))
                                         :welcome snapshot))
                  ;; Questions can stay open across activity changes. A pending
                  ;; answer rules out completion, even if the agent goes idle.
                  (when asking
                    (side2-acknowledge-completion term)
                    (unless (or was-asking snapshot new-p)
                      (%signal :agent-question agent)))
                  (unless (eq new-state prev-state)
                    (setf agent-changed-p t)
                    (%fire :on-agent-state-change agent prev-state))))))
          (%sync-session-activity-timestamps
           daemon term s
           :snapshot snapshot
           :event-activity-p
           (or (eq lifecycle-override :active)
               agent-changed-p
               (not (eq prev-alive alive-p))
               (not (eq prev-lifecycle lifecycle))
               (not (eq was-unread now-unread))
               (not (eq was-attention now-attention))
               (not (eq prev-turn (%terminal-turn term)))))
          term))))

(defun %cl-project-workspace (daemon fleet)
  "Project cl-side2 spaces, tabs, and flat shells/panes into DAEMON while preserving object identity."
  (let* ((previous-id (side2-daemon-active-space-id daemon))
         (previous (side2-find-space daemon previous-id))
         (tabs nil) (panes nil) (spaces nil) (renamed nil))
    (dolist (ctab (cl-side2:fleet-list-tabs fleet))
      (let* ((tid (cl-side2:tab-id ctab))
             (tab (%intern daemon 'side2-tab tid))
             (cpane-list (cl-side2:tab-shells ctab))
             (count (length cpane-list))
             (active-idx (or (cl-side2:tab-active-shell-index ctab) 0))
             (nodes (make-array count :initial-element nil))
             (tab-panes nil))
        (setf (side2-tab-title tab) (or (cl-side2:tab-title ctab) "")
              (side2-tab-pinned-p tab) (and (cl-side2:tab-pinned ctab) t)
              (side2-tab-labels tab) (cl-side2:tab-labels ctab)
              (side2-tab-space tab) nil)
        (loop for cp in cpane-list
              for idx from 0
              do (let* ((kind (%cl-pane-kind-keyword (cl-side2:pane-kind cp)))
                        (sid (cl-side2:pane-session-id cp))
                        ;; A shell can replace another at the same array index.
                        (pane (%intern daemon 'side2-pane
                                       (list tid idx kind sid (cl-side2:pane-buffer-id cp))))
                        (term (when (and (eq kind :terminal) (integerp sid) (plusp sid))
                                (or (%lookup daemon 'side2-terminal sid)
                                    (let ((stub (%ensure-terminal daemon sid)))
                                      ;; Workspace pane references a session with no live/retained PTY on side2d.
                                      (setf (side2-terminal-alive-p stub) nil
                                            (side2-terminal-lifecycle stub) :detached)
                                      stub))))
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
  "Project cl-side2 questions (v1 and Prompt V2) into DAEMON's SIDE2-PROMPT list."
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
                (side2-prompt-schema-version prompt) (cl-side2:question-schema-version q)
                (side2-prompt-title prompt) (or (cl-side2:question-title q) "")
                (side2-prompt-multi-select-p prompt) (and (cl-side2:question-multi-select-p q) t)
                (side2-prompt-allow-custom-p prompt) (and (cl-side2:question-allow-custom-p q) t)
                (side2-prompt-custom-placeholder prompt) (or (cl-side2:question-custom-placeholder q) "")
                (side2-prompt-questions prompt) (cl-side2:question-items q)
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

(defun %cl-project-full-fleet (endpoint &optional (snapshot :refresh))
  "Synchronize all spaces, tabs, panes, sessions, agents, and prompts from cl-side2 into Generix."
  (let* ((client (cl-endpoint-client endpoint))
         (fleet (cl-side2:client-fleet client))
         (daemon (%cl-ensure-daemon endpoint fleet))
         (live-terms nil)
         (live-agents nil))
    (dolist (s (cl-side2:fleet-list-sessions fleet))
      (let ((term (%cl-project-session daemon s :snapshot snapshot)))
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

(defun %cl-sync-link (endpoint client fleet)
  "Return true when this welcome or route update establishes a binding."
  ;; The hub can accept sockets before it has reconnected to this peer.
  ;; Wait for its identity before projecting a daemon or restoring streams.
  (when (typep endpoint 'side2-fleet-endpoint)
    (let* ((host (cl-side2:fleet-find-host fleet (endpoint-fleet-peer-id endpoint)))
           (id (and host (equal "connected" (cl-side2:host-status host))
                    (plusp (cl-side2:host-daemon-id host)) (cl-side2:host-daemon-id host))))
      (when (endpoint-synced-p endpoint)
        ;; Losing the route retires this socket's watches, even if the parent
        ;; hub never saw the outage in fleet.status. Reconnect just this client
        ;; so pending writes are interrupted and subscriptions are rebuilt.
        (unless (eql id (side2-daemon-id (endpoint-daemon endpoint)))
          (cl-side2:client-disconnect client :reason "fleet route changed"))
        (return-from %cl-sync-link nil))
      ;; The child's welcome can beat the parent's fleet.status reply.
      ;; Never project the parent through a peer alias in the meantime.
      (when (or (null id) (%fleet-self-route-p (endpoint-fleet-parent endpoint) id))
        (return-from %cl-sync-link nil))
      ;; A later fleet.status reply on the parent describes this same
      ;; recovery. It must not restart the refresh we are about to send.
      (setf (endpoint-fleet-peer-state endpoint) :connected)))
  (let ((prev (endpoint-state endpoint)))
    (%cl-project-full-fleet endpoint :welcome)
    (setf (endpoint-state endpoint) :connected
          (endpoint-synced-p endpoint) t
          (endpoint-message endpoint) ""
          (endpoint-capabilities endpoint)
          (logior +wire-cap-compact-frames+ +wire-cap-event-replay+
                  +wire-cap-transcript-push+ +wire-cap-terminal-rename+))
    (unless (eq prev :connected)
      (%signal :link endpoint)
      (%fire :on-endpoint-state endpoint prev))
    (setf (retry-at endpoint) nil (endpoint-retry-ms endpoint) 0)
    (when (and (cl-side2:client-desktop-p client) (not (typep endpoint 'side2-fleet-endpoint)))
      (setf (endpoint-capabilities endpoint)
            (logior (endpoint-capabilities endpoint) +wire-cap-fleet-mesh+)))
    (%refresh-endpoint endpoint :initial t)
    (%restore-subscriptions endpoint)
    t))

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
      (:welcome (%cl-sync-link endpoint client fleet))
      (:resync-required (when (endpoint-synced-p endpoint) (%refresh-endpoint endpoint)))
      (:fleet-updated
       ;; Every socket hears every peer's heartbeat. The hub projects the
       ;; authoritative list on reply. A child needs a refresh only on a
       ;; new binding. Lost bindings notify through :disconnected.
       (when (side2-fleet-mesh-available-p endpoint)
         (side2-list-fleet-peers endpoint))
       (unless (and (typep endpoint 'side2-fleet-endpoint)
                    (cl-side2:client-connected-p client)
                    (%cl-sync-link endpoint client fleet))
         (return-from %cl-handle-event nil)))
      (:unknown-event
       (when (equal (car payload) "buffer.changed")
         (pushnew (cl-side2:parse-u64-id (cl-side2:jget (cdr payload) "buffer_id"))
                  (buffer-changes endpoint))))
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
                (entries (cl-side2:session-transcript-changes payload))
                (ev (list :kind :transcript-stream
                          :session-id sid
                          :epoch (cl-side2:session-transcript-epoch payload)
                          :cursor (cl-side2:session-transcript-cursor payload)
                          :reset (cl-side2:session-transcript-reset-p payload)
                          :removed (cl-side2:session-transcript-removed-uids payload)
                          :truncated (cl-side2:session-transcript-truncated-p payload)
                          :entries entries)))
           (%dispatch-transcript-stream endpoint ev))))
      (:disconnected
       (let ((prev (endpoint-state endpoint)))
         (when daemon
           (dolist (term (side2-daemon-terminals daemon))
             (side2-acknowledge-completion term)))
         (setf (endpoint-state endpoint) :disconnected
               (endpoint-synced-p endpoint) nil
               (endpoint-message endpoint) (if (stringp payload) payload "disconnected"))
         (maphash (lambda (sid grid)
                    (declare (ignore sid))
                    (side2-grid-set-state grid :stale))
                  (cl-endpoint-grids endpoint))
         (when client
           (let ((delay (cl-side2:backoff-next-delay-ms (cl-side2:client-backoff client))))
             (setf (retry-at endpoint) (+ (cl-side2:monotonic-ms) delay)
                   (endpoint-retry-ms endpoint) delay (refreshing endpoint) nil)))
         (unless (eq prev :disconnected)
           (%signal :link endpoint)
           (%fire :on-endpoint-state endpoint prev))))
      ((:response :rpc-error) (return-from %cl-handle-event nil)))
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
        ;; A late frame for a detached session must never allocate a new grid.
        (unless grid (return-from %cl-apply-binary-s2f2 t))
        (when grid
          (let ((rc (side2-grid-apply-s2f2 grid octets len)))
            (when (zerop rc)
              (let* ((daemon (endpoint-daemon endpoint))
                     (term (and daemon (%lookup daemon 'side2-terminal sid))))
                (when term
                  (when (or (/= (side2-terminal-cols term) cols)
                            (/= (side2-terminal-rows term) rows))
                    (setf (side2-terminal-cols term) cols
                          (side2-terminal-rows term) rows))
                  (%touch-fallback-terminal-activity daemon term)))
              (return-from %cl-apply-binary-s2f2 t)))))))
  nil)

(defun %restart-endpoint (ep)
  (let ((client (cl-endpoint-client ep)))
    (unless client (return-from %restart-endpoint (side2-connect :endpoint ep)))
    (when (cl-side2:client-connected-p client)
      (cl-side2:client-disconnect client))
    (setf (retry-at ep) nil (endpoint-state ep) :connecting)
    (incf (endpoint-attempt ep))
    ;; Both manual reconnects and scheduled retries can wait for :open.
    (%touch)
    (handler-case (progn (cl-side2:client-connect client) t)
      (error (c)
        (cl-side2:client-handle-disconnect client :reason (princ-to-string c)
                                           :now-ms (cl-side2:monotonic-ms))
        nil))))

(defun %cl-poll-endpoint (endpoint now-ms)
  (let ((client (cl-endpoint-client endpoint)))
    (when client
      (cond
        ((retry-at endpoint)
         (when (>= now-ms (retry-at endpoint)) (%restart-endpoint endpoint) t))
        (t
         (handler-case
             (let ((events (cl-side2:client-poll client now-ms (consume-frame endpoint))))
               (when (buffer-changes endpoint)
                 (%refresh-buffers endpoint (shiftf (buffer-changes endpoint) nil)))
               events)
           (error (e)
             (incf (endpoint-decode-faults endpoint))
             (cl-side2:client-disconnect client :reason (princ-to-string e))
             t)))))))

(defvar *wait-pairs* (make-array 32 :element-type '(signed-byte 32)))
(declaim (type (simple-array (signed-byte 32) (*)) *wait-pairs*))

(defun side2-wait-events (backend timeout-ms)
  "Wait on the compositor thread for display input, client I/O, reconnects or keepalives.
Rebuild borrowed descriptor numbers each cycle so reconnects never leave stale watches."
  (when *forwarded-endpoints*
    (setf timeout-ms (%tunnel-wait-ms timeout-ms (cl-side2:monotonic-ms))))
  (unless *endpoints*
    (return-from side2-wait-events (generix.hal:backend-wait-events backend timeout-ms)))
  (let ((now (funcall *poll-clock*)) (count 0))
    (declare (type fixnum count))
    (when *next-completion-ms*
      (setf timeout-ms (min timeout-ms (max 0 (- *next-completion-ms* now)))))
    (flet ((watch (fd write-p)
             (when fd
               (when (= (* 2 count) (length *wait-pairs*))
                 (sb-vm:without-arena
                   (setf *wait-pairs*
                         (replace (make-array (* 4 count) :element-type '(signed-byte 32))
                                  *wait-pairs*))))
               (setf (aref *wait-pairs* (* 2 count)) fd
                     (aref *wait-pairs* (1+ (* 2 count))) (if write-p 1 0))
               (incf count))))
      (dolist (ep *endpoints*)
        (let* ((tr (cl-endpoint-transport ep))
               (retry (retry-at ep))
               (client (cl-endpoint-client ep))
               (rpc (and client (cl-side2:client-next-deadline-ms client)))
               (due (or retry (and tr (cl-side2:transport-next-deadline-ms tr now)))))
          (when rpc (setf timeout-ms (min timeout-ms (max 0 (- rpc now)))))
          (when due (setf timeout-ms (min timeout-ms (max 0 (- due now)))))
          (when (and tr (not retry))
            (let ((write-p (cl-side2:transport-wants-write-p tr)))
              (if (eq :connecting (cl-side2:transport-state tr))
                  (dolist (fd (cl-side2:transport-fds tr)) (watch fd write-p))
                  (watch (cl-side2:transport-fd tr) write-p)))))))
    (generix.hal:backend-wait-io backend timeout-ms *wait-pairs* count)))

(defun %poll-cl-side2-endpoints ()
  (when *endpoints*
    (let ((now (funcall *poll-clock*)) (changed nil))
      (dolist (ep *endpoints*)
        (when (%cl-poll-endpoint ep now) (setf changed t)))
      (side2-flush-activity-timestamps)
      (or (%poll-completions now) changed))))

(defun %connect-cl-side2-endpoint (socket-path name endpoint transport min-ms max-ms)
  (load-side2-grid-library)
  (let* ((path (or socket-path (and endpoint (endpoint-socket-path endpoint)) (default-socket-path)))
         (ep (or endpoint
                 (unless transport
                   (find-if (lambda (existing)
                              (and (not (typep existing 'side2-fleet-endpoint))
                                   (string= path (endpoint-socket-path existing))))
                            *endpoints*))
                 (make-instance 'side2-cl-endpoint :name name :socket-path path))))
    (unless (cl-endpoint-client ep)
      (let ((tr (or transport (cl-side2:make-ws-unix-transport :socket-path path))))
        (setf (cl-endpoint-transport ep) tr
              (consume-frame ep) (lambda (bytes) (%cl-apply-binary-s2f2 ep bytes))
              (cl-endpoint-client ep)
              (cl-side2:make-client
               :transport tr :protocol :v2 :single-peer-p t
               :backoff (cl-side2:make-reconnect-backoff :base-ms min-ms :max-ms max-ms)
               :target-peer (when (typep ep 'side2-fleet-endpoint) (endpoint-fleet-peer-id ep))
               :event-hook (lambda (kind payload) (%cl-handle-event ep kind payload)))))
      (setf *endpoints* (append *endpoints* (list ep)))
      (%restart-endpoint ep))
    ep))

(defun %disconnect-cl-side2-endpoint (endpoint)
  "Disconnect a SIDE2-CL-ENDPOINT and destroy all native C ABI terminal grids owned by it."
  (let ((client (shiftf (cl-endpoint-client endpoint) nil)))
    (when client
      (ignore-errors (cl-side2:client-disconnect client))))
  (setf (cl-endpoint-transport endpoint) nil)
  (%release-grids endpoint)
  (clrhash (cl-endpoint-transcript-subs endpoint))
  (setf (endpoint-state endpoint) :closed
        (endpoint-synced-p endpoint) nil
        (endpoint-capabilities endpoint) 0
        *endpoints* (remove endpoint *endpoints*))
  (%touch)
  endpoint)

;;; ---------------------------------------------------------------------------
;;; 4. cl-side2 Terminal & Control-Plane Action Dispatchers
;;; ---------------------------------------------------------------------------

(defun %terminal-failure (ep sid &optional grid)
  (lambda (error)
    (when (or (null grid) (eq grid (gethash sid (cl-endpoint-grids ep))))
      (setf (gethash sid (terminal-errors ep)) (princ-to-string error))
      (when (and grid (cl-endpoint-client ep)
                 (cl-side2:client-connected-p (cl-endpoint-client ep)))
        (side2-grid-set-state grid :missing))
      (%touch))))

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
               (remhash sid (terminal-errors ep))
               (cl-side2:attach-terminal client sid
                                         :on-error (%terminal-failure ep sid grid)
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
                 (cl-side2:send-input client (side2-object-id terminal) text
                                      :on-error (%terminal-failure ep (side2-object-id terminal)))
                 (cl-side2:send-key client (side2-object-id terminal)
                                    key :utf8 text :action (if repeat 2 1)
                                    :mods (ghostty-mods mods)
                                    :on-error (%terminal-failure ep (side2-object-id terminal))))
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
           (progn (cl-side2:send-input client (side2-object-id terminal) text
                                      :on-error (%terminal-failure ep (side2-object-id terminal))) t)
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
           ;; With an error callback, SEND-PASTE can reject the write and
           ;; return NIL without signalling. Only a request ID means queued.
           (if (cl-side2:send-paste
                client (side2-object-id terminal) text
                :on-success (lambda (res)
                              (declare (ignore res))
                              (when continuation (funcall continuation (list :kind :ack))))
                :on-error (lambda (err)
                            (when continuation
                              (funcall continuation (list :kind :error :message (princ-to-string err))))))
               t
               (values nil "Paste unconfirmed. Check terminal input before retrying."))
         (error (c) (values nil (princ-to-string c))))))))

(defun %cl-claim-terminal-size (terminal cols rows continuation cell-width cell-height)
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
              :cell-width cell-width :cell-height cell-height
              :on-success (lambda (res)
                            (declare (ignore res))
                            (when continuation (funcall continuation (list :kind :ack))))
              :on-error (lambda (err)
                          (when continuation
                            (funcall continuation
                                     (list :kind :error :message (princ-to-string err))))))
             t)
         (error (c) (values nil (princ-to-string c))))))))

(defun %cl-validate-prompt-indices (indices limit)
  "Return T when INDICES is a non-empty list/vector of unique integers in [0, LIMIT)."
  (and (or (listp indices) (vectorp indices))
       (not (stringp indices))
       (plusp (length indices))
       (every (lambda (idx) (and (integerp idx) (< -1 idx limit))) indices)))

(defun %cl-send-prompt-answer-v2 (prompt &key option-index selected-indices custom-text
                                           answers cancel continuation)
  (let* ((daemon (side2-object-daemon prompt))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep)))
         (questions (side2-prompt-effective-questions prompt))
         (first-q (first questions))
         (opt-count (if first-q
                        (length (cl-side2:prompt-question-options first-q))
                        (length (side2-prompt-options prompt))))
         (cancel-p (or cancel (and (integerp option-index) (= option-index -1))))
         (has-option (and (not cancel-p) (not (null option-index))))
         (has-selected (and (not cancel-p) (not (null selected-indices))))
         (has-custom (and (not cancel-p) (stringp custom-text) (plusp (length custom-text))))
         (has-answers (and (not cancel-p)
                           (or (listp answers) (vectorp answers))
                           (not (stringp answers))
                           (plusp (length answers)))))
    (cond
      ((not (and client (cl-side2:client-connected-p client)))
       (values nil "side2d is not connected"))
      ((not (and (side2-daemon-live-p daemon)
                 (member prompt (side2-daemon-prompts daemon))
                 (eq (side2-prompt-status prompt) :open)))
       (values nil "prompt is no longer open"))
      ((and has-option (not (and (integerp option-index) (< -1 option-index opt-count))))
       (values nil "no such option"))
      ((and has-selected (not (%cl-validate-prompt-indices selected-indices opt-count)))
       (values nil "invalid selected option indices"))
      ((and (not (null custom-text)) (not (stringp custom-text)))
       (values nil "custom reply must be a string"))
      ((not (or cancel-p has-option has-selected has-custom has-answers))
       (values nil "no answer provided"))
      (t
       (handler-case
           (progn
             (setf (side2-prompt-status prompt) :answering)
             (cl-side2:answer-question
              client (side2-object-id prompt) (side2-prompt-epoch prompt)
              :option-index (when has-option option-index)
              :selected-indices (when has-selected selected-indices)
              :custom-text (when has-custom custom-text)
              :answers (when has-answers answers)
              :cancel cancel-p
              :on-success (lambda (res)
                            (let ((status (or (and (hash-table-p res) (cl-side2:jget res "status"))
                                              (if cancel-p "cancelled" "answered")))
                                  (choice (or (and (hash-table-p res) (cl-side2:jget res "option_index"))
                                              (if cancel-p -1 option-index))))
                              (setf (side2-prompt-status prompt) status
                                    (side2-prompt-choice prompt) choice)
                              (%touch)
                              (when continuation
                                (funcall continuation
                                         (list :kind :prompt-result :status status :option choice)))))
              :on-error (lambda (err)
                          (when (eq (side2-prompt-status prompt) :answering)
                            (setf (side2-prompt-status prompt) :open)
                            (%touch))
                          (when continuation
                            (funcall continuation
                                     (list :kind :error :message (princ-to-string err))))))
             (%touch)
             t)
         (error (c)
           (setf (side2-prompt-status prompt) :open)
           (%touch)
           (values nil (princ-to-string c))))))))

(defun %cl-send-prompt-answer (prompt option-index continuation)
  (%cl-send-prompt-answer-v2 prompt
                             :option-index (unless (eql option-index -1) option-index)
                             :cancel (eql option-index -1)
                             :continuation continuation))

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
              ;; Multiple Workbench windows can watch the same chat.
              (when (> (incf (gethash sid (cl-endpoint-transcript-subs ep) 0)) 1)
                (when continuation (funcall continuation (list :kind :transcript-subscribed)))
                (return-from side2-transcript-subscribe t))
              (cl-side2:subscribe-transcript
               client sid :cursor cursor :epoch epoch :limit limit
               :on-success (lambda (res)
                             (when continuation
                               (funcall continuation (list :kind :transcript-subscribed :result res))))
               :on-error (lambda (err)
                           (when (cl-side2:client-connected-p client)
                             (remhash sid (cl-endpoint-transcript-subs ep)))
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
        (when (> (gethash sid (cl-endpoint-transcript-subs ep) 0) 1)
          (decf (gethash sid (cl-endpoint-transcript-subs ep)))
          (return-from side2-transcript-unsubscribe t))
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
