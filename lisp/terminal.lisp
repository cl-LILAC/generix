(in-package #:generix.terminal)

;;; ---------------------------------------------------------------------------
;;; Native VT100/xterm-256color/truecolor + Kitty Keyboard PTY Terminal Widget
;;; Backed by C11 build/libgenerix_term.so for 0 B GC idle polling & painting.
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-type gx-term-paint-cfg
  (sb-alien:struct gx-term-paint-cfg-s
    (font       (sb-alien:unsigned 64))
    (font-bold  (sb-alien:unsigned 64))
    (draw-fn    (sb-alien:unsigned 64))
    (x          (sb-alien:signed 32))
    (y          (sb-alien:signed 32))
    (w          (sb-alien:signed 32))
    (h          (sb-alien:signed 32))
    (clip-x0    (sb-alien:signed 32))
    (clip-y0    (sb-alien:signed 32))
    (clip-x1    (sb-alien:signed 32))
    (clip-y1    (sb-alien:signed 32))
    (cell-w     (sb-alien:signed 32))
    (cell-h     (sb-alien:signed 32))
    (sel-active (sb-alien:signed 32))
    (sel-r0     (sb-alien:signed 32))
    (sel-c0     (sb-alien:signed 32))
    (sel-r1     (sb-alien:signed 32))
    (sel-c1     (sb-alien:signed 32))
    (flags      (sb-alien:unsigned 32))
    (fg         (sb-alien:unsigned 32))
    (bg         (sb-alien:unsigned 32))
    (cursor-bg  (sb-alien:unsigned 32))
    (sel-bg     (sb-alien:unsigned 32))
    (ansi       (sb-alien:array (sb-alien:unsigned 32) 16))))

(sb-alien:define-alien-routine ("generix_term_create" %term-create)
    sb-sys:system-area-pointer
  (cols sb-alien:int) (rows sb-alien:int))

(sb-alien:define-alien-routine ("generix_term_destroy" %term-destroy)
    sb-alien:void
  (term sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("generix_term_spawn" %term-spawn)
    sb-alien:int
  (term sb-sys:system-area-pointer)
  (argv sb-sys:system-area-pointer)
  (cwd sb-alien:c-string)
  (extra-env sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("generix_term_feed" %term-feed)
    sb-alien:void
  (term sb-sys:system-area-pointer)
  (data sb-sys:system-area-pointer)
  (len sb-alien:int))

(sb-alien:define-alien-routine ("generix_term_poll" %term-poll)
    sb-alien:int
  (term sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("generix_term_write" %term-write)
    sb-alien:int
  (term sb-sys:system-area-pointer)
  (data sb-sys:system-area-pointer)
  (len sb-alien:int))

(sb-alien:define-alien-routine ("generix_term_resize" %term-resize)
    sb-alien:void
  (term sb-sys:system-area-pointer)
  (cols sb-alien:int) (rows sb-alien:int))

(sb-alien:define-alien-routine ("generix_term_scroll" %term-scroll)
    sb-alien:int
  (term sb-sys:system-area-pointer) (delta sb-alien:int))

(sb-alien:define-alien-routine ("generix_term_scroll_to_bottom" %term-scroll-bottom)
    sb-alien:void
  (term sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("generix_term_clear" %term-clear)
    sb-alien:void
  (term sb-sys:system-area-pointer) (clear-sb sb-alien:int))

(sb-alien:define-alien-routine ("generix_term_signal" %term-signal)
    sb-alien:void
  (term sb-sys:system-area-pointer) (sig sb-alien:int))

(sb-alien:define-alien-routine ("generix_term_close_pty" %term-close-pty)
    sb-alien:void
  (term sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("generix_term_cols" %term-cols) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_rows" %term-rows) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_cursor_col" %term-cursor-col) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_cursor_row" %term-cursor-row) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_scroll_offset" %term-scroll-offset) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_scrollback_count" %term-sb-count) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_child_pid" %term-child-pid) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_child_alive" %term-child-alive) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_exit_code" %term-exit-code) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_modes" %term-modes) (sb-alien:unsigned 32)
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_kitty_flags" %term-kitty-flags) (sb-alien:unsigned 32)
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_osc133_exit_code" %term-osc133-exit) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_title" %term-title) sb-alien:c-string
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_cwd" %term-cwd) sb-alien:c-string
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_osc7502" %term-osc7502) sb-alien:c-string
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_remote_host" %term-remote-host) sb-alien:c-string
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_remote_p" %term-remote-p) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_probe_remote" %term-probe-remote) sb-alien:int
  (term sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("generix_term_remote_from_cmdline" %term-remote-from-cmdline) sb-alien:int
  (comm sb-alien:c-string)
  (cmdline sb-sys:system-area-pointer)
  (len sb-alien:int)
  (out sb-sys:system-area-pointer)
  (out-cap sb-alien:int))

(declaim (inline %term-cell-cp %term-cell-fg %term-cell-bg %term-cell-attrs))
(sb-alien:define-alien-routine ("generix_term_cell_cp" %term-cell-cp) (sb-alien:unsigned 32)
  (term sb-sys:system-area-pointer) (row sb-alien:int) (col sb-alien:int))
(sb-alien:define-alien-routine ("generix_term_cell_fg" %term-cell-fg) (sb-alien:unsigned 32)
  (term sb-sys:system-area-pointer) (row sb-alien:int) (col sb-alien:int))
(sb-alien:define-alien-routine ("generix_term_cell_bg" %term-cell-bg) (sb-alien:unsigned 32)
  (term sb-sys:system-area-pointer) (row sb-alien:int) (col sb-alien:int))
(sb-alien:define-alien-routine ("generix_term_cell_attrs" %term-cell-attrs) (sb-alien:unsigned 32)
  (term sb-sys:system-area-pointer) (row sb-alien:int) (col sb-alien:int))

(sb-alien:define-alien-routine ("generix_term_extract_text" %term-extract-text) sb-alien:int
  (term sb-sys:system-area-pointer)
  (r0 sb-alien:int) (c0 sb-alien:int) (r1 sb-alien:int) (c1 sb-alien:int)
  (out-buf sb-sys:system-area-pointer) (out-cap sb-alien:int))

(sb-alien:define-alien-routine ("generix_term_paint" %term-paint) sb-alien:void
  (term sb-sys:system-area-pointer)
  (bgra sb-sys:system-area-pointer)
  (canvas-w sb-alien:int) (canvas-h sb-alien:int)
  (cfg (* gx-term-paint-cfg)))

(sb-alien:define-alien-routine ("generix_term_dirty_row_count" %term-dirty-row-count) sb-alien:int
  (term sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("generix_term_row_dirty" %term-row-dirty) sb-alien:int
  (term sb-sys:system-area-pointer) (row sb-alien:int))

(defconstant +term-poll-dirty+  1)
(defconstant +term-poll-meta+   2)
(defconstant +term-poll-exited+ 4)

(defconstant +term-mode-decckm+         1)
(defconstant +term-mode-cursor-visible+ 2)
(defconstant +term-mode-alt-screen+     4)
(defconstant +term-mode-bracket-paste+  8)

(defvar *term-lib-loaded* nil)
(defvar *font-draw-clipped-addr* nil
  "Cached foreign address of generix_font_draw_clipped to avoid per-frame dlsym lookup.")
(defvar *glish-executable-override* nil
  "When non-NIL, overrides automatic discovery of the glish binary.")

(defun %font-draw-clipped-addr ()
  (or *font-draw-clipped-addr*
      (let ((addr (sb-sys:find-foreign-symbol-address "generix_font_draw_clipped")))
        (when (and addr (not (zerop addr)))
          (setf *font-draw-clipped-addr* addr)))))

(defun %candidate-term-lib-paths (path)
  (let* ((asd-dir (ignore-errors (asdf:system-source-directory :generix)))
         (rel (when asd-dir (merge-pathnames "build/libgenerix_term.so" asd-dir))))
    (remove nil (list path rel))))

(defun load-terminal-library (&optional (path "build/libgenerix_term.so"))
  "Load build/libgenerix_term.so if present. Returns T when available."
  (when *term-lib-loaded*
    (return-from load-terminal-library t))
  (dolist (cand (%candidate-term-lib-paths path))
    (let ((found (ignore-errors (probe-file cand))))
      (when found
        (handler-case
            (progn
              (sb-alien:load-shared-object (namestring (truename found)) :dont-save t)
              (setf *term-lib-loaded* t
                    *font-draw-clipped-addr* nil)
              (return-from load-terminal-library t))
          (error () nil)))))
  nil)

(defun terminal-library-available-p ()
  "Return T when build/libgenerix_term.so is loaded or loadable."
  (or *term-lib-loaded* (load-terminal-library)))

;;; ---------------------------------------------------------------------------
;;; Shell discovery: glish (Lisp Shell default) & system $SHELL
;;; ---------------------------------------------------------------------------

(defun %executable-file-p (path)
  (when (and path (plusp (length (namestring path))))
    (let ((found (ignore-errors (probe-file path))))
      (when found
        (handler-case
            (let ((st (sb-posix:stat (namestring found))))
              (and (not (sb-posix:s-isdir (sb-posix:stat-mode st)))
                   (not (zerop (logand #o111 (sb-posix:stat-mode st))))
                   (namestring (truename found))))
          (error () nil))))))

(defun %find-in-path (name)
  (let ((path-env (sb-ext:posix-getenv "PATH")))
    (when (and path-env (plusp (length path-env)))
      (loop with start = 0
            with len = (length path-env)
            while (<= start len)
            for colon = (position #\: path-env :start start)
            for dir = (subseq path-env start (or colon len))
            for cand = (when (plusp (length dir))
                         (format nil "~A/~A" (string-right-trim "/" dir) name))
            for hit = (and cand (%executable-file-p cand))
            when hit return hit
            do (if colon (setf start (1+ colon)) (return nil))))))

(defun find-glish-executable ()
  "Locate the glish (Generix Lisp Shell) executable, or return NIL if absent."
  (let* ((env-bin (sb-ext:posix-getenv "GENERIX_GLISH_BIN"))
         (asd-dir (ignore-errors (asdf:system-source-directory :generix)))
         (sibling (when asd-dir
                    (merge-pathnames "../glish/build/glish" asd-dir)))
         (home (or (sb-ext:posix-getenv "HOME") (namestring (user-homedir-pathname))))
         (home-repo (format nil "~A/Repos/lilac/glish/build/glish" (string-right-trim "/" home))))
    (or (and *glish-executable-override* (%executable-file-p *glish-executable-override*))
        (and env-bin (plusp (length env-bin)) (%executable-file-p env-bin))
        (%find-in-path "glish")
        (and sibling (%executable-file-p sibling))
        (%executable-file-p home-repo)
        (%executable-file-p "/usr/local/bin/glish")
        (%executable-file-p "/usr/bin/glish"))))

(defun default-system-shell ()
  "Return the user's preferred POSIX shell executable ($SHELL, /bin/bash, or /bin/sh)."
  (let ((env-sh (sb-ext:posix-getenv "SHELL")))
    (or (and env-sh (plusp (length env-sh)) (%executable-file-p env-sh))
        (%executable-file-p "/bin/bash")
        (%executable-file-p "/bin/sh")
        "/bin/sh")))

;;; ---------------------------------------------------------------------------
;;; Retained UI Terminal Widget (UI-TERMINAL-VIEW)
;;; ---------------------------------------------------------------------------

(defparameter *ansi-16-dark*
  #(#x1A1B26 #xF7768E #x9ECE6A #xE0AF68 #x7AA2F7 #xBB9AF7 #x7DCFFF #xC0CAF5
    #x565F89 #xFF899D #xB9F27C #xFFCC66 #x8DB8FF #xD4B8FF #xA4E8FF #xFFFFFF))

(defparameter *ansi-16-light*
  #(#x2B2823 #xB4362C #x2E6F40 #x946200 #x2557A7 #x7E3BA3 #x1A6B78 #x5C574F
    #x6F695F #xD14338 #x3B8A50 #xB87900 #x356EC9 #x9A4BC4 #x23899A #x1A1815))

(defun %theme-light-p (theme)
  (let* ((bg (theme-well-base theme))
         (r (ldb (byte 8 24) bg))
         (g (ldb (byte 8 16) bg))
         (b (ldb (byte 8 8) bg)))
    (> (+ (* 299 r) (* 587 g) (* 114 b)) 145000)))

(defun %rgba->rgb (rgba)
  (logand (ash rgba -8) #xFFFFFF))

;;; ---------------------------------------------------------------------------
;;; Zero-Alloc Typing Particle & Caret Juice Engine
;;; ---------------------------------------------------------------------------

(defconstant +term-juice-max-particles+ 48)
(defconstant +juice-role-accent+ 0)
(defconstant +juice-role-kw+     1)
(defconstant +juice-role-def+    2)
(defconstant +juice-role-ok+     3)
(defconstant +juice-role-err+    4)
(defconstant +juice-role-warn+   5)

(defstruct (term-juice-state (:conc-name %tj-))
  (count           0        :type fixnum)
  (rng             #x9E3779B9 :type (unsigned-byte 32))
  (last-tick       0        :type fixnum)
  (px              (make-array +term-juice-max-particles+ :element-type 'single-float :initial-element 0.0f0)
                   :type (simple-array single-float (48)))
  (py              (make-array +term-juice-max-particles+ :element-type 'single-float :initial-element 0.0f0)
                   :type (simple-array single-float (48)))
  (vx              (make-array +term-juice-max-particles+ :element-type 'single-float :initial-element 0.0f0)
                   :type (simple-array single-float (48)))
  (vy              (make-array +term-juice-max-particles+ :element-type 'single-float :initial-element 0.0f0)
                   :type (simple-array single-float (48)))
  (life            (make-array +term-juice-max-particles+ :element-type 'single-float :initial-element 0.0f0)
                   :type (simple-array single-float (48)))
  (max-life        (make-array +term-juice-max-particles+ :element-type 'single-float :initial-element 0.25f0)
                   :type (simple-array single-float (48)))
  (size            (make-array +term-juice-max-particles+ :element-type 'single-float :initial-element 2.0f0)
                   :type (simple-array single-float (48)))
  (role            (make-array +term-juice-max-particles+ :element-type 'fixnum :initial-element 0)
                   :type (simple-array fixnum (48)))
  (shape           (make-array +term-juice-max-particles+ :element-type '(unsigned-byte 8) :initial-element 0)
                   :type (simple-array (unsigned-byte 8) (48)))
  (comet-x         0.0f0    :type single-float)
  (comet-y         0.0f0    :type single-float)
  (comet-alpha     0.0f0    :type single-float)
  (flash-alpha     0.0f0    :type single-float)
  (flash-role      3        :type fixnum)
  (awaiting-exit-p nil))

(defun terminal-typing-juice-mode ()
  "Return the active terminal typing juice level (:OFF, :SUBTLE, or :ARCADE)."
  (let ((desc (find-setting :terminal-typing-juice)))
    (if desc
        (let ((val (setting-value :terminal-typing-juice)))
          (if (member val '(:off :subtle :arcade)) val :subtle))
        :subtle)))

(defun %juice-now-tick ()
  (the fixnum (ldb (byte 60 0) (get-internal-real-time))))

(defun %juice-rand-u32 (j)
  (let ((x (%tj-rng j)))
    (declare (type (unsigned-byte 32) x))
    (setf x (logand #xFFFFFFFF (logxor x (logand #xFFFFFFFF (ash x 13)))))
    (setf x (logand #xFFFFFFFF (logxor x (ash x -17))))
    (setf x (logand #xFFFFFFFF (logxor x (logand #xFFFFFFFF (ash x 5)))))
    (when (zerop x) (setf x #xA341316C))
    (setf (%tj-rng j) x)
    x))

(defun %juice-rand-unit (j)
  "Return a pseudo-random single-float in [0.0, 1.0) with 0 B allocation."
  (* (float (logand (%juice-rand-u32 j) #xFFFF) 1.0f0) #.(/ 1.0f0 65536.0f0)))

(defun %juice-spawn-particle (j x y vx vy max-life size role shape)
  (declare (type single-float x y vx vy max-life size)
           (type fixnum role)
           (type (unsigned-byte 8) shape))
  (let* ((cnt (%tj-count j))
         (idx (if (< cnt +term-juice-max-particles+)
                  (progn (setf (%tj-count j) (1+ cnt)) cnt)
                  (mod (%juice-rand-u32 j) +term-juice-max-particles+))))
    (declare (type fixnum cnt idx))
    (setf (aref (%tj-px j) idx) x
          (aref (%tj-py j) idx) y
          (aref (%tj-vx j) idx) vx
          (aref (%tj-vy j) idx) vy
          (aref (%tj-life j) idx) max-life
          (aref (%tj-max-life j) idx) max-life
          (aref (%tj-size j) idx) size
          (aref (%tj-role j) idx) role
          (aref (%tj-shape j) idx) shape)))

(defun %juice-caret-local-xy (view)
  "Return logical (CX, CY) of VIEW's current terminal caret cell center relative to VIEW's top-left."
  (let* ((h (terminal-handle view))
         (col (if h (%term-cursor-col h) 0))
         (row (if h (%term-cursor-row h) 0))
         (sfp (%term-scale-fp view)))
    (if (> sfp +canvas-scale-fp-one+)
        (let ((cw (%term-phys-cell-w view))
              (ch (%term-phys-cell-h view))
              (inv (/ #.(float +canvas-scale-fp-one+ 1.0f0) (float sfp 1.0f0))))
          (values (+ 4.0f0 (* (float (+ (* col cw) (ash cw -1)) 1.0f0) inv))
                  (+ 4.0f0 (* (float (+ (* row ch) (ash ch -1)) 1.0f0) inv))))
        (let ((cw (%term-cell-w view))
              (ch (%term-cell-h view)))
          (values (float (+ 4 (* col cw) (ash cw -1)) 1.0f0)
                  (float (+ 4 (* row ch) (ash ch -1)) 1.0f0))))))

(defun terminal-juice-active-p (view)
  "Return T when VIEW currently has active typing particles, caret comet, or status pulse."
  (let ((j (%term-juice view)))
    (and j
         (or (plusp (%tj-count j))
             (> (%tj-comet-alpha j) 0.01f0)
             (> (%tj-flash-alpha j) 0.01f0)))))

(defun terminal-juice-particle-count (view)
  "Return the number of currently active typing particles on VIEW."
  (let ((j (%term-juice view)))
    (if j (%tj-count j) 0)))

(defun terminal-juice-clear (view)
  "Immediately clear all active typing particles and pulses on VIEW."
  (let ((j (%term-juice view)))
    (when j
      (setf (%tj-count j) 0
            (%tj-comet-alpha j) 0.0f0
            (%tj-flash-alpha j) 0.0f0
            (%tj-awaiting-exit-p j) nil)))
  nil)

(defun terminal-juice-burst (view &optional (kind :key) x y)
  "Spawn a typing particle burst of KIND (:KEY, :ENTER, :TAB, :LAMBDA, :DELETE, :OK, :ERR) on VIEW.
Optional X and Y override the caret anchor in VIEW-local logical coordinates.
Respects :TERMINAL-TYPING-JUICE (:OFF disables spawning) and disables particles during --minimal
or monochrome themes. Allocates 0 B."
  (let ((mode (terminal-typing-juice-mode))
        (j (%term-juice view)))
    (when (or (null j)
              (eq mode :off)
              generix.theme:*minimal-session-p*
              (mono-theme-p (active-theme)))
      (return-from terminal-juice-burst nil))
    (let ((arcade-p (eq mode :arcade)))
      (multiple-value-bind (cx cy)
          (if (and x y)
              (values (float x 1.0f0) (float y 1.0f0))
              (%juice-caret-local-xy view))
        (declare (type single-float cx cy))
        (setf (%tj-last-tick j) (%juice-now-tick))
        (case kind
          (:ok
           (setf (%tj-flash-alpha j) (if arcade-p 0.85f0 0.55f0)
                 (%tj-flash-role j) +juice-role-ok+))
          (:err
           (setf (%tj-flash-alpha j) (if arcade-p 0.90f0 0.65f0)
                 (%tj-flash-role j) +juice-role-err+))
          (:enter
           (setf (%tj-awaiting-exit-p j) t)
           (let ((n (if arcade-p 10 5)))
             (dotimes (i n)
               (let* ((u (%juice-rand-unit j))
                      (vx (* (- u 0.5f0) (if arcade-p 170.0f0 110.0f0)))
                      (vy (- -25.0f0 (* (%juice-rand-unit j) (if arcade-p 85.0f0 55.0f0))))
                      (ml (+ 0.20f0 (* (%juice-rand-unit j) 0.16f0)))
                      (sz (if arcade-p (+ 2.0f0 (* (%juice-rand-unit j) 1.6f0)) 2.0f0))
                      (role (if (evenp i) +juice-role-ok+ +juice-role-accent+))
                      (shape (if (and arcade-p (zerop (mod i 3))) 2 0)))
                 (%juice-spawn-particle j cx cy vx vy ml sz role shape)))))
          ((:tab :lambda)
           (let ((n (if arcade-p 8 4))
                 (primary (if (eq kind :lambda) +juice-role-def+ +juice-role-accent+)))
             (dotimes (i n)
               (let* ((vx (+ 25.0f0 (* (%juice-rand-unit j) (if arcade-p 130.0f0 85.0f0))))
                      (vy (* (- (%juice-rand-unit j) 0.5f0) 65.0f0))
                      (ml (+ 0.18f0 (* (%juice-rand-unit j) 0.14f0)))
                      (sz (if arcade-p 2.5f0 2.0f0))
                      (role (if (evenp i) primary +juice-role-kw+))
                      (shape (if (eq kind :lambda) 1 2)))
                 (%juice-spawn-particle j cx cy vx vy ml sz role shape)))))
          (:delete
           (let ((n (if arcade-p 5 2)))
             (dotimes (i n)
               (let* ((vx (* (- (%juice-rand-unit j) 0.5f0) 55.0f0))
                      (vy (+ 18.0f0 (* (%juice-rand-unit j) 45.0f0)))
                      (ml (+ 0.16f0 (* (%juice-rand-unit j) 0.12f0)))
                      (sz 2.0f0))
                 (%juice-spawn-particle j cx cy vx vy ml sz +juice-role-warn+ 0)))))
          (otherwise
           ;; :key — crisp subtle sparks rising gently from the caret
           (let ((n (if arcade-p 5 3)))
             (dotimes (i n)
               (let* ((vx (* (- (%juice-rand-unit j) 0.5f0) (if arcade-p 115.0f0 72.0f0)))
                      (vy (- -22.0f0 (* (%juice-rand-unit j) (if arcade-p 75.0f0 48.0f0))))
                      (ml (+ 0.16f0 (* (%juice-rand-unit j) 0.14f0)))
                      (sz (if arcade-p (+ 1.6f0 (* (%juice-rand-unit j) 1.4f0)) 2.0f0))
                      (role (if (evenp i) +juice-role-accent+ +juice-role-kw+))
                      (shape (if (and arcade-p (oddp i)) 1 0)))
                 (%juice-spawn-particle j cx cy vx vy ml sz role shape))))
           (when arcade-p
             (setf (%tj-comet-x j) cx
                   (%tj-comet-y j) cy
                   (%tj-comet-alpha j) 0.55f0))))
        (ui-invalidate view)
        t))))

(defun terminal-juice-step (view &optional dt-seconds)
  "Advance VIEW's typing particle physics by DT-SECONDS (or real elapsed time).
Returns T when any particle/pulse remains active or just finished (needing a repaint). Allocates 0 B."
  (let ((j (%term-juice view)))
    (unless (and j (or (plusp (%tj-count j))
                       (> (%tj-comet-alpha j) 0.01f0)
                       (> (%tj-flash-alpha j) 0.01f0)))
      (return-from terminal-juice-step nil))
    (let* ((now (%juice-now-tick))
           (prev (%tj-last-tick j))
           (dt (if dt-seconds
                   (float dt-seconds 1.0f0)
                   (let ((delta (- now prev)))
                     (if (plusp delta)
                         (min 0.05f0 (/ (float delta 1.0f0)
                                        #.(float internal-time-units-per-second 1.0f0)))
                         0.0f0)))))
      (declare (type single-float dt))
      (setf (%tj-last-tick j) now)
      (when (<= dt 0.0001f0)
        (return-from terminal-juice-step t))
      (let ((px (%tj-px j))
            (py (%tj-py j))
            (vx (%tj-vx j))
            (vy (%tj-vy j))
            (life (%tj-life j))
            (ml (%tj-max-life j))
            (sz (%tj-size j))
            (role (%tj-role j))
            (shape (%tj-shape j))
            (cnt (%tj-count j))
            (gravity (* 195.0f0 dt))
            (drag (max 0.70f0 (- 1.0f0 (* 2.4f0 dt))))
            (i 0))
        (declare (type fixnum cnt i) (type single-float gravity drag))
        (loop while (< i cnt) do
          (let ((rem (- (aref life i) dt)))
            (declare (type single-float rem))
            (if (<= rem 0.0f0)
                (let ((last (1- cnt)))
                  (when (< i last)
                    (setf (aref px i) (aref px last)
                          (aref py i) (aref py last)
                          (aref vx i) (aref vx last)
                          (aref vy i) (aref vy last)
                          (aref life i) (aref life last)
                          (aref ml i) (aref ml last)
                          (aref sz i) (aref sz last)
                          (aref role i) (aref role last)
                          (aref shape i) (aref shape last)))
                  (decf cnt))
                (let ((nvx (* (aref vx i) drag))
                      (nvy (+ (* (aref vy i) drag) gravity)))
                  (declare (type single-float nvx nvy))
                  (setf (aref life i) rem
                        (aref vx i) nvx
                        (aref vy i) nvy
                        (aref px i) (+ (aref px i) (* nvx dt))
                        (aref py i) (+ (aref py i) (* nvy dt)))
                  (incf i)))))
        (setf (%tj-count j) cnt))
      (when (> (%tj-comet-alpha j) 0.01f0)
        (let ((na (- (%tj-comet-alpha j) (* 3.2f0 dt))))
          (setf (%tj-comet-alpha j) (if (> na 0.01f0) na 0.0f0))))
      (when (> (%tj-flash-alpha j) 0.01f0)
        (let ((na (- (%tj-flash-alpha j) (* 2.6f0 dt))))
          (setf (%tj-flash-alpha j) (if (> na 0.01f0) na 0.0f0))))
      t)))

(defun %juice-role-rgba (theme role-id alpha-ratio)
  (declare (type fixnum role-id) (type single-float alpha-ratio))
  (let ((base (case role-id
                (0 (theme-semantic-fg theme :accent :surface :well))
                (1 (theme-semantic-fg theme :kw :surface :well))
                (2 (theme-semantic-fg theme :def :surface :well))
                (3 (theme-semantic-fg theme :ok :surface :well))
                (4 (theme-semantic-fg theme :err :surface :well))
                (otherwise (theme-semantic-fg theme :warn :surface :well)))))
    (logior (logand (mix-rgba (theme-well-base theme) base alpha-ratio) #xFFFFFF00)
            #xFF)))

(defun %juice-render (view canvas theme x y w h)
  "Render active typing particles, comet echo, and OSC 133;D status pulse with 0 B allocation."
  (let ((j (%term-juice view)))
    (when (and j (> w 8) (> h 8) (terminal-juice-active-p view))
      (with-widget-clip (canvas (+ x 4) (+ y 4) (- w 8) (- h 8))
        ;; Subtle bottom border micro-pulse on command completion (OSC 133;D)
        (let ((fa (%tj-flash-alpha j)))
          (when (> fa 0.01f0)
            (let ((col (%juice-role-rgba theme (%tj-flash-role j) (* 0.55f0 fa))))
              (canvas-fill-rect canvas (+ x 4) (- (+ y h) 6) (- w 8) 2 col))))
        ;; Optional caret comet echo (:arcade mode)
        (let ((ca (%tj-comet-alpha j)))
          (when (> ca 0.01f0)
            (let* ((sfp (%term-scale-fp view))
                   (cw (if (> sfp +canvas-scale-fp-one+)
                           (max 1 (round (* (%term-phys-cell-w view) +canvas-scale-fp-one+) sfp))
                           (%term-cell-w view)))
                   (ch (if (> sfp +canvas-scale-fp-one+)
                           (max 1 (round (* (%term-phys-cell-h view) +canvas-scale-fp-one+) sfp))
                           (%term-cell-h view)))
                   (cx (+ x (truncate (%tj-comet-x j)) (- (ash cw -1))))
                   (cy (+ y (truncate (%tj-comet-y j)) (- (ash ch -1))))
                   (col (%juice-role-rgba theme +juice-role-accent+ (* 0.35f0 ca))))
              (canvas-fill-rect canvas cx cy cw ch col))))
        ;; Active spark / ink motes
        (let ((cnt (%tj-count j))
              (px (%tj-px j))
              (py (%tj-py j))
              (life (%tj-life j))
              (ml (%tj-max-life j))
              (sz (%tj-size j))
              (role (%tj-role j))
              (shape (%tj-shape j)))
          (dotimes (i cnt)
            (let* ((ratio (max 0.0f0 (min 1.0f0 (/ (aref life i) (max 0.001f0 (aref ml i))))))
                   (col (%juice-role-rgba theme (aref role i) (* 0.90f0 ratio)))
                   (sx (+ x (truncate (aref px i))))
                   (sy (+ y (truncate (aref py i))))
                   (s (max 1 (truncate (* (aref sz i) (+ 0.45f0 (* 0.55f0 ratio))))))
                   (sh (aref shape i)))
              (cond
                ((= sh 1) (canvas-fill-disc canvas sx sy (max 1 (ash s -1)) col))
                ((= sh 2) (canvas-fill-rect canvas sx sy (+ s 3) (max 1 (ash s -1)) col))
                (t        (canvas-fill-rect canvas sx sy s s col))))))))))

(defclass ui-terminal-view (ui-node)
  ((handle       :initform nil :accessor terminal-handle)
   (paint-cfg    :initform nil :accessor %term-paint-cfg)
   (juice        :initform (make-term-juice-state) :accessor %term-juice)
   (font-size    :initarg :font-size :initform 13 :accessor terminal-font-size)
   (font-spec    :initform :mono :accessor %term-font-spec)
   (bold-spec    :initform :mono-bold :accessor %term-bold-spec)
   (cell-w       :initform 8 :accessor %term-cell-w)
   (cell-h       :initform 17 :accessor %term-cell-h)
   (scale-fp     :initform +canvas-scale-fp-one+ :accessor %term-scale-fp)
   (phys-cell-w  :initform 8 :accessor %term-phys-cell-w)
   (phys-cell-h  :initform 17 :accessor %term-phys-cell-h)
   (metrics-font :initform :unset :accessor %term-metrics-font)
   (metrics-sfp  :initform 0 :accessor %term-metrics-sfp)
   (metrics-px   :initform 0 :accessor %term-metrics-px)
   (sel-active   :initform nil :accessor %term-sel-active)
   (sel-dragging :initform nil :accessor %term-sel-dragging)
   (sel-r0       :initform 0 :accessor %term-sel-r0)
   (sel-c0       :initform 0 :accessor %term-sel-c0)
   (sel-r1       :initform 0 :accessor %term-sel-r1)
   (sel-c1       :initform 0 :accessor %term-sel-c1)
   (on-meta      :initarg :on-meta :initform nil :accessor terminal-on-meta)
   (on-exit      :initarg :on-exit :initform nil :accessor terminal-on-exit)
   (on-zoom      :initarg :on-zoom :initform nil :accessor terminal-on-zoom)
   (on-open-path :initarg :on-open-path :initform nil :accessor terminal-on-open-path)
   (on-resize    :initarg :on-resize :initform nil :accessor %term-on-resize)
   (label-prefix :initarg :label-prefix :initform "Terminal" :accessor %term-label-prefix)
   (ansi-rgb-cache :initform (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
                   :reader %term-ansi-rgb-cache)
   (ansi-cache-gen :initform -1 :accessor %term-ansi-cache-gen)
   (last-cur-row   :initform -1 :accessor %term-last-cur-row)
   (has-painted-p  :initform nil :accessor %term-has-painted-p)
   (remote-host    :initform nil :accessor %term-remote-cache)
   (remote-hue     :initform nil :accessor %term-remote-hue)
   (remote-accent  :initform 0 :accessor %term-remote-accent)
   (remote-accent-gen :initform -1 :accessor %term-remote-accent-gen))
  (:default-initargs :focusable-p t :weight 1 :min-w 120 :min-h 64)
  (:documentation "Native VT100/xterm/Kitty-keyboard PTY terminal emulator widget."))

(defun terminal-dirty-row-count (view)
  "Return the number of dirty rows currently pending repaint in VIEW's C terminal grid (0 B GC)."
  (let ((h (terminal-handle view)))
    (if h (%term-dirty-row-count h) 0)))

(defun %invalidate-dirty-term-rows (view)
  "Invalidate only the tight vertical pixel band covering VIEW's dirty terminal rows (0 B GC).
Falls back to full widget invalidation before the first paint, on theme change, or when > half
the screen is dirty."
  (let ((h (terminal-handle view)))
    (unless (and h
                 (%term-has-painted-p view)
                 (not (terminal-juice-active-p view))
                 (= (%term-ansi-cache-gen view) (theme-generation))
                 (> (ui-h view) 16))
      (return-from %invalidate-dirty-term-rows (ui-invalidate view)))
    (let* ((rows (%term-rows h))
           (dirty-n (%term-dirty-row-count h))
           (cur-r (%term-cursor-row h))
           (prev-r (%term-last-cur-row view)))
      (declare (type fixnum rows dirty-n cur-r prev-r))
      (when (or (<= rows 0) (>= dirty-n (max 2 (ash rows -1))))
        (return-from %invalidate-dirty-term-rows (ui-invalidate view)))
      (let ((min-r rows)
            (max-r -1))
        (declare (type fixnum min-r max-r))
        (dotimes (r rows)
          (unless (zerop (%term-row-dirty h r))
            (when (< r min-r) (setf min-r r))
            (when (> r max-r) (setf max-r r))))
        (when (and (>= prev-r 0) (< prev-r rows) (/= prev-r cur-r))
          (when (< prev-r min-r) (setf min-r prev-r))
          (when (> prev-r max-r) (setf max-r prev-r)))
        (when (and (>= cur-r 0) (< cur-r rows) (or (< max-r 0) (/= prev-r cur-r)))
          (when (< cur-r min-r) (setf min-r cur-r))
          (when (> cur-r max-r) (setf max-r cur-r)))
        (if (or (< max-r 0) (> min-r max-r))
            (ui-invalidate view)
            (let* ((sfp (%term-scale-fp view))
                   (ch (max 1 (%term-cell-h view)))
                   (top (if (> sfp +canvas-scale-fp-one+)
                            (max 0 (+ 3 (floor (* min-r (%term-phys-cell-h view) +canvas-scale-fp-one+) sfp)))
                            (max 0 (+ 4 (* min-r ch)))))
                   (bot (if (> sfp +canvas-scale-fp-one+)
                            (min (ui-h view)
                                 (+ 6 (ceiling (* (1+ max-r) (%term-phys-cell-h view) +canvas-scale-fp-one+) sfp)))
                            (min (ui-h view) (+ 5 (* (1+ max-r) ch))))))
              (ui-invalidate view :top top :bottom (max (1+ top) bot))))))))

(defun %term-theme-ansi-rgb (view theme)
  "Return VIEW's cached 16-element 24-bit #xRRGGBB ANSI palette synced to THEME (0 B steady state)."
  (let* ((tgen (theme-generation))
         (cache (%term-ansi-rgb-cache view)))
    (unless (= tgen (%term-ansi-cache-gen view))
      (let ((src (theme-ansi-palette theme)))
        (dotimes (i 16)
          (setf (aref cache i) (logand (ash (the (unsigned-byte 32) (svref src i)) -8) #xFFFFFF))))
      (setf (%term-ansi-cache-gen view) tgen))
    cache))

(setf (documentation 'terminal-handle 'function)
      "Return the foreign C gx_term_t handle backing a UI-TERMINAL-VIEW."
      (documentation 'terminal-font-size 'function)
      "Return the logical monospace pixel font size (9..28) of a UI-TERMINAL-VIEW."
      (documentation 'terminal-on-meta 'function)
      "Return the callback invoked when OSC metadata changes on a UI-TERMINAL-VIEW."
      (documentation 'terminal-on-exit 'function)
      "Return the callback invoked when a UI-TERMINAL-VIEW's child process exits."
      (documentation 'terminal-on-zoom 'function)
      "Return the callback invoked when a UI-TERMINAL-VIEW's font size changes."
      (documentation 'terminal-on-open-path 'function)
      "Return the callback invoked on Ctrl+click of a file:line token in a UI-TERMINAL-VIEW.")

(defun %ensure-term-font-specs (view)
  "Keep VIEW's cached font-spec and bold-spec in sync with its clamped font-size (0 B when unchanged)."
  (let ((px (max 9 (min 28 (round (terminal-font-size view))))))
    (unless (= px (%term-metrics-px view))
      (setf (terminal-font-size view) px
            (%term-font-spec view) (if (= px 13) :mono (cons :mono px))
            (%term-bold-spec view) (if (= px 13) :mono-bold (cons :mono-bold px))))
    px))

(defun %resolve-term-fonts (view sfp)
  "Return (VALUES f-reg f-bld) for VIEW at 16.16 scale factor SFP with 0 B allocation on cache hit."
  (let* ((px (%ensure-term-font-specs view))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (f-reg (if hi-p
                    (scaled-font-handle (%term-font-spec view) sfp)
                    (mono-font-handle px :bold-p nil)))
         (f-bld (or (if hi-p
                        (scaled-font-handle (%term-bold-spec view) sfp)
                        (mono-font-handle px :bold-p t))
                    f-reg)))
    (values f-reg f-bld)))

(defun %term-detect-scale-fp (view)
  "Return the active 16.16 display scale-fp for VIEW from its window/canvas, or its last known scale-fp."
  (let* ((root (ui-root-of view))
         (win (and root (generix.ui::root-window root)))
         (canvas (and win (native-window-canvas win))))
    (cond
      (canvas (canvas-scale-fp canvas))
      ((and win (slot-boundp win 'generix.windows::scale-fp))
       (max +canvas-scale-fp-one+ (generix.windows::%native-window-scale-fp win)))
      (t (max +canvas-scale-fp-one+ (%term-scale-fp view))))))

(defun %term-interior-physical-bounds (x y w h sfp)
  "Compute physical pixel interior bounds (VALUES ix0 iy0 ix1 iy1 iw ih) matching canvas-fill-rect 4px inset."
  (declare (type fixnum x y w h) (type (unsigned-byte 32) sfp))
  (let* ((hi-p (> sfp +canvas-scale-fp-one+))
         (ix0 (if hi-p (canvas-scale-px (+ x 4) sfp) (+ x 4)))
         (iy0 (if hi-p (canvas-scale-px (+ y 4) sfp) (+ y 4)))
         (ix1 (if hi-p (canvas-scale-px (+ x w -4) sfp) (+ x w -4)))
         (iy1 (if hi-p (canvas-scale-px (+ y h -4) sfp) (+ y h -4))))
    (values ix0 iy0 ix1 iy1 (max 0 (- ix1 ix0)) (max 0 (- iy1 iy0)))))

(defun %sync-term-metrics (view &optional scale-fp font-handle)
  "Synchronize VIEW's logical and physical cell metrics for SCALE-FP and FONT-HANDLE.
Uses the actual FreeType metrics of the rendered handle so cell dimensions match painted glyphs.
Allocates 0 B when font size, scale factor, and font handle are unchanged."
  (let* ((px (%ensure-term-font-specs view))
         (sfp (let ((cand (or scale-fp (%term-scale-fp view))))
                (if (> cand +canvas-scale-fp-one+) cand +canvas-scale-fp-one+)))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (f-reg (or font-handle
                    (if hi-p
                        (scaled-font-handle (%term-font-spec view) sfp)
                        (mono-font-handle px :bold-p nil)))))
    (when (and (= px (%term-metrics-px view))
               (= sfp (%term-metrics-sfp view))
               (eq f-reg (%term-metrics-font view)))
      (return-from %sync-term-metrics
        (values (%term-phys-cell-w view) (%term-phys-cell-h view))))
    (multiple-value-bind (lcw lch) (font-metrics :font (%term-font-spec view))
      (let* ((base-cw (max 5 lcw))
             (base-ch (max (+ px 3) lch))
             (pcw base-cw)
             (pch base-ch))
        (if hi-p
            (if (and f-reg (generix.canvas::%font-metrics-available-p))
                (sb-alien:with-alien ((fcw sb-alien:int 0)
                                      (fch sb-alien:int 0)
                                      (fasc sb-alien:int 0))
                  (generix.canvas::%ft-metrics f-reg
                                               (sb-alien:addr fcw)
                                               (sb-alien:addr fch)
                                               (sb-alien:addr fasc))
                  (setf pcw (max 5 fcw)
                        pch (max (+ (canvas-scale-px px sfp) 3) fch)))
                (setf pcw (max 5 (canvas-scale-px base-cw sfp))
                      pch (max 8 (canvas-scale-px base-ch sfp))))
            (when (and f-reg (generix.canvas::%font-metrics-available-p))
              (sb-alien:with-alien ((fcw sb-alien:int 0)
                                    (fch sb-alien:int 0)
                                    (fasc sb-alien:int 0))
                (generix.canvas::%ft-metrics f-reg
                                             (sb-alien:addr fcw)
                                             (sb-alien:addr fch)
                                             (sb-alien:addr fasc))
                (setf pcw (max 5 fcw)
                      pch (max (+ px 3) fch)
                      base-cw pcw
                      base-ch pch))))
        (setf (%term-cell-w view) base-cw
              (%term-cell-h view) base-ch
              (%term-scale-fp view) sfp
              (%term-phys-cell-w view) pcw
              (%term-phys-cell-h view) pch
              (%term-metrics-px view) px
              (%term-metrics-sfp view) sfp
              (%term-metrics-font view) f-reg)
        (values pcw pch)))))

(defmethod initialize-instance :after ((view ui-terminal-view) &key (cols 80) (rows 24))
  (%sync-term-metrics view)
  (when (terminal-library-available-p)
    (let ((h (%term-create cols rows)))
      (unless (sb-sys:sap= h (sb-sys:int-sap 0))
        (setf (terminal-handle view) h
              (%term-paint-cfg view) (sb-alien:make-alien gx-term-paint-cfg))))))

(defun terminal-destroy (view)
  "Release C emulator resources and terminate any running child PTY."
  (let ((h (terminal-handle view)))
    (when h
      (setf (terminal-handle view) nil)
      (%term-destroy h)))
  (let ((cfg (%term-paint-cfg view)))
    (when cfg
      (setf (%term-paint-cfg view) nil)
      (sb-alien:free-alien cfg)))
  t)

(defun %make-c-string-array (strings)
  "Allocate a NULL-terminated array of C strings. Caller frees with %free-c-string-array."
  (let* ((n (length strings))
         (arr (sb-alien:make-alien (* sb-alien:char) (1+ n)))
         (bufs nil))
    (loop for s in strings for i from 0 do
      (let* ((octets (sb-ext:string-to-octets s :external-format :utf-8 :null-terminate t))
             (buf (sb-alien:make-alien sb-alien:char (length octets))))
        (dotimes (k (length octets))
          (setf (sb-alien:deref buf k)
                (let ((v (aref octets k))) (if (>= v 128) (- v 256) v))))
        (push buf bufs)
        (setf (sb-alien:deref arr i) buf)))
    (setf (sb-alien:deref arr n) (sb-alien:sap-alien (sb-sys:int-sap 0) (* sb-alien:char)))
    (values arr bufs)))

(defun %free-c-string-array (arr bufs)
  (dolist (b bufs) (sb-alien:free-alien b))
  (when arr (sb-alien:free-alien arr)))

(defun terminal-spawn (view argv &key cwd extra-env)
  "Spawn ARGV (list of strings, first is executable) inside VIEW's PTY, without the
desktop's own settings (see GENERIX.ASYNC:DESKTOP-ONLY-SETTINGS). EXTRA-ENV lists
NAME=value strings to set for it. Returns child PID (> 0) or NIL on failure."
  (let ((h (terminal-handle view)))
    (unless (and h (consp argv) (stringp (first argv)))
      (return-from terminal-spawn nil))
    (multiple-value-bind (c-argv argv-bufs)
        (%make-c-string-array
         (let ((names (generix.async:desktop-only-settings :keep extra-env)))
           ;; env(1) replaces itself with the program, so the PID stays the child's.
           (if names
               (append '("/usr/bin/env") (loop for name in names collect "-u" collect name) argv)
               argv)))
      (multiple-value-bind (c-env env-bufs)
          (if extra-env (%make-c-string-array extra-env) (values nil nil))
        (unwind-protect
             (let ((pid (%term-spawn h
                                     (sb-alien:alien-sap c-argv)
                                     (or cwd "")
                                     (if c-env (sb-alien:alien-sap c-env) (sb-sys:int-sap 0)))))
               (when (> pid 0)
                 (ui-invalidate view)
                 pid))
          (%free-c-string-array c-env env-bufs)
          (%free-c-string-array c-argv argv-bufs))))))

;;; Each remote host gets one of six hues from the theme's ANSI palette, chosen by
;;; a stable hash of its name, so a host keeps its color across tabs and sessions.

(defparameter *remote-hue-ansi-slots* #(1 3 4 5 6 2)
  "ANSI palette indices (red, yellow, blue, magenta, cyan, green) used as remote-host hues.")

(defun %host-hue (host)
  "Map HOST, case-insensitively, to a stable index into *REMOTE-HUE-ANSI-SLOTS* (xor-folded FNV-1a)."
  (let ((h #x811C9DC5))
    (declare (type (unsigned-byte 32) h))
    (loop for ch across host
          do (setf h (logand #xFFFFFFFF
                             (* (logxor h (logand #xFF (char-code (char-downcase ch))))
                                #x01000193))))
    (mod (logxor h (ash h -16)) (length *remote-hue-ansi-slots*))))

(defun %hue-accent (theme hue)
  "Resolve remote-host HUE against THEME, falling back to the well ink when the palette
entry would not stand out from the terminal background (monochrome themes)."
  (let* ((color (svref (theme-ansi-palette theme) (svref *remote-hue-ansi-slots* hue)))
         (ground (theme-well-base theme))
         (l1 (rgba-relative-luminance color))
         (l2 (rgba-relative-luminance ground)))
    (if (>= (/ (+ (max l1 l2) 0.05f0) (+ (min l1 l2) 0.05f0)) 2.2f0)
        color
        (theme-well-fg theme))))

(defun terminal-host-accent (theme host)
  "Return the RGBA accent color that marks remote HOST (a string) under THEME.
The same host name always gets the same one of six theme hues."
  (%hue-accent theme (%host-hue host)))

(defun terminal-remote-accent (view theme)
  "Return the RGBA accent color for the remote host VIEW is on under THEME, or NIL while
VIEW's shell is local. Cached per theme generation, so render methods may call it freely."
  (let ((hue (%term-remote-hue view)))
    (when hue
      (let ((gen (theme-generation)))
        (unless (= gen (%term-remote-accent-gen view))
          (setf (%term-remote-accent view) (%hue-accent theme hue)
                (%term-remote-accent-gen view) gen)))
      (%term-remote-accent view))))

(defun %sync-term-remote (view h)
  "Copy the emulator's remote host into VIEW's cache. Allocates only when the host changes
or a remote session reports new metadata; a local terminal costs one foreign call."
  (let ((old (%term-remote-cache view)))
    (if (zerop (%term-remote-p h))
        (when old
          (setf (%term-remote-cache view) nil
                (%term-remote-hue view) nil)
          (ui-invalidate view))
        (let ((host (%term-remote-host h)))
          (unless (equal host old)
            (setf (%term-remote-cache view) host
                  (%term-remote-hue view) (%host-hue host)
                  (%term-remote-accent-gen view) -1)
            (ui-invalidate view))))))

(defun terminal-feed (view text-or-octets)
  "Feed raw VT/UTF-8 string or octet vector directly into VIEW's emulator."
  (let ((h (terminal-handle view)))
    (when h
      (let ((octets (if (stringp text-or-octets)
                        (sb-ext:string-to-octets text-or-octets :external-format :utf-8)
                        text-or-octets)))
        (when (plusp (length octets))
          (sb-sys:with-pinned-objects (octets)
            (%term-feed h (sb-sys:vector-sap octets) (length octets)))
          (%sync-term-remote view h)
          (%invalidate-dirty-term-rows view))))))

(defun terminal-write-string (view text)
  "Write UTF-8 TEXT to VIEW's PTY master fd."
  (let ((h (terminal-handle view)))
    (when (and h (stringp text) (plusp (length text)))
      (let ((octets (sb-ext:string-to-octets text :external-format :utf-8)))
        (sb-sys:with-pinned-objects (octets)
          (%term-write h (sb-sys:vector-sap octets) (length octets)))))))

(defun %terminal-write-octets (view octets)
  (let ((h (terminal-handle view)))
    (when (and h (plusp (length octets)))
      (sb-sys:with-pinned-objects (octets)
        (%term-write h (sb-sys:vector-sap octets) (length octets))))))

(defun terminal-poll (view)
  "Drain PTY output, child status, and any active typing particles.
Allocates 0 bytes when idle. Returns T when the terminal changed."
  (let ((h (terminal-handle view))
        (changed nil))
    (when h
      (let ((flags (%term-poll h)))
        (unless (zerop flags)
          (setf changed t)
          (when (logtest flags +term-poll-dirty+)
            (%invalidate-dirty-term-rows view))
          (when (logtest flags +term-poll-meta+)
            (%sync-term-remote view h)
            (let ((j (%term-juice view)))
              (when (and j (%tj-awaiting-exit-p j))
                (setf (%tj-awaiting-exit-p j) nil)
                (terminal-juice-burst view (if (zerop (%term-osc133-exit h)) :ok :err))))
            (when (terminal-on-meta view)
              (funcall (terminal-on-meta view) view)))
          (when (and (logtest flags +term-poll-exited+) (terminal-on-exit view))
            (funcall (terminal-on-exit view) view (%term-exit-code h))))))
    (when (terminal-juice-step view)
      (ui-invalidate view)
      (setf changed t))
    changed))

(defun terminal-resize (view cols rows)
  "Resize VIEW's terminal grid to COLS by ROWS cells and notify any attached PTY."
  (let ((h (terminal-handle view)))
    (when h
      (%term-resize h cols rows)
      (ui-invalidate view))))

(defun terminal-clear (view &key (scrollback t))
  "Clear VIEW's screen buffer and optionally its scrollback ring."
  (let ((h (terminal-handle view)))
    (when h
      (%term-clear h (if scrollback 1 0))
      (setf (%term-sel-active view) nil)
      (terminal-juice-clear view)
      (ui-invalidate view))))

(defun terminal-signal (view sig)
  "Send POSIX signal number SIG to VIEW's child process group."
  (let ((h (terminal-handle view)))
    (when h (%term-signal h sig))))

(defun terminal-close-pty (view)
  "Close VIEW's PTY master file descriptor and reap any child process."
  (let ((h (terminal-handle view)))
    (when h (%term-close-pty h))))

(defun terminal-cols (view)
  "Return the current column count of VIEW's terminal grid."
  (let ((h (terminal-handle view))) (if h (%term-cols h) 0)))
(defun terminal-rows (view)
  "Return the current row count of VIEW's terminal grid."
  (let ((h (terminal-handle view))) (if h (%term-rows h) 0)))
(defun terminal-cursor-col (view)
  "Return the 0-based cursor column of VIEW."
  (let ((h (terminal-handle view))) (if h (%term-cursor-col h) 0)))
(defun terminal-cursor-row (view)
  "Return the 0-based cursor row of VIEW."
  (let ((h (terminal-handle view))) (if h (%term-cursor-row h) 0)))
(defun terminal-scroll-offset (view)
  "Return the number of scrollback lines VIEW is currently scrolled up."
  (let ((h (terminal-handle view))) (if h (%term-scroll-offset h) 0)))
(defun terminal-scrollback-count (view)
  "Return the total number of lines stored in VIEW's scrollback buffer."
  (let ((h (terminal-handle view))) (if h (%term-sb-count h) 0)))
(defun terminal-child-pid (view)
  "Return the PID of VIEW's child process, or -1 if none is running."
  (let ((h (terminal-handle view))) (if h (%term-child-pid h) -1)))
(defun terminal-alive-p (view)
  "Return T when VIEW has a live child process attached to its PTY."
  (let ((h (terminal-handle view))) (and h (not (zerop (%term-child-alive h))))))
(defun terminal-exit-code (view)
  "Return the exit status of VIEW's last reaped child process."
  (let ((h (terminal-handle view))) (if h (%term-exit-code h) 0)))
(defun terminal-modes (view)
  "Return the bitmask of active DEC/xterm terminal modes on VIEW."
  (let ((h (terminal-handle view))) (if h (%term-modes h) 0)))
(defun terminal-kitty-flags (view)
  "Return the active Kitty keyboard protocol flags bitmask on VIEW."
  (let ((h (terminal-handle view))) (if h (%term-kitty-flags h) 0)))
(defun terminal-osc133-exit-code (view)
  "Return the last shell command exit status reported via OSC 133;D on VIEW."
  (let ((h (terminal-handle view))) (if h (%term-osc133-exit h) 0)))
(defun terminal-title (view)
  "Return the current window/tab title reported via OSC 0/2 on VIEW."
  (let ((h (terminal-handle view))) (if h (or (%term-title h) "") "")))
(defun terminal-cwd (view)
  "Return the current working directory reported via OSC 7 on VIEW."
  (let ((h (terminal-handle view))) (if h (or (%term-cwd h) "") "")))
(defun terminal-osc7502 (view)
  "Return the most recent OSC 7502 presentation payload reported on VIEW."
  (let ((h (terminal-handle view))) (if h (or (%term-osc7502 h) "") "")))
(defun terminal-remote-host (view)
  "Return the host VIEW's shell is on when that is not this machine, else NIL.
A terminal is remote while its foreground job holds an interactive ssh, slogin, dbclient,
telnet or mosh-client whose input is this terminal, or else while the shell last reported a
non-local host through OSC 7. The value is cached by TERMINAL-POLL, so reading it is free."
  (%term-remote-cache view))
(defun terminal-probe-remote (view)
  "Inspect VIEW's foreground job now instead of waiting for the next 250 ms poll.
Returns the remote host string, or NIL while the shell is local."
  (let ((h (terminal-handle view)))
    (when h
      (%term-probe-remote h)
      (%sync-term-remote view h))
    (%term-remote-cache view)))
(defun terminal-remote-host-from-argv (program argv)
  "Return the host that PROGRAM run with ARGV (a list of strings, program name first) would
open a remote shell on, or NIL. PROGRAM is the process name: ssh, slogin, dbclient, telnet
or mosh-client. Tunnels and control commands such as ssh -N or ssh -O return NIL."
  (when (and (terminal-library-available-p) argv)
    (let* ((cmdline (sb-ext:string-to-octets
                     (format nil "~{~A~C~}" (loop for a in argv collect a collect (code-char 0)))
                     :external-format :utf-8))
           (out (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0)))
      (sb-sys:with-pinned-objects (cmdline out)
        (when (plusp (%term-remote-from-cmdline program (sb-sys:vector-sap cmdline)
                                                (length cmdline) (sb-sys:vector-sap out) 96))
          (sb-ext:octets-to-string out :end (position 0 out) :external-format :utf-8))))))

(defun terminal-extract-text (view r0 c0 r1 c1)
  "Extract UTF-8 text from cell range [R0,C0]..[R1,C1] inclusive."
  (let ((h (terminal-handle view)))
    (unless h (return-from terminal-extract-text ""))
    (let* ((rows (%term-rows h))
           (cols (%term-cols h)))
      (unless (and (plusp rows) (plusp cols))
        (return-from terminal-extract-text ""))
      ;; Worst case: 4 UTF-8 bytes per cell + 1 newline per row + 4 bytes NUL/slack.
      (let* ((lo (max 0 (min (1- rows) (min r0 r1))))
             (hi (max 0 (min (1- rows) (max r0 r1))))
             (nrows (1+ (- hi lo)))
             (cap (max 64 (+ 4 (* nrows (+ 1 (* cols 4))))))
             (buf (make-array cap :element-type '(unsigned-byte 8))))
        (sb-sys:with-pinned-objects (buf)
          (let ((n (%term-extract-text h r0 c0 r1 c1 (sb-sys:vector-sap buf) cap)))
            (if (plusp n)
                (sb-ext:octets-to-string buf :external-format :utf-8 :end n)
                "")))))))

(defun terminal-screen-text (view)
  "Return the full visible screen text as a UTF-8 string."
  (let ((r (terminal-rows view)) (c (terminal-cols view)))
    (if (and (plusp r) (plusp c))
        (terminal-extract-text view 0 0 (1- r) (1- c))
        "")))

(defun %resize-to-geometry (view &optional scale-fp draw-x draw-y)
  (let ((h (terminal-handle view))
        (w (ui-w view)) (vh (ui-h view)))
    (when (and h (> w 16) (> vh 16))
      (let* ((sfp (or scale-fp (%term-detect-scale-fp view)))
             (root (unless (and draw-x draw-y) (ui-root-of view)))
             (x (or draw-x (+ (if root (generix.ui::root-origin-x root) 0) (ui-x view))))
             (y (or draw-y (+ (if root (generix.ui::root-origin-y root) 0) (ui-y view)))))
        (multiple-value-bind (pcw pch) (%sync-term-metrics view sfp)
          (multiple-value-bind (ix0 iy0 ix1 iy1 iw ih)
              (%term-interior-physical-bounds x y w vh sfp)
            (declare (ignore ix0 iy0 ix1 iy1))
            (let ((cols (max 10 (floor iw (max 1 pcw))))
                  (rows (max 4 (floor ih (max 1 pch)))))
              (when (or (/= cols (%term-cols h)) (/= rows (%term-rows h)))
                (%term-resize h cols rows)
                (when (%term-on-resize view)
                  (funcall (%term-on-resize view) view cols rows))))))))))

(defun terminal-set-font-size (view px)
  "Set VIEW's monospace pixel size (9..28), recomputing grid size and notifying PTY."
  (let ((clamped (max 9 (min 28 (round px)))))
    (setf (terminal-font-size view) clamped)
    (%sync-term-metrics view (%term-detect-scale-fp view))
    (%resize-to-geometry view)
    (ui-invalidate view :layout t)
    (when (terminal-on-zoom view) (funcall (terminal-on-zoom view) view clamped))
    clamped))

(defun terminal-zoom-in (view &optional (delta 1))
  "Increase VIEW's monospace font size by DELTA pixels (clamped to 9..28)."
  (terminal-set-font-size view (+ (terminal-font-size view) delta)))

(defun terminal-zoom-out (view &optional (delta 1))
  "Decrease VIEW's monospace font size by DELTA pixels (clamped to 9..28)."
  (terminal-set-font-size view (- (terminal-font-size view) delta)))

(defun terminal-zoom-reset (view)
  "Reset VIEW's monospace font size to the 13px default."
  (terminal-set-font-size view 13))

;;; ---------------------------------------------------------------------------
;;; Key & Clipboard Encoding (VT100 + xterm + DECCKM + Kitty Keyboard Protocol)
;;; ---------------------------------------------------------------------------

(defun %kitty-mod-param (shift alt ctrl)
  (+ 1 (if shift 1 0) (if alt 2 0) (if ctrl 4 0)))

(defun %keysym-unicode (ks)
  (let ((char (keysym-character ks)))
    (and char (char-code char))))

(defun terminal-encode-key (ks mods &key decckm-p (kitty-flags 0))
  "Encode XKB keysym KS + modifier mask MODS to a VT/xterm/Kitty byte string, or NIL."
  (let* ((shift (logbitp 0 mods))
         (ctrl  (logbitp 2 mods))
         (alt   (logbitp 3 mods))
         (mod-param (%kitty-mod-param shift alt ctrl))
         (kitty-p (plusp (logand kitty-flags 1))))
    (cond
      ;; Return / Enter
      ((or (= ks #xFF0D) (= ks #xFF8D))
       (if (and kitty-p (> mod-param 1))
           (format nil "~C[13;~Du" #\Escape mod-param)
           (if alt (format nil "~C~C" #\Escape #\Return) (string #\Return))))
      ;; Tab / Shift+Tab
      ((= ks #xFF09)
       (cond ((and kitty-p (> mod-param 1)) (format nil "~C[9;~Du" #\Escape mod-param))
             (shift (format nil "~C[Z" #\Escape))
             (t (string #\Tab))))
      ((= ks #xFE20) (format nil "~C[Z" #\Escape))
      ;; Backspace
      ((= ks #xFF08)
       (cond ((and kitty-p (> mod-param 1)) (format nil "~C[127;~Du" #\Escape mod-param))
             (alt (format nil "~C~C" #\Escape (code-char 127)))
             (ctrl (string (code-char 8)))
             (t (string (code-char 127)))))
      ;; Escape
      ((= ks #xFF1B)
       (if (and kitty-p (> mod-param 1))
           (format nil "~C[27;~Du" #\Escape mod-param)
           (string #\Escape)))
      ;; Arrows
      ((member ks '(#xFF51 #xFF52 #xFF53 #xFF54))
       (let ((ch (ecase ks (#xFF52 #\A) (#xFF54 #\B) (#xFF53 #\C) (#xFF51 #\D))))
         (cond ((> mod-param 1) (format nil "~C[1;~D~C" #\Escape mod-param ch))
               (decckm-p (format nil "~CO~C" #\Escape ch))
               (t (format nil "~C[~C" #\Escape ch)))))
      ;; Home / End
      ((= ks #xFF50)
       (if (> mod-param 1) (format nil "~C[1;~DH" #\Escape mod-param)
           (if decckm-p (format nil "~COH" #\Escape) (format nil "~C[H" #\Escape))))
      ((= ks #xFF57)
       (if (> mod-param 1) (format nil "~C[1;~DF" #\Escape mod-param)
           (if decckm-p (format nil "~COF" #\Escape) (format nil "~C[F" #\Escape))))
      ;; Insert / Delete / PgUp / PgDn
      ((= ks #xFF63) (if (> mod-param 1) (format nil "~C[2;~D~~" #\Escape mod-param) (format nil "~C[2~~" #\Escape)))
      ((= ks #xFFFF) (if (> mod-param 1) (format nil "~C[3;~D~~" #\Escape mod-param) (format nil "~C[3~~" #\Escape)))
      ((= ks #xFF55) (if (> mod-param 1) (format nil "~C[5;~D~~" #\Escape mod-param) (format nil "~C[5~~" #\Escape)))
      ((= ks #xFF56) (if (> mod-param 1) (format nil "~C[6;~D~~" #\Escape mod-param) (format nil "~C[6~~" #\Escape)))
      ;; F1..F4
      ((<= #xFFBE ks #xFFC1)
       (let ((ch (aref "PQRS" (- ks #xFFBE))))
         (if (> mod-param 1) (format nil "~C[1;~D~C" #\Escape mod-param ch)
             (format nil "~CO~C" #\Escape ch))))
      ;; F5..F12
      ((<= #xFFC2 ks #xFFC9)
       (let ((code (aref #(15 17 18 19 20 21 23 24) (- ks #xFFC2))))
         (if (> mod-param 1) (format nil "~C[~D;~D~~" #\Escape code mod-param)
             (format nil "~C[~D~~" #\Escape code))))
      ;; Printable / Ctrl / Alt keys
      (t
       (let ((cp (%keysym-unicode ks)))
         (when cp
           (cond
             ;; Kitty disambiguated mode for Alt+key or Ctrl+key (e.g., glish Alt+L / Alt+M)
             ((and kitty-p (or alt (and ctrl (or shift (not (<= #x61 cp #x7A))))))
              (let ((base (if (<= #x41 cp #x5A) (+ cp 32) cp)))
                (format nil "~C[~D;~Du" #\Escape base mod-param)))
             ;; Ctrl + ASCII letter / control symbol
             ((and ctrl (<= #x40 cp #x7F))
              (let* ((upper (if (<= #x61 cp #x7A) (- cp 32) cp))
                     (ctl-byte (logand upper #x1F)))
                (if alt
                    (format nil "~C~C" #\Escape (code-char ctl-byte))
                    (string (code-char ctl-byte)))))
             ((and ctrl (= cp #x20))
              (string (code-char 0)))
             ;; Alt + printable (standard ESC prefix)
             (alt
              (format nil "~C~C" #\Escape (code-char cp)))
             ;; Plain UTF-8 character
             (t (string (code-char cp))))))))))

(defun terminal-copy-selection (view &optional engine)
  "Copy selected terminal text to Wayland clipboard and return it (or NIL)."
  (let ((eng (or engine generix.ui::*input-engine*))
        (text (when (and (terminal-handle view) (%term-sel-active view))
                (terminal-extract-text view (%term-sel-r0 view) (%term-sel-c0 view)
                                       (%term-sel-r1 view) (%term-sel-c1 view)))))
    (generix.notifications:copy-text-or-notify (and eng (engine-backend eng)) text "Terminal")))

(defun terminal-paste-text (view text)
  "Send TEXT into VIEW's PTY, honoring bracketed paste mode (?2004)."
  (when (and (terminal-handle view) (stringp text) (plusp (length text)))
    (if (logtest (terminal-modes view) +term-mode-bracket-paste+)
        (terminal-write-string view (format nil "~C[200~~~A~C[201~~" #\Escape text #\Escape))
        (terminal-write-string view text))
    t))

;;; ---------------------------------------------------------------------------
;;; Retained UI Protocol Methods
;;; ---------------------------------------------------------------------------

(defmethod ui-measure ((view ui-terminal-view) w h)
  (declare (ignore w h))
  (values (ui-min-w view) (ui-min-h view)))

(defmethod ui-layout :after ((view ui-terminal-view) x y w h)
  (declare (ignore x y w h))
  (%resize-to-geometry view))

(defconstant +term-col-palette+ (ash 1 24))
(defconstant +term-col-rgb+     (ash 2 24))
(defconstant +term-attr-bold+      1)
(defconstant +term-attr-faint+     2)
(defconstant +term-attr-underline+ 8)
(defconstant +term-attr-inverse+   16)
(defconstant +term-attr-hidden+    32)
(defconstant +term-attr-strike+    64)

(defparameter *term-cube-levels* #(0 95 135 175 215 255))

(defun %term-resolve-rgb (tagged fallback-rgb pal &optional strict-mono-p)
  (declare (type (unsigned-byte 32) tagged fallback-rgb)
           (type (simple-array (unsigned-byte 32) (16)) pal)
           (optimize (speed 3) (safety 1)))
  (let ((tag (logand tagged #xFF000000)))
    (cond
      ((= tag +term-col-rgb+)
       (if strict-mono-p
           (let* ((r (ldb (byte 8 16) tagged))
                  (g (ldb (byte 8 8) tagged))
                  (b (ldb (byte 8 0) tagged))
                  (luma (+ (* 77 r) (* 150 g) (* 29 b))))
             (if (< luma 32768) (aref pal 0) (aref pal 8)))
           (logand tagged #xFFFFFF)))
      ((= tag +term-col-palette+)
       (let ((idx (logand tagged #xFF)))
         (cond
           ((< idx 16) (logand (aref pal idx) #xFFFFFF))
           (strict-mono-p
            (aref pal (if (< idx 244) 8 0)))
           ((< idx 232)
            (let* ((k (- idx 16))
                   (lv *term-cube-levels*)
                   (r (the fixnum (svref lv (truncate k 36))))
                   (g (the fixnum (svref lv (mod (truncate k 6) 6))))
                   (b (the fixnum (svref lv (mod k 6)))))
              (logior (ash r 16) (ash g 8) b)))
           (t
            (let ((v (+ 8 (* (- idx 232) 10))))
              (logior (ash v 16) (ash v 8) v))))))
      (t (logand fallback-rgb #xFFFFFF)))))

(defun %term-cell-selected-p (view r c)
  (declare (type fixnum r c) (optimize (speed 3) (safety 1)))
  (when (%term-sel-active view)
    (let ((r0 (the fixnum (%term-sel-r0 view)))
          (c0 (the fixnum (%term-sel-c0 view)))
          (r1 (the fixnum (%term-sel-r1 view)))
          (c1 (the fixnum (%term-sel-c1 view))))
      (when (or (> r0 r1) (and (= r0 r1) (> c0 c1)))
        (rotatef r0 r1)
        (rotatef c0 c1))
      (and (<= r0 r r1)
           (not (and (= r r0) (< c c0)))
           (not (and (= r r1) (> c c1)))))))

(defun %paint-terminal-gpu (view handle dl f-reg f-bld ix0 iy0 iw ih cx0 cy0 cx1 cy1
                            cw ch theme pal focused)
  "Record terminal cells directly into GPU-DISPLAY-LIST DL (1-draw-call instanced path, 0 B GC)."
  (declare (type fixnum ix0 iy0 iw ih cx0 cy0 cx1 cy1 cw ch)
           (type (simple-array (unsigned-byte 32) (16)) pal)
           (optimize (speed 3) (safety 1)))
  (let* ((vx0 (max cx0 ix0))
         (vy0 (max cy0 iy0))
         (vx1 (min cx1 (+ ix0 iw)))
         (vy1 (min cy1 (+ iy0 ih)))
         (strict-mono-p (and (mono-theme-p theme) (not (mono-allow-content-color-p))))
         (rect-hook generix.canvas::*gpu-ui-fill-rect-hook*))
    (when (and (< vx0 vx1) (< vy0 vy1) rect-hook)
      (let* ((default-fg (the (unsigned-byte 32) (%rgba->rgb (theme-well-fg theme))))
             (default-bg (the (unsigned-byte 32) (%rgba->rgb (theme-well-base theme))))
             (cursor-bg (the (unsigned-byte 32) (%rgba->rgb (bevel-ramp-hi (theme-active-ramp theme)))))
             (sel-bg (the (unsigned-byte 32) (%rgba->rgb (bevel-ramp-base (theme-active-ramp theme)))))
             (rows (the fixnum (%term-rows handle)))
             (cols (the fixnum (%term-cols handle)))
             (modes (the (unsigned-byte 32) (%term-modes handle)))
             (alt-p (not (zerop (logand modes +term-mode-alt-screen+))))
             (off (if alt-p 0 (the fixnum (%term-scroll-offset handle))))
             (cur-vis (and (zerop off) (not (zerop (logand modes +term-mode-cursor-visible+)))))
             (cur-r (the fixnum (%term-cursor-row handle)))
             (cur-c (the fixnum (%term-cursor-col handle)))
             (font-bold (or f-bld f-reg))
             (first-c (max 0 (if (> vx0 ix0) (truncate (- vx0 ix0) cw) 0)))
             (last-c (min cols (if (> vx1 ix0) (truncate (+ (- vx1 ix0) (1- cw)) cw) 0))))
        (declare (type fixnum rows cols off cur-r cur-c first-c last-c)
                 (type (unsigned-byte 32) default-fg default-bg cursor-bg sel-bg))
        ;; Single interior background fill
        (funcall (the function rect-hook) dl vx0 vy0 vx1 vy1 (logior (ash default-bg 8) #xFF))
        (when (< first-c last-c)
          (dotimes (r rows)
            (let* ((py (the fixnum (+ iy0 (the fixnum (* r ch)))))
                   (ry0 (max vy0 py))
                   (ry1 (min vy1 (the fixnum (+ py ch)))))
              (declare (type fixnum py ry0 ry1))
              (when (< ry0 ry1)
                ;; Pass 1: coalesced non-default cell background runs + glyphs + decorations
                (let ((bg-run-start -1)
                      (bg-run-rgb default-bg))
                  (declare (type fixnum bg-run-start) (type (unsigned-byte 32) bg-run-rgb))
                  (flet ((flush-bg (end-c)
                           (when (and (>= bg-run-start 0) (/= bg-run-rgb default-bg))
                             (let ((rx0 (max vx0 (+ ix0 (* bg-run-start cw))))
                                   (rx1 (min vx1 (+ ix0 (* end-c cw)))))
                               (when (< rx0 rx1)
                                 (funcall (the function rect-hook) dl rx0 ry0 rx1 ry1
                                          (logior (ash bg-run-rgb 8) #xFF)))))
                           (setf bg-run-start -1 bg-run-rgb default-bg)))
                    (loop for c fixnum from first-c below last-c do
                      (let* ((raw-fg (%term-cell-fg handle r c))
                             (raw-bg (%term-cell-bg handle r c))
                             (attrs (%term-cell-attrs handle r c))
                             (fg (%term-resolve-rgb raw-fg default-fg pal strict-mono-p))
                             (bg (%term-resolve-rgb raw-bg default-bg pal strict-mono-p)))
                        (declare (type (unsigned-byte 32) raw-fg raw-bg attrs fg bg))
                        (when (and (not (zerop (logand attrs +term-attr-bold+)))
                                   (= (logand raw-fg #xFF000000) +term-col-palette+)
                                   (< (logand raw-fg #xFF) 8))
                          (setf fg (logand (aref pal (+ 8 (logand raw-fg 7))) #xFFFFFF)))
                        (when (not (zerop (logand attrs +term-attr-faint+)))
                          (setf fg (logior (ash (truncate (* (ldb (byte 8 16) fg) 2) 3) 16)
                                           (ash (truncate (* (ldb (byte 8 8) fg) 2) 3) 8)
                                           (truncate (* (ldb (byte 8 0) fg) 2) 3))))
                        (when (not (zerop (logand attrs +term-attr-inverse+)))
                          (rotatef fg bg))
                        (when (%term-cell-selected-p view r c)
                          (setf bg sel-bg))
                        (let ((is-cursor (and cur-vis (= r cur-r) (= c cur-c))))
                          (when (and is-cursor focused)
                            (setf bg cursor-bg fg default-bg))
                          (cond
                            ((= bg default-bg)
                             (when (>= bg-run-start 0) (flush-bg c)))
                            ((= bg-run-start -1)
                             (setf bg-run-start c bg-run-rgb bg))
                            ((/= bg bg-run-rgb)
                             (flush-bg c)
                             (setf bg-run-start c bg-run-rgb bg))))))
                    (when (>= bg-run-start 0) (flush-bg last-c))))
                ;; Pass 2: instanced FreeType glyph quads + underlines / strike / hollow cursor
                (loop for c fixnum from first-c below last-c do
                  (let* ((cp (%term-cell-cp handle r c))
                         (attrs (%term-cell-attrs handle r c))
                         (is-cursor (and cur-vis (= r cur-r) (= c cur-c)))
                         (has-glyph (and f-reg (zerop (logand attrs +term-attr-hidden+)) (> cp 32)))
                         (has-uline (not (zerop (logand attrs +term-attr-underline+))))
                         (has-strike (not (zerop (logand attrs +term-attr-strike+)))))
                    (when (or has-glyph has-uline has-strike (and is-cursor (not focused)))
                      (let* ((raw-fg (%term-cell-fg handle r c))
                             (raw-bg (%term-cell-bg handle r c))
                             (fg (%term-resolve-rgb raw-fg default-fg pal strict-mono-p))
                             (bg (%term-resolve-rgb raw-bg default-bg pal strict-mono-p))
                             (px (the fixnum (+ ix0 (the fixnum (* c cw))))))
                        (declare (type (unsigned-byte 32) raw-fg raw-bg fg bg) (type fixnum px))
                        (when (and (not (zerop (logand attrs +term-attr-bold+)))
                                   (= (logand raw-fg #xFF000000) +term-col-palette+)
                                   (< (logand raw-fg #xFF) 8))
                          (setf fg (logand (aref pal (+ 8 (logand raw-fg 7))) #xFFFFFF)))
                        (when (not (zerop (logand attrs +term-attr-faint+)))
                          (setf fg (logior (ash (truncate (* (ldb (byte 8 16) fg) 2) 3) 16)
                                           (ash (truncate (* (ldb (byte 8 8) fg) 2) 3) 8)
                                           (truncate (* (ldb (byte 8 0) fg) 2) 3))))
                        (when (not (zerop (logand attrs +term-attr-inverse+)))
                          (setf fg bg))
                        (when (and is-cursor focused)
                          (setf fg default-bg))
                        (let ((fg-rgba (logior (ash fg 8) #xFF)))
                          (when has-glyph
                            (generix.gpu-ui:gpu-ui-record-glyph-codepoint
                             dl (if (not (zerop (logand attrs +term-attr-bold+))) font-bold f-reg)
                             cp px py fg-rgba vx0 ry0 vx1 ry1))
                          (when has-uline
                            (let ((ux0 (max vx0 px)) (ux1 (min vx1 (+ px cw)))
                                  (uy (max ry0 (min (1- ry1) (+ py ch -2)))))
                              (when (< ux0 ux1)
                                (funcall (the function rect-hook) dl ux0 uy ux1 (1+ uy) fg-rgba))))
                          (when has-strike
                            (let ((sx0 (max vx0 px)) (sx1 (min vx1 (+ px cw)))
                                  (sy (max ry0 (min (1- ry1) (+ py (ash ch -1))))))
                              (when (< sx0 sx1)
                                (funcall (the function rect-hook) dl sx0 sy sx1 (1+ sy) fg-rgba))))
                          (when (and is-cursor (not focused))
                            (let ((c-rgba (logior (ash cursor-bg 8) #xFF))
                                  (bx0 (max vx0 px)) (bx1 (min vx1 (+ px cw))))
                              (when (< bx0 bx1)
                                (funcall (the function rect-hook) dl bx0 ry0 bx1 (min ry1 (1+ py)) c-rgba)
                                (funcall (the function rect-hook) dl bx0 (max ry0 (+ py ch -1)) bx1 ry1 c-rgba)
                                (funcall (the function rect-hook) dl bx0 ry0 (min bx1 (1+ px)) ry1 c-rgba)
                                (funcall (the function rect-hook) dl (max bx0 (+ px cw -1)) ry0 bx1 ry1 c-rgba)))))))))))))))))

(defmethod ui-render ((view ui-terminal-view) canvas theme root)
  (let* ((x (ui-draw-x view root))
         (y (ui-draw-y view root))
         (w (ui-w view))
         (h (ui-h view))
         (handle (terminal-handle view))
         (cfg (%term-paint-cfg view))
         (ground (theme-well-base theme)))
    (cond
      ((and handle cfg (> w 8) (> h 8))
       ;; Paint only the 4px inset ring; %term-paint (or GPU cell pass) fills the interior.
       (canvas-fill-rect canvas x y w 4 ground)
       (canvas-fill-rect canvas x (- (+ y h) 4) w 4 ground)
       (canvas-fill-rect canvas x (+ y 4) 4 (- h 8) ground)
       (canvas-fill-rect canvas (- (+ x w) 4) (+ y 4) 4 (- h 8) ground)
       ;; A shell on another host frames the viewport in that host's color. The
       ;; toolkit paints its focus ring over the outer 1px (2px on Lithograph themes),
       ;; so the band is sized to keep two pixels of the host color showing. With a
       ;; single ink, a double rule tells the frame from the focus ring instead.
       (let ((accent (terminal-remote-accent view theme)))
         (when accent
           (cond
             ((mono-theme-p theme)
              (canvas-stroke-rect canvas x y w h 2 accent)
              (canvas-stroke-rect canvas (+ x 3) (+ y 3) (- w 6) (- h 6) 1 accent))
             (t
              (canvas-stroke-rect canvas x y w h (if (litho-theme-p theme) 4 3) accent)))))
       (let* ((sfp (canvas-scale-fp canvas))
              (hi-p (> sfp +canvas-scale-fp-one+))
              (draw-addr (%font-draw-clipped-addr))
              (pal (%term-theme-ansi-rgb view theme))
              (focused (eq view (ui-focused-node root))))
         (multiple-value-bind (f-reg f-bld) (%resolve-term-fonts view sfp)
           (multiple-value-bind (cw ch) (%sync-term-metrics view sfp f-reg)
             (multiple-value-bind (ix0 iy0 ix1 iy1 iw ih)
                 (%term-interior-physical-bounds x y w h sfp)
               (declare (ignore ix1 iy1))
               ;; Keep PTY grid strictly within physical interior (iw, ih) at all scales (0 B steady-state).
               (when (and (> w 16) (> h 16))
                 (let ((want-cols (max 10 (floor iw (max 1 cw))))
                       (want-rows (max 4 (floor ih (max 1 ch)))))
                   (when (or (/= want-cols (%term-cols handle))
                             (/= want-rows (%term-rows handle)))
                     (%term-resize handle want-cols want-rows)
                     (when (%term-on-resize view)
                       (funcall (%term-on-resize view) view want-cols want-rows)))))
               (multiple-value-bind (cx0 cy0 cx1 cy1)
                   (if hi-p
                       (generix.canvas::%physical-clip-bounds canvas)
                       (generix.canvas::%clip-bounds canvas))
                 (let ((dl (generix.canvas::%canvas-gpu-dl canvas)))
                   (if dl
                       (%paint-terminal-gpu view handle dl f-reg f-bld ix0 iy0 iw ih
                                            cx0 cy0 cx1 cy1 cw ch theme pal focused)
                       (let ((pcfg cfg))
                         (declare (type (sb-alien:alien (* gx-term-paint-cfg)) pcfg))
                         (setf (sb-alien:slot pcfg 'font) (if f-reg (sb-sys:sap-int f-reg) 0)
                               (sb-alien:slot pcfg 'font-bold) (if f-bld (sb-sys:sap-int f-bld) 0)
                               (sb-alien:slot pcfg 'draw-fn) (or draw-addr 0)
                               (sb-alien:slot pcfg 'x) ix0
                               (sb-alien:slot pcfg 'y) iy0
                               (sb-alien:slot pcfg 'w) iw
                               (sb-alien:slot pcfg 'h) ih
                               (sb-alien:slot pcfg 'clip-x0) cx0
                               (sb-alien:slot pcfg 'clip-y0) cy0
                               (sb-alien:slot pcfg 'clip-x1) cx1
                               (sb-alien:slot pcfg 'clip-y1) cy1
                               (sb-alien:slot pcfg 'cell-w) cw
                               (sb-alien:slot pcfg 'cell-h) ch
                               (sb-alien:slot pcfg 'sel-active) (if (%term-sel-active view) 1 0)
                               (sb-alien:slot pcfg 'sel-r0) (%term-sel-r0 view)
                               (sb-alien:slot pcfg 'sel-c0) (%term-sel-c0 view)
                               (sb-alien:slot pcfg 'sel-r1) (%term-sel-r1 view)
                               (sb-alien:slot pcfg 'sel-c1) (%term-sel-c1 view)
                               (sb-alien:slot pcfg 'flags) (if focused 1 0)
                               (sb-alien:slot pcfg 'fg) (%rgba->rgb (theme-well-fg theme))
                               (sb-alien:slot pcfg 'bg) (%rgba->rgb ground)
                               (sb-alien:slot pcfg 'cursor-bg) (%rgba->rgb (bevel-ramp-hi (theme-active-ramp theme)))
                               (sb-alien:slot pcfg 'sel-bg) (%rgba->rgb (bevel-ramp-base (theme-active-ramp theme))))
                         (let ((ansi (sb-alien:slot pcfg 'ansi)))
                           (dotimes (i 16)
                             (setf (sb-alien:deref ansi i) (aref pal i))))
                         (%term-paint handle (canvas-sap canvas)
                                      (canvas-pixel-width canvas) (canvas-pixel-height canvas) pcfg))))
                 (setf (%term-has-painted-p view) t
                       (%term-last-cur-row view) (%term-cursor-row handle))
                 (%juice-render view canvas theme x y w h)))))))
      (t
       (canvas-fill-rect canvas x y w h ground)
       (unless handle
         (canvas-draw-text canvas "Terminal library (build/libgenerix_term.so) not loaded."
                           (+ x 10) (+ y 10) (theme-warn-fg theme) :font :mono))))))

(defun %point->cell (view x y)
  (let* ((sfp (%term-scale-fp view))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (cw (max 1 (if hi-p (%term-phys-cell-w view) (%term-cell-w view))))
         (ch (max 1 (if hi-p (%term-phys-cell-h view) (%term-cell-h view))))
         (dx (if hi-p
                 (let* ((root (ui-root-of view))
                        (ox (if root (generix.ui::root-origin-x root) 0)))
                   (- (canvas-scale-px (+ ox x) sfp)
                      (canvas-scale-px (+ ox (ui-x view) 4) sfp)))
                 (- x (ui-x view) 4)))
         (dy (if hi-p
                 (let* ((root (ui-root-of view))
                        (oy (if root (generix.ui::root-origin-y root) 0)))
                   (- (canvas-scale-px (+ oy y) sfp)
                      (canvas-scale-px (+ oy (ui-y view) 4) sfp)))
                 (- y (ui-y view) 4)))
         (c (max 0 (min (max 0 (1- (terminal-cols view))) (floor dx cw))))
         (r (max 0 (min (max 0 (1- (terminal-rows view))) (floor dy ch)))))
    (values r c)))

(defun %path-token-char-p (ch)
  (or (alphanumericp ch) (find ch "/._-~:+")))

(defun %parse-path-and-line (token base-dir)
  "Parse TOKEN like foo/bar.lisp:42:3 against BASE-DIR. Returns (VALUES path line) or NIL."
  (let* ((trimmed (string-trim '(#\: #\, #\; #\) #\( #\[ #\] #\" #\' #\< #\>) token))
         (len (length trimmed)))
    (when (> len 1)
      ;; Strip optional :line[:col] from right
      (let* ((colon1 (position #\: trimmed :from-end t))
             (part1 (when colon1 (subseq trimmed (1+ colon1))))
             (num1 (when (and part1 (plusp (length part1)) (every #'digit-char-p part1))
                     (parse-integer part1)))
             (head1 (if num1 (subseq trimmed 0 colon1) trimmed))
             (colon2 (when num1 (position #\: head1 :from-end t)))
             (part2 (when colon2 (subseq head1 (1+ colon2))))
             (num2 (when (and part2 (plusp (length part2)) (every #'digit-char-p part2))
                     (parse-integer part2)))
             (raw-path (if num2 (subseq head1 0 colon2) head1))
             (line (or num2 num1)))
        (when (and (plusp (length raw-path))
                   (or (find #\/ raw-path) (find #\. raw-path)))
          (let* ((expanded (if (and (>= (length raw-path) 2) (string= "~/" raw-path :end2 2))
                               (concatenate 'string (string-right-trim "/" (or (sb-ext:posix-getenv "HOME") ""))
                                            (subseq raw-path 1))
                               raw-path))
                 (cand (if (char= (char expanded 0) #\/)
                           expanded
                           (let ((dir (if (and base-dir (plusp (length base-dir)))
                                          base-dir
                                          (namestring (uiop:getcwd)))))
                             (format nil "~A/~A" (string-right-trim "/" dir) expanded))))
                 (found (ignore-errors (probe-file cand))))
            (when (and found (not (sb-posix:s-isdir (sb-posix:stat-mode (sb-posix:stat (namestring found))))))
              (values (namestring (truename found)) line))))))))

(defun terminal-path-at-cell (view row col &optional fallback-dir)
  "Extract an existing file path and optional line number under (ROW, COL) in VIEW."
  (when (and (terminal-handle view) (< -1 row (terminal-rows view)))
    (let* ((line-text (terminal-extract-text view row 0 row (max 0 (1- (terminal-cols view)))))
           (len (length line-text)))
      (when (and (plusp len) (< -1 col len) (%path-token-char-p (char line-text col)))
        (let ((start col) (end col))
          (loop while (and (> start 0) (%path-token-char-p (char line-text (1- start)))) do (decf start))
          (loop while (and (< (1+ end) len) (%path-token-char-p (char line-text (1+ end)))) do (incf end))
          (let ((cwd (let ((c (terminal-cwd view))) (if (plusp (length c)) c fallback-dir))))
            (%parse-path-and-line (subseq line-text start (1+ end)) cwd)))))))

(defmethod ui-pointer-action ((view ui-terminal-view) (button (eql 272)))
  (values :focus "Focus terminal · drag to select · Ctrl+click file:line · Ctrl+Shift+C/V copy/paste"))

(defmethod ui-handle-pointer ((view ui-terminal-view) phase x y button mods)
  (case phase
    (:press
     (when (= button 272)
       (multiple-value-bind (r c) (%point->cell view x y)
         (when (and (logbitp 2 mods) (terminal-on-open-path view))
           (multiple-value-bind (path line) (terminal-path-at-cell view r c)
             (when path
               (funcall (terminal-on-open-path view) view path line)
               (return-from ui-handle-pointer t))))
         (setf (%term-sel-dragging view) t
               (%term-sel-active view) nil
               (%term-sel-r0 view) r (%term-sel-c0 view) c
               (%term-sel-r1 view) r (%term-sel-c1 view) c))
       (ui-invalidate view)
       (values t view)))
    (:motion
     (when (and (eq view generix.ui::*captured-target*) (%term-sel-dragging view))
       (multiple-value-bind (r c) (%point->cell view x y)
         (setf (%term-sel-r1 view) r (%term-sel-c1 view) c
               (%term-sel-active view) (or (/= r (%term-sel-r0 view)) (/= c (%term-sel-c0 view))))
         (ui-invalidate view))
       t))
    ((:release :cancel)
     (when (%term-sel-dragging view)
       (setf (%term-sel-dragging view) nil)
       t))))

(defmethod ui-handle-scroll ((view ui-terminal-view) dx dy discrete)
  (declare (ignore dx))
  (let ((h (terminal-handle view)))
    (when h
      (let* ((steps (if (zerop discrete) (round dy) (* 3 (normalize-scroll-steps dy discrete))))
             ;; Scrolling up (negative dy) increases scroll_offset into history.
             (delta (- steps)))
        (when (and (/= delta 0) (not (zerop (%term-scroll h delta))))
          (ui-invalidate view)
          t)))))

(defmethod ui-repeatable-key-p ((view ui-terminal-view) ks mods)
  (declare (ignore view ks))
  (not (logtest mods #x40)))

(defmethod ui-handle-key ((view ui-terminal-view) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let* ((clean (logand mods #x4D))
           (shift (logbitp 0 clean))
           (ctrl  (logbitp 2 clean))
           (alt   (logbitp 3 clean))
           (super (logbitp 6 clean)))
      (cond
        ;; Super and Alt+X belong to the desktop compositor
        (super nil)
        ((and alt (not ctrl) (= ks #x78)) nil)
        ;; Font zoom: Ctrl+= / Ctrl++ / Ctrl+- / Ctrl+0
        ((and ctrl (not alt) (member ks '(#x3D #x2B #xFFAB)))
         (terminal-zoom-in view) t)
        ((and ctrl (not alt) (member ks '(#x2D #x5F #xFFAD)))
         (terminal-zoom-out view) t)
        ((and ctrl (not alt) (member ks '(#x30 #xFFB0)))
         (terminal-zoom-reset view) t)
        ;; Clipboard: Ctrl+Shift+C / Ctrl+Shift+V
        ((and ctrl shift (not alt) (member ks '(#x43 #x63)))
         (terminal-copy-selection view) t)
        ((and ctrl shift (not alt) (member ks '(#x56 #x76)))
         (let* ((eng generix.ui::*input-engine*)
                (clip (and eng (engine-backend eng) (backend-clipboard-get (engine-backend eng)))))
           (when clip (terminal-paste-text view clip)))
         t)
        ;; Scrollback: Shift+PgUp / Shift+PgDn
        ((and shift (not ctrl) (not alt) (= ks #xFF55))
         (when (terminal-handle view)
           (%term-scroll (terminal-handle view) (max 1 (floor (terminal-rows view) 2)))
           (ui-invalidate view))
         t)
        ((and shift (not ctrl) (not alt) (= ks #xFF56))
         (when (terminal-handle view)
           (%term-scroll (terminal-handle view) (- (max 1 (floor (terminal-rows view) 2))))
           (ui-invalidate view))
         t)
        ;; Forward all other keys to the PTY
        (t
         (let ((h (terminal-handle view)))
           (when h
             (let ((seq (terminal-encode-key ks clean
                                             :decckm-p (logtest (%term-modes h) +term-mode-decckm+)
                                             :kitty-flags (%term-kitty-flags h))))
               (when seq
                 (setf (%term-sel-active view) nil)
                 (terminal-write-string view seq)
                 (cond
                   ((or (= ks #xFF0D) (= ks #xFF8D))
                    (terminal-juice-burst view :enter))
                   ((or (= ks #xFF09) (= ks #xFE20))
                    (terminal-juice-burst view :tab))
                   ((and alt (not ctrl) (member ks '(#x6C #x4C #x6D #x4D)))
                    (terminal-juice-burst view :lambda))
                   ((or (= ks #xFF08) (= ks #xFFFF))
                    (terminal-juice-burst view :delete))
                   ((and (not ctrl) (not alt) (%keysym-unicode ks))
                    (terminal-juice-burst view :key)))
                 (%invalidate-dirty-term-rows view)
                 t)))))))))

;;; ---------------------------------------------------------------------------
;;; Standalone Native Terminal Application (Pure KMS / Zero-Wayland First-Class)
;;; ---------------------------------------------------------------------------

(defclass native-terminal-app (ui-window-app)
  ((view       :initform nil :accessor native-terminal-view)
   (title      :initarg :title :initform "Terminal" :accessor %native-term-title)
   (argv       :initarg :argv :initform nil :reader %native-term-argv)
   (cwd        :initarg :cwd :initform nil :reader %native-term-cwd)
   (extra-env  :initarg :extra-env :initform nil :reader %native-term-extra-env)
   (spawn-p    :initarg :spawn-p :initform t :reader %native-term-spawn-p)
   (auto-close-p :initarg :auto-close-p :initform t :reader %native-term-auto-close-p)
   (owner-win  :initform nil :accessor %native-term-owner-win)
   (exited-p   :initform nil :accessor %native-term-exited-p))
  (:documentation "Standalone native VT100/xterm/Kitty-keyboard PTY terminal application (zero Wayland dependency)."))

(setf (documentation 'native-terminal-view 'function)
      "Return the UI-TERMINAL-VIEW widget owned by a NATIVE-TERMINAL-APP.")

(defmethod app-title ((app native-terminal-app))
  (let* ((v (native-terminal-view app))
         (osc (and v (terminal-title v))))
    (if (and (stringp osc) (plusp (length osc)))
        osc
        (%native-term-title app))))

(defmethod initialize-instance :after ((app native-terminal-app) &key (font-size 13))
  (let* ((view (make-instance 'ui-terminal-view
                              :id :native-terminal-view
                              :font-size font-size
                              :label-prefix (%native-term-title app)))
         (root (ui-app-root app)))
    (setf (native-terminal-view app) view
          (terminal-on-exit view)
          (lambda (v code)
            (declare (ignore v))
            (setf (%native-term-exited-p app) t)
            (unless (%native-term-auto-close-p app)
              (terminal-feed view (format nil "~C~%[process exited with status ~D]~C~%"
                                          #\Return code #\Return)))))
    (ui-attach root view)
    (ui-focus root view)
    (when (%native-term-spawn-p app)
      (let* ((glish (find-glish-executable))
             (argv (or (%native-term-argv app)
                       (if glish (list glish "-l") (list (default-system-shell)))))
             (cwd (or (%native-term-cwd app)
                      (namestring (user-homedir-pathname)))))
        (terminal-spawn view argv :cwd cwd :extra-env (%native-term-extra-env app))))))

(defun native-terminal-poll (app)
  "Poll a NATIVE-TERMINAL-APP's PTY and handle clean auto-close on exit (0 B GC when idle)."
  (let ((view (and (typep app 'native-terminal-app) (native-terminal-view app))))
    (when view
      (let ((changed (terminal-poll view)))
        (when (and (%native-term-exited-p app)
                   (%native-term-auto-close-p app)
                   (%native-term-owner-win app)
                   (native-window-live-p (%native-term-owner-win app)))
          (invoke-command 'close-window (window-entry (%native-term-owner-win app)))
          (return-from native-terminal-poll t))
        changed))))

(defmethod app-window-closing :before ((app native-terminal-app) win)
  (declare (ignore win))
  (let ((view (native-terminal-view app)))
    (when view
      (terminal-destroy view))))

(defun launch-native-terminal (engine &key argv cwd extra-env (title "Terminal")
                                           (app-id "generix-terminal")
                                           (activity (engine-active-activity engine))
                                           (spawn-p t) (auto-close-p t) (font-size 13))
  "Create and register a standalone NATIVE-TERMINAL-APP window in ENGINE (zero Wayland dependency)."
  (let* ((app (make-instance 'native-terminal-app
                             :title title :argv argv :cwd cwd :extra-env extra-env
                             :spawn-p spawn-p :auto-close-p auto-close-p :font-size font-size))
         (win (make-native-lisp-window engine app
                                       :title title :app-id app-id :activity activity)))
    (setf (%native-term-owner-win app) win)
    win))

(define-application generix-terminal
    (:title "Terminal" :default-activity :dev)
  "Native VT100/xterm/Kitty-keyboard PTY terminal emulator (zero Wayland dependency)."
  (make-instance 'native-terminal-app))
