(in-package #:generix.side2-ui)

(defun pending-terminal (node)
  "Return the terminal while its observer is missing, even if it still has a sized grid."
  (let ((term (term-terminal node)))
    (when (and term (side2-terminal-attached-p term))
      (let ((state (nth-value 2 (side2-terminal-geometry term))))
        (when (or (eql 1 state) (eql 3 state))
          (values term state))))))

(defmethod ui-render :around ((node ui-side2-terminal) canvas theme root)
  ;; A previous grid may still have positive dimensions. Never paint it
  ;; over the error, and invalidate the recorded layout before recovery.
  (multiple-value-bind (terminal state) (pending-terminal node)
    (if terminal
        (let ((x (ui-draw-x node root)) (y (ui-draw-y node root)))
          (fill (term-key node) -1 :end +tk-offset+)
          (canvas-fill-rect canvas x y (ui-w node) (ui-h node) (theme-well-base theme))
          (if (eql 3 state)
              (progn
                (canvas-draw-text canvas "Terminal unavailable. Click here to retry."
                                  (+ x 10) (+ y 10) (theme-well-fg theme) :font :mono-small)
                (canvas-draw-text canvas (display-text (side2-terminal-error terminal) 96)
                                  (+ x 10) (+ y 31) (theme-muted-fg theme) :font :mono-small))
              (canvas-draw-text canvas "Waiting for terminal snapshot..."
                                (+ x 10) (+ y 10) (theme-muted-fg theme) :font :mono-small)))
        (call-next-method))))

(defmethod ui-handle-pointer :around ((node ui-side2-terminal) phase x y button mods)
  (multiple-value-bind (terminal state) (pending-terminal node)
    (cond
      ((null terminal) (call-next-method))
      ((and (eql 3 state) (eq phase :press) (= button 272))
       (generix.side2::%retry-observer terminal)
       (ui-invalidate node)
       t)
      ;; Clipboard paste and link selection need a valid screen.
      (t t))))

(defmethod ui-handle-key ((node ui-side2-terminal) kc ks mods state)
  (when (= state 1)
    ;; Ctrl+Shift+F toggles Terminal Focus mode even if the terminal disconnected.
    (when (and (= (logand mods #x0d) 5) (member ks '(#x46 #x66)) (term-on-focus-toggle node))
      (funcall (term-on-focus-toggle node))
      (return-from ui-handle-key t))
    ;; Ctrl+Shift+Q toggles/shows the docked prompt sheet from anywhere (including PTY).
    (when (and (= (logand mods #x4d) 5) (member ks '(#x51 #x71)) (fboundp '%app-for-ui-node))
      (let ((owner (funcall '%app-for-ui-node node)))
        (when owner
          (toggle-prompt-sheet owner)
          (return-from ui-handle-key t))))
    ;; Ctrl+Shift+A toggles the floating Activity/Thinking overlay (never forwarded to PTY).
    (when (and (= (logand mods #x4d) 5) (member ks '(#x41 #x61))
               (fboundp 'side2-handle-activity-shortcut))
      (when (funcall 'side2-handle-activity-shortcut node)
        (return-from ui-handle-key t)))
    ;; Ctrl+K toggles the Side2 thread fuzzy finder (never forwarded to side2d).
    (when (and (= (logand mods #x4d) 4) (member ks '(#x6b #x4b))
               (fboundp 'side2-handle-finder-shortcut))
      (when (funcall 'side2-handle-finder-shortcut node)
        (return-from ui-handle-key t)))
    ;; Dialog, quick-rename, and flat shell shortcuts (never forwarded to side2d PTY):
    ;; F2 (Quick-Rename viewed shell), Ctrl+N (Create), Ctrl+Shift+M (Manage modal),
    ;; Ctrl+Shift+D (Delete), Ctrl+Shift+T (Add shell), Ctrl+Shift+[ / ] (Prev/Next shell).
    (let ((clean-mods (logand mods #x4d)))
      (when (and (or (and (zerop clean-mods) (= ks #xffbf))
                     (and (= clean-mods 4) (member ks '(#x4e #x6e)))
                     (and (= clean-mods 5) (member ks '(#x4d #x6d #x44 #x64 #x74 #x54 #x5b #x7b #x5d #x7d))))
                 (fboundp 'side2-handle-dialog-shortcut))
        (let ((owner (or (term-owner-app node)
                         (and (fboundp '%app-for-ui-node) (funcall '%app-for-ui-node node)))))
          (when (and owner (funcall 'side2-handle-dialog-shortcut owner ks mods state))
            (return-from ui-handle-key t)))))
    ;; Ctrl+= / Ctrl++ / Ctrl+- / Ctrl+0 zoom the terminal font (before forwarding to side2d).
    (let ((clean (logand mods #x4d)))
      (when (and (logbitp 2 clean) (not (logbitp 3 clean)) (not (logbitp 6 clean)))
        (cond ((member ks '(#x3d #x2b #xffab))
               (if (term-on-zoom node) (funcall (term-on-zoom node) 1) (funcall 'zoom-side2-terminal 1))
               (return-from ui-handle-key t))
              ((member ks '(#x2d #x5f #xffad))
               (if (term-on-zoom node) (funcall (term-on-zoom node) -1) (funcall 'zoom-side2-terminal -1))
               (return-from ui-handle-key t))
              ((member ks '(#x30 #xffb0))
               (if (term-on-zoom node) (funcall (term-on-zoom node) :auto) (funcall 'zoom-side2-terminal :auto))
               (return-from ui-handle-key t)))))
    ;; Desktop shortcuts above stay available while waiting for a frame.
    ;; Never send typing or clipboard contents to an invisible terminal.
    (when (pending-terminal node) (return-from ui-handle-key t))
    (let ((terminal (term-terminal node)))
      (when (and terminal (side2-terminal-attached-p terminal))
        (cond ((logbitp 6 mods) nil)        ; Super chords belong to the desktop
              ((<= #xffe1 ks #xffee) nil)   ; a modifier on its own
              ((and (= (logand mods #x0d) 1) (member ks '(#xff55 #xff56)))
               (%side2-term-clear-selection node)
               (side2-scroll-terminal terminal :pages (if (= ks #xff55) 1 -1))
               (setf (term-took-input node) t))
              ;; Ctrl+Shift+E opens Copy Mode (terminal snapshot in Super-Workbench Editor).
              ((and (= (logand mods #x0d) 5) (member ks '(#x45 #x65)))
               (side2-terminal-open-copy-mode node)
               (setf (term-took-input node) t))
              ;; Ctrl+Shift+Y copies the full visible terminal screen to clipboard.
              ((and (= (logand mods #x0d) 5) (member ks '(#x59 #x79)))
               (side2-terminal-copy-screen node)
               (setf (term-took-input node) t))
              ;; Ctrl+Shift+C and Ctrl+Insert copy the active selection (never send SIGINT).
              ((or (and (= (logand mods #x0d) 5) (member ks '(#x43 #x63)))
                   (and (= (logand mods #x0d) 4) (= ks #xff63)))
               (side2-terminal-copy-selection node)
               (setf (term-took-input node) t))
              ;; Ctrl+Shift+V and Shift+Insert paste the clipboard.
              ((or (and (= (logand mods #x0d) 5) (member ks '(#x56 #x76)))
                   (and (= (logand mods #x0d) 1) (= ks #xff63)))
               (side2-terminal-paste-clipboard node)
               (setf (term-took-input node) t))
              (t
               ;; Typing is always about the prompt: clear selection and return to the live tail.
               (%side2-term-clear-selection node)
               (side2-scroll-terminal terminal :tail)
               (multiple-value-bind (sent problem) (side2-send-terminal-key terminal ks mods)
                 (when (and (term-on-input node) (or sent problem))
                   (funcall (term-on-input node) sent problem)))
               (setf (term-took-input node) t)))))))
