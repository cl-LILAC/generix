;;;; Side2 Sidebar Harness Emblem / Sigil Tests (0 B steady-state + pixel proof)
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-side2-harness-sigils
  (:use #:cl #:generix.test-helpers #:generix.canvas #:generix.theme #:generix.ui
        #:generix.side2 #:generix.side2-ui))
(in-package #:generix.test-side2-harness-sigils)

(defun %canvas->rgba-octets (canvas)
  (let* ((w (canvas-pixel-width canvas))
         (h (canvas-pixel-height canvas))
         (sap (canvas-sap canvas))
         (out (make-array (* w h 4) :element-type '(unsigned-byte 8))))
    (dotimes (i (* w h) out)
      (let ((off (* i 4)))
        (setf (aref out (+ off 0)) (sb-sys:sap-ref-8 sap (+ off 2))
              (aref out (+ off 1)) (sb-sys:sap-ref-8 sap (+ off 1))
              (aref out (+ off 2)) (sb-sys:sap-ref-8 sap (+ off 0))
              (aref out (+ off 3)) (sb-sys:sap-ref-8 sap (+ off 3)))))))

(defun %measure-alloc (thunk)
  (funcall thunk)
  (let ((b0 (settled-heap-bytes)))
    (funcall thunk)
    (- (settled-heap-bytes) b0)))

(defun %count-ink-pixels (canvas x0 y0 w h bg-rgba)
  (let* ((sap (canvas-sap canvas))
         (pw (canvas-pixel-width canvas))
         (ph (canvas-pixel-height canvas))
         (bg-r (ldb (byte 8 24) bg-rgba))
         (bg-g (ldb (byte 8 16) bg-rgba))
         (bg-b (ldb (byte 8 8) bg-rgba))
         (bg-bgra (logior #xFF000000 (ash bg-r 16) (ash bg-g 8) bg-b))
         (hits 0))
    (loop for py from (max 0 y0) below (min ph (+ y0 h))
          do (loop for px from (max 0 x0) below (min pw (+ x0 w))
                   for pix = (sb-sys:sap-ref-32 sap (* (+ (* py pw) px) 4))
                   unless (= pix bg-bgra)
                     do (incf hits)))
    hits))

(defun %region-signature (canvas x0 y0 w h)
  (let* ((sap (canvas-sap canvas))
         (pw (canvas-pixel-width canvas))
         (ph (canvas-pixel-height canvas))
         (acc 0))
    (loop for py from (max 0 y0) below (min ph (+ y0 h))
          for ry from 0
          do (loop for px from (max 0 x0) below (min pw (+ x0 w))
                   for rx from 0
                   for pix = (sb-sys:sap-ref-32 sap (* (+ (* py pw) px) 4))
                   do (setf acc (logand #x3FFFFFFF
                                        (logxor (* acc 131) pix (+ (* ry 31) rx))))))
    acc))

(defun %make-test-fixture ()
  (let* ((ep (make-instance 'side2-endpoint :name "local" :socket-path "/tmp/none"))
         (daemon (make-instance 'side2-daemon :id 901 :endpoint ep))
         (space (make-instance 'side2-space :daemon daemon :id 10))
         (tab (make-instance 'side2-tab :daemon daemon :id 20))
         (t-agy (make-instance 'side2-terminal :daemon daemon :id 101))
         (t-codex (make-instance 'side2-terminal :daemon daemon :id 102))
         (t-claude (make-instance 'side2-terminal :daemon daemon :id 103))
         (t-other (make-instance 'side2-terminal :daemon daemon :id 104))
         (t-nano (make-instance 'side2-terminal :daemon daemon :id 106))
         (t-shell (make-instance 'side2-terminal :daemon daemon :id 105))
         (a-agy (make-instance 'side2-agent :daemon daemon :id 101))
         (a-codex (make-instance 'side2-agent :daemon daemon :id 102))
         (a-claude (make-instance 'side2-agent :daemon daemon :id 103))
         (a-nano (make-instance 'side2-agent :daemon daemon :id 106))
         (a-other (make-instance 'side2-agent :daemon daemon :id 104))
         (p-agy (make-instance 'side2-pane :daemon daemon :id 101))
         (p-codex (make-instance 'side2-pane :daemon daemon :id 102))
         (p-claude (make-instance 'side2-pane :daemon daemon :id 103))
         (p-other (make-instance 'side2-pane :daemon daemon :id 104))
         (p-nano (make-instance 'side2-pane :daemon daemon :id 106))
         (p-shell (make-instance 'side2-pane :daemon daemon :id 105)))
    (setf (endpoint-state ep) :connected
          (endpoint-synced-p ep) t
          (endpoint-daemon ep) daemon
          (side2-space-name space) "generix-work"
          (side2-space-active-tab-id space) 20
          (side2-tab-space tab) space
          (side2-tab-title tab) "agents"
          (side2-terminal-alive-p t-agy) t
          (side2-terminal-alive-p t-codex) t
          (side2-terminal-alive-p t-claude) t
          (side2-terminal-alive-p t-other) t
          (side2-terminal-alive-p t-shell) t
          (side2-agent-harness a-agy) "agy"
          (side2-agent-state a-agy) :working
          (side2-agent-detail a-agy) "Working"
          (side2-agent-harness a-codex) "codex"
          (side2-agent-state a-codex) :idle
          (side2-agent-detail a-codex) "Ready"
          (side2-agent-harness a-claude) "claude"
          (side2-agent-state a-claude) :blocked
          (side2-agent-detail a-claude) "Approve"
          (side2-agent-harness a-other) "aider"
          (side2-agent-state a-other) :idle
          (side2-agent-detail a-other) "Ready"
          (side2-pane-tab p-agy) tab (side2-pane-terminal p-agy) t-agy
          (side2-pane-name p-agy) "wb-dev2" (side2-pane-harness p-agy) "agy" (side2-pane-active-p p-agy) t
          (side2-pane-tab p-codex) tab (side2-pane-terminal p-codex) t-codex
          (side2-pane-name p-codex) "folio-app" (side2-pane-harness p-codex) "codex"
          (side2-pane-tab p-claude) tab (side2-pane-terminal p-claude) t-claude
          (side2-pane-name p-claude) "docs-fix" (side2-pane-harness p-claude) "claude"
          (side2-pane-tab p-other) tab (side2-pane-terminal p-other) t-other
          (side2-pane-name p-other) "helper" (side2-pane-harness p-other) "aider"
          (side2-terminal-alive-p t-nano) t
          (side2-agent-harness a-nano) "Nanocoder" (side2-agent-state a-nano) :idle
          (side2-pane-tab p-nano) tab (side2-pane-terminal p-nano) t-nano
          (side2-pane-name p-nano) "nanocoder" (side2-pane-harness p-nano) "nanocoder"
          (side2-pane-tab p-shell) tab (side2-pane-terminal p-shell) t-shell
          (side2-pane-name p-shell) "zsh" (side2-pane-harness p-shell) "shell"
          (side2-daemon-spaces daemon) (list space)
          (side2-space-tabs space) (list tab)
          (side2-tab-panes tab) (list p-agy p-codex p-claude p-other p-nano p-shell)
          (side2-daemon-terminals daemon) (list t-agy t-codex t-claude t-other t-nano t-shell)
          (side2-daemon-agents daemon) (list a-agy a-codex a-claude a-nano a-other))
    (dolist (obj (list space tab t-agy t-codex t-claude t-other t-nano t-shell a-agy a-codex a-claude a-nano a-other))
      (setf (gethash (cons (type-of obj) (side2-object-id obj))
                     (generix.side2::%daemon-tables daemon))
            obj))
    (values daemon space tab p-agy p-codex p-claude p-other p-nano p-shell t-agy t-codex t-claude t-other t-shell)))

(defun run-tests ()
  ;; Loading the DSO alone leaves the bitmap renderer drawing question
  ;; marks for the Unicode status glyphs in these captures.
  (generix.canvas:ensure-fonts-loaded)
  (with-checks ("Side2 Sidebar Harness Sigils & Emblems")
    ;; 1. Docstring audit for newly exported symbols
    (let ((missing (generix.workbench:audit-exported-docstrings '(:generix.side2-ui))))
      (run-check "Newly exported harness sigil/emblem symbols have docstrings"
        (and (not (find 'side2-node-harness-kind missing :key #'second))
             (not (find 'side2-harness-sigil missing :key #'second))
             (not (find 'paint-side2-harness-emblem missing :key #'second)))))

    ;; 2. Harness normalization, sigil mapping, and object resolution
    (multiple-value-bind (daemon space tab p-agy p-codex p-claude p-other p-nano p-shell
                                 t-agy t-codex t-claude t-other t-shell)
        (%make-test-fixture)
      (declare (ignore t-codex t-claude t-other))
      (let ((unread-agy (make-instance 'side2-unread-entry :terminal t-agy :pane p-agy :space-name "generix-work"))
            (unread-shell (make-instance 'side2-unread-entry :terminal t-shell :pane p-shell :space-name "generix-work")))
        (run-check "side2-node-harness-kind resolves :agy, :codex, :claude, :other, and NIL for shells/containers"
          (and (eq :agy (side2-node-harness-kind p-agy))
               (eq :codex (side2-node-harness-kind p-codex))
               (eq :claude (side2-node-harness-kind p-claude))
               (eq :other (side2-node-harness-kind p-other))
               (eq :nanocoder (side2-node-harness-kind p-nano))
               (null (side2-node-harness-kind p-shell))
               (null (side2-node-harness-kind daemon))
               (null (side2-node-harness-kind space))
               (null (side2-node-harness-kind tab))
               (eq :agy (side2-node-harness-kind unread-agy))
               (null (side2-node-harness-kind unread-shell))))
        (run-check "side2-harness-sigil returns distinct Unicode and ASCII sigils"
          (and (string= "✳" (side2-harness-sigil :claude))
               (string= "*" (side2-harness-sigil :claude :ascii-p t))
               (string= ">_" (side2-harness-sigil :codex))
               (string= ">_" (side2-harness-sigil :codex :ascii-p t))
               (string= "✦" (side2-harness-sigil :agy))
               (string= "+" (side2-harness-sigil :agy :ascii-p t))
               (string= "N" (side2-harness-sigil :nanocoder))
               (string= "N" (side2-harness-sigil :nanocoder :ascii-p t))
               (string= "◇" (side2-harness-sigil :other))
               (null (side2-harness-sigil nil)))))

      ;; 3. Direct emblem rendering pixel distinctiveness + 1.0x / 1.5x HiDPI + 0 B gate
      (let* ((theme (find-theme :litho-charcoal))
             (bg (theme-well-base theme))
             (ink (theme-semantic-fg theme :fg :surface :well))
             (kinds '(:agy :codex :claude :other :nanocoder)))
        ;; Use one ink for all harnesses so color alone cannot pass the check.
        (dolist (scale '(256 384))
          (let* ((c (make-rgba-canvas 64 24 :scale-fp scale))
                 (hi (= scale 384))
                 (x (if hi 12 8)) (y (if hi 6 4)) (size (if hi 24 16))
                 (signatures nil))
            (dolist (kind kinds)
              (canvas-fill-rect c 0 0 64 24 bg)
              (paint-side2-harness-emblem c 16 12 5 kind ink)
              (when (> (%count-ink-pixels c x y size size bg) (if hi 27 12))
                (pushnew (%region-signature c x y size size) signatures)))
            (run-check (format nil "All 5 vector harness emblems paint non-empty, distinct silhouettes at ~Ax"
                               (if hi "1.5" "1"))
              (= (length kinds) (length signatures)))
            (let ((bytes (%measure-alloc
                          (lambda ()
                            (dotimes (i 64)
                              (dolist (kind kinds)
                                (paint-side2-harness-emblem c 16 12 5 kind ink)))))))
              (run-check (format nil "320 emblem paints at ~Ax allocate 0 B (got ~D B)"
                                 (if hi "1.5" "1") bytes)
                (zerop bytes))))))

      ;; 4. Full side2-nav-tree render + visual PNG capture + 0 B steady-state gate on dark & light themes
      (let* ((tree (make-instance 'side2-nav-tree :fit-viewport-p t))
             (root (make-instance 'ui-root))
             (rows (list (list* daemon "local  CONNECTED"
                                (list (list* space "generix-work  ★"
                                             (list (list* tab "agents"
                                                          (list (list p-agy "wb-dev2  RUN")
                                                                (list p-codex "folio-app  IDLE")
                                                                (list p-claude "docs-fix  ASK")
                                                                (list p-other "helper  IDLE")
                                                                (list p-nano "nanocoder  IDLE")
                                                                (list p-shell "zsh"))))))))))
        (ui-attach root tree)
        (setf (generix.ui::tree-expanded tree) (list daemon space tab)
              (ui-rows tree) rows
              (ui-value tree) p-codex)
        (ui-layout tree 0 0 280 272)
        (dolist (pair (list (cons :litho-charcoal "build/side2-harness-dark.png")
                            (cons :litho-stone "build/side2-harness-light.png")
                            (cons :motif-crimson "build/side2-harness-motif.png")))
          (let* ((theme (find-theme (car pair)))
                 (canvas (make-rgba-canvas 280 272)))
            (ui-render tree canvas theme root)
            (write-rgba-png (cdr pair) (%canvas->rgba-octets canvas) 280 272)
            (let ((bytes (%measure-alloc
                          (lambda ()
                            (dotimes (i 64)
                              (ui-render tree canvas theme root))))))
              (run-check (format nil "64 steady-state side2-nav-tree renders with harness emblems on ~A allocate 0 B (got ~D B)"
                                 (car pair) bytes)
                (zerop bytes)))))))))

(run-tests)
