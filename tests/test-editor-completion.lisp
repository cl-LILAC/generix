;;;; Comprehensive test suite for generic blink.cmp-style autocompletion
;;;; and hover documentation in generix.editor (ui-editor-view + Workbench ui-code-view).

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/core")
(load "tests/test-helpers.lisp")

(defpackage #:generix.test-editor-completion
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:ed #:generix.editor)
                    (#:cv #:generix.canvas)
                    (#:th #:generix.theme)
                    (#:ui #:generix.ui)
                    (#:wb #:generix.workbench)))

(in-package #:generix.test-editor-completion)

(defmacro check (label form)
  `(run-check ,label ,form))

(defun save-canvas-png (canvas path)
  (let* ((w (cv:canvas-width canvas))
         (h (cv:canvas-height canvas))
         (stride (cv:canvas-stride canvas))
         (sap (cv:canvas-sap canvas))
         (raw-path (concatenate 'string path ".rgba"))
         (buf (make-array (* w h 4) :element-type '(unsigned-byte 8))))
    (dotimes (y h)
      (dotimes (x w)
        (let* ((src (+ (* y stride) (* x 4)))
               (dst (* (+ (* y w) x) 4)))
          (setf (aref buf (+ dst 0)) (sb-sys:sap-ref-8 sap (+ src 0))
                (aref buf (+ dst 1)) (sb-sys:sap-ref-8 sap (+ src 1))
                (aref buf (+ dst 2)) (sb-sys:sap-ref-8 sap (+ src 2))
                (aref buf (+ dst 3)) (sb-sys:sap-ref-8 sap (+ src 3))))))
    (with-open-file (out raw-path :direction :output :element-type '(unsigned-byte 8)
                                  :if-exists :supersede)
      (write-sequence buf out))
    (let ((proc (sb-ext:run-program
                 "/usr/bin/python3"
                 (list "-c"
                       (format nil
                               "import struct, zlib, sys
w, h = ~D, ~D
raw = open(sys.argv[1], 'rb').read()
def chunk(tag, data):
    return struct.pack('>I', len(data)) + tag + data + struct.pack('>I', zlib.crc32(tag + data) & 0xffffffff)
rows = b''.join(b'\\x00' + raw[y*w*4:(y+1)*w*4] for y in range(h))
png = b'\\x89PNG\\r\\n\\x1a\\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', w, h, 8, 6, 0, 0, 0)) + chunk(b'IDAT', zlib.compress(rows, 6)) + chunk(b'IEND', b'')
open(sys.argv[2], 'wb').write(png)"
                               w h)
                       raw-path path)
                 :wait t)))
      (ignore-errors (delete-file raw-path))
      (zerop (sb-ext:process-exit-code proc)))))

(defun send-keys (view string &optional (mods 0))
  (loop for ch across string do
    (ui:ui-handle-key view 0 (char-code ch) mods 1)))

(defun run-all ()
  (cv:ensure-fonts-loaded)

  ;; 1. Fuzzy & prefix matcher ranking
  (check "completion-match-score ranks exact > prefix > boundary > fuzzy > nil"
    (let ((s-exact (ed:completion-match-score "euclid" "euclid"))
          (s-pref  (ed:completion-match-score "euc" "euclid"))
          (s-bound (ed:completion-match-score "mp" "minor-pentatonic"))
          (s-sub   (ed:completion-match-score "pent" "minor-pentatonic"))
          (s-miss  (ed:completion-match-score "xyz" "euclid")))
      (and s-exact s-pref s-bound s-sub (null s-miss)
           (> s-exact s-pref s-bound)
           (> s-bound 300))))

  ;; 2. Buffer-local definition & docstring scanner (pure text, no CL:READ)
  (let* ((sample (format nil
                         "(defun make-acid-bass (root &key (cutoff 80) (res 40))~%  \"Generate an acid bassline rooted at ROOT with filter keywords.\"~%  (list root cutoff res))~%~%(defclass synth-voice ()~%  ((freq :initarg :freq))~%  (:documentation \"A polyphonic oscillator voice.\"))~%~%(defvar *master-tempo* 120 \"Global BPM.\")~%~%(defpat :sub-lane (:ch 1) (seq :c2 :g2))~%~%(make-ac"))
         (buf (ed:make-editor-buffer :name "test.lisp" :text sample :syntax :lisp))
         (defs (ed:scan-buffer-definitions (ed:buffer-lines buf) (ed:buffer-revision buf))))
    (check "scan-buffer-definitions parses defun, defclass, defvar and custom def* forms"
      (and (find "make-acid-bass" defs :key (lambda (d) (getf d :name)) :test #'string=)
           (find "synth-voice" defs :key (lambda (d) (getf d :name)) :test #'string=)
           (find "*master-tempo*" defs :key (lambda (d) (getf d :name)) :test #'string=)
           (find "sub-lane" defs :key (lambda (d) (getf d :name)) :test #'string=)))
    (let ((fn-def (find "make-acid-bass" defs :key (lambda (d) (getf d :name)) :test #'string=))
          (cls-def (find "synth-voice" defs :key (lambda (d) (getf d :name)) :test #'string=)))
      (check "Buffer-local defun preserves docstring and &key defaults"
        (and (search "acid bassline" (getf fn-def :doc))
             (assoc "cutoff" (getf fn-def :keys) :test #'string=)
             (string= "80" (cdr (assoc "cutoff" (getf fn-def :keys) :test #'string=)))))
      (check "Buffer-local defclass preserves (:documentation ...)"
        (and (eq (getf cls-def :kind) :class)
             (search "polyphonic oscillator" (getf cls-def :doc))))))

  ;; 3. Enclosing-call &key completion (both live SBCL and buffer-local functions)
  (let* ((prov (ed:make-lisp-completion-provider :packages '(:generix.editor :cl)))
         (buf-local (ed:make-editor-buffer
                     :name "kw-test.lisp"
                     :text (format nil "(defun filter-sweep (sig &key (cutoff 64) (resonance 20))~%  \"Sweep lowpass filter.\"~%  sig)~%(filter-sweep x :c")
                     :syntax :lisp))
         (cands-local (ed:provider-complete prov buf-local 3 18 ":c"))
         (buf-live (ed:make-editor-buffer
                    :name "kw-live.lisp"
                    :text "(make-editor-buffer :na"
                    :syntax :lisp))
         (cands-live (ed:provider-complete prov buf-live 0 23 ":na")))
    (check "Buffer-local &key completion suggests :cutoff with default value and docstring"
      (and cands-local
           (string= ":cutoff" (ed:completion-candidate-text (first cands-local)))
           (search "default 64" (ed:completion-candidate-signature (first cands-local)))
           (search "Sweep lowpass" (ed:completion-candidate-doc (first cands-local)))))
    (check "Live SBCL &key completion suggests :name from sb-introspect:function-lambda-list"
      (and cands-live
           (string= ":name" (ed:completion-candidate-text (first cands-live)))
           (eq (ed:completion-candidate-kind (first cands-live)) :keyword))))

  ;; 4. Package-qualified completion & string/comment guard
  (let* ((prov (ed:make-lisp-completion-provider :packages '(:cl)))
         (buf-pkg (ed:make-editor-buffer :name "pkg.lisp" :text "(cl:mapca" :syntax :lisp))
         (cands-pkg (ed:provider-complete prov buf-pkg 0 9 "cl:mapca"))
         (buf-str (ed:make-editor-buffer :name "str.lisp" :text "\"mapca" :syntax :lisp))
         (view-str (make-instance 'ed:ui-editor-view :buffer buf-str :read-only-p nil :mode :insert)))
    (setf (ed:buffer-cursor-col buf-str) 6)
    (check "Package-qualified cl:mapca resolves CL:MAPCAR with lazy signature and docstring"
      (and cands-pkg
           (find "cl:mapcar" cands-pkg :key #'ed:completion-candidate-text :test #'string=)
           (plusp (length (ed:completion-candidate-signature (first cands-pkg))))
           (plusp (length (ed:completion-candidate-doc (first cands-pkg))))))
    (check "Auto-trigger stays silent inside string literals"
      (not (ed:editor-completion-trigger view-str :manual-p nil))))

  ;; 5. Async callback/LSP provider + stale generation rejection
  (let* ((pending-cb nil)
         (async-prov (ed:make-callback-completion-provider
                      :name "mock-lsp"
                      :complete-fn (lambda (buf line col prefix &key context callback)
                                     (declare (ignore buf line col prefix context))
                                     (setf pending-cb callback)
                                     nil)))
         (buf (ed:make-editor-buffer :name "main.c" :text "prin" :syntax :c))
         (view (make-instance 'ed:ui-editor-view
                              :buffer buf :read-only-p nil :mode :insert
                              :completion-providers (list async-prov)))
         (updated nil))
    (setf (ed:buffer-cursor-col buf) 4)
    (ed:editor-completion-trigger view :manual-p t :on-async-update (lambda () (setf updated t)))
    (let ((item (ed:lsp-item-to-completion-candidate
                 (list :label "printf" :kind :function :detail "int printf(const char *fmt, ...)"
                       :insert-text "printf" :documentation "Formatted output to stdout.")
                 :prefix "prin" :source "lsp:c")))
      (funcall pending-cb (list item)))
    (check "Async LSP provider populates popup and fires invalidate callback"
      (and updated
           (ed:editor-completion-open-p view)
           (= 1 (length (ed:editor-completion-items view)))
           (string= "printf" (ed:completion-candidate-text (aref (ed:editor-completion-items view) 0)))))
    ;; Dismiss bumps generation; stale callback must NOT reopen popup
    (let ((stale-cb pending-cb))
      (ed:editor-completion-dismiss view)
      (funcall stale-cb (list (ed:make-completion-candidate :text "stale" :kind :lsp)))
      (check "Stale async LSP callback after dismiss is safely ignored"
        (not (ed:editor-completion-open-p view)))))

  ;; 6. End-to-end ui-editor-view interaction: auto-trigger, Tab, Enter accept, Esc, K hover
  (let* ((buf (ed:make-editor-buffer
               :name "demo.lisp"
               :text (format nil "(defun pulse-gate (steps &key (rot 0))~%  \"Gate a sequence with STEPS and optional :ROT offset.\"~%  (list steps rot))~%~%(")
               :syntax :lisp))
         (view (make-instance 'ed:ui-editor-view
                              :buffer buf :read-only-p nil :mode :insert
                              :completion-providers (list (ed:make-lisp-completion-provider
                                                           :packages '(:generix.editor :cl)))))
         (root (make-instance 'ui:ui-root :children (list view)))
         (canvas (cv:make-rgba-canvas 640 340))
         (theme (th:active-theme)))
    (unwind-protect
         (progn
           (ui:ui-layout view 0 0 640 340)
           (setf (ui:ui-focused-node root) view
                 (ed:buffer-cursor-line buf) 4
                 (ed:buffer-cursor-col buf) 1)
           ;; Auto-trigger while typing "pul" in insert mode
           (send-keys view "pul")
           (check "Typing in Insert mode auto-triggers completion popup with buffer-local match first"
             (and (ed:editor-completion-open-p view)
                  (plusp (length (ed:editor-completion-items view)))
                  (string= "pulse-gate" (ed:completion-candidate-text (aref (ed:editor-completion-items view) 0)))))
           ;; Render wide 2-pane popup & save PNG for visual verification
           (ui:ui-render view canvas theme root)
           (save-canvas-png canvas "/home/swatson/.gemini/antigravity-cli/brain/a573708f-fcc3-49ca-b102-5a2267e48153/scratch/comp-editor-wide.png")

           ;; 0 B steady-state idle render WITH popup OPEN
           (dotimes (i 8) (ui:ui-render view canvas theme root))
           (let ((before (settled-heap-bytes)))
             (dotimes (i 128) (ui:ui-render view canvas theme root))
             (let ((delta (- (settled-heap-bytes) before)))
               (format t "  [MEM] ui-editor-view 128 renders (popup OPEN): ~D B~%" delta)
               (check "ui-editor-view allocates 0 B across 128 renders with completion popup open"
                 (zerop delta))))

           ;; Enter accepts selected candidate ("pulse-gate") cleanly
           (ui:ui-handle-key view 0 #xff0d 0 1)
           (check "Enter accepts completion candidate and dismisses popup"
             (and (not (ed:editor-completion-open-p view))
                  (string= "(pulse-gate" (aref (ed:buffer-lines buf) 4))))

           ;; Typing " 16 :" triggers &key completion for buffer-local pulse-gate!
           (send-keys view " 16 :")
           (check "Typing ':' inside call auto-triggers &key completion"
             (and (ed:editor-completion-open-p view)
                  (string= ":rot" (ed:completion-candidate-text (aref (ed:editor-completion-items view) 0)))))
           ;; Esc dismisses popup while staying in :insert mode
           (ui:ui-handle-key view 0 #xff1b 0 1)
           (check "First Esc dismisses popup while keeping Insert mode"
             (and (not (ed:editor-completion-open-p view))
                  (eq (ed:editor-mode view) :insert)))

           ;; Second Esc enters Normal mode; K opens hover doc card for pulse-gate
           (ui:ui-handle-key view 0 #xff1b 0 1)
           (setf (ed:buffer-cursor-col buf) 3)
           (ui:ui-handle-key view 0 #x4b 0 1)
           (check "Pressing K in Normal mode opens hover documentation card"
             (and (ed:editor-completion-open-p view)
                  (= 1 (length (ed:editor-completion-items view)))
                  (string= "pulse-gate" (ed:completion-candidate-text (aref (ed:editor-completion-items view) 0)))))
           (ui:ui-render view canvas theme root)
           (save-canvas-png canvas "/home/swatson/.gemini/antigravity-cli/brain/a573708f-fcc3-49ca-b102-5a2267e48153/scratch/comp-hover.png")

           ;; Dismiss hover card and verify 0 B steady-state idle render WITH popup CLOSED
           (ui:ui-handle-key view 0 #xff1b 0 1)
           (dotimes (i 8) (ui:ui-render view canvas theme root))
           (let ((before (settled-heap-bytes)))
             (dotimes (i 128) (ui:ui-render view canvas theme root))
             (let ((delta (- (settled-heap-bytes) before)))
               (format t "  [MEM] ui-editor-view 128 renders (popup CLOSED): ~D B~%" delta)
               (check "ui-editor-view allocates 0 B across 128 renders with completion popup closed"
                 (zerop delta)))))
      (cv:destroy-rgba-canvas canvas)))

  ;; 7. Super-Workbench ui-code-view completion integration + 0 B steady-state gate
  (let* ((app (make-instance 'wb:workbench-app))
         (view (wb:workbench-code app))
         (buf (ed:make-editor-buffer :name "wb-comp.lisp" :text "(map" :syntax :lisp))
         (canvas (cv:make-rgba-canvas 720 380))
         (theme (th:active-theme)))
    (unwind-protect
         (progn
           (wb:ide-install-completion-providers app)
           (setf (wb:code-buffer view) buf
                 (ed:buffer-cursor-line buf) 0
                 (ed:buffer-cursor-col buf) 4
                 (ed:editor-mode view) :insert)
           (ui:ui-layout view 0 0 720 380)
           (setf (ui:ui-focused-node (wb::ui-app-root app)) view)
           (ui:ui-handle-key view 0 #x20 4 1) ; Ctrl+Space manual trigger
           (check "Workbench ui-code-view triggers completion popup via Ctrl+Space"
             (and (ed:editor-completion-open-p view)
                  (>= (length (ed:editor-completion-items view)) 2)))
           ;; Tab advances selection in Workbench instead of moving widget focus while popup is open
           (ui:ui-handle-key view 0 #xff09 0 1)
           (check "Tab cycles candidate inside Workbench ui-code-view while popup is open"
             (eql 1 (ed:editor-completion-selected view)))
           ;; 0 B idle render in Workbench ui-code-view with popup open
           (dotimes (i 8) (ui:ui-render view canvas theme (wb::ui-app-root app)))
           (let ((before (settled-heap-bytes)))
             (dotimes (i 128) (ui:ui-render view canvas theme (wb::ui-app-root app)))
             (let ((delta (- (settled-heap-bytes) before)))
               (format t "  [MEM] ui-code-view 128 renders (popup OPEN): ~D B~%" delta)
               (check "Workbench ui-code-view allocates 0 B across 128 renders with popup open"
                 (zerop delta))))
           ;; Esc closes popup; Tab now returns NIL so focus traversal works normally
           (ui:ui-handle-key view 0 #xff1b 0 1)
           (check "Closed popup restores normal Workbench Tab focus traversal"
             (and (not (ed:editor-completion-open-p view))
                  (null (ui:ui-handle-key view 0 #xff09 0 1)))))
      (cv:destroy-rgba-canvas canvas)))

  (finish-checks "Editor Completion"))

(run-all)
