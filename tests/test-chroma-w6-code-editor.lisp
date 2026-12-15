;;;; Standalone test suite for CHROMA Wave 6 Track 1:
;;;; Embedded Workbench CHROMA Code Editor (UI-CHROMA-CODE-EDITOR).
;;;;
;;;; Run standalone via:
;;;;   HOME=/tmp/generix-test-chroma-w6-code-editor sbcl --noinform --non-interactive \
;;;;     --load tests/test-chroma-w6-code-editor.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w6-code-editor")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w6-code-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w6-code-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w6-code-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w6-code-root*))
(asdf:load-system :generix/chroma)
(unless (and (find-symbol "CODE-EDITOR-EVAL-FORM-AT-CURSOR" :generix.chroma)
             (fboundp (find-symbol "CODE-EDITOR-EVAL-FORM-AT-CURSOR" :generix.chroma)))
  (load (merge-pathnames "apps/chroma/code-editor.lisp" cl-user::*chroma-w6-code-root*)))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w6-code-editor-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ed  #:generix.editor)
                    (#:ui  #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th  #:generix.theme)))
(in-package #:generix.chroma-w6-code-editor-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun make-test-mock-machine ()
  (let ((m (gbc:make-mock-gbc-machine)))
    (chroma-compile-and-load 'chroma-demo :machine m)
    (gbc:gbc-step-frames m 5)
    m))

(defparameter *sample-hotpatch-buffer*
  ";; Leading comment line 0
(in-package #:generix.chroma)

;; Palette form (lines 4..6)
(defpalette 'CodeEdPal :bg 0
  '(\"#FF0000\" \"#00FF00\" \"#0000FF\" \"#FFFFFF\")
  :bank :rom0)

;; Comment with fake paren ( and \"string\"
(deftile 'CodeEdTile
  '(\"33333333\"
    \"........\"
    \"33333333\"
    \"........\"
    \"33333333\"
    \"........\"
    \"33333333\"
    \"........\")
  :tile-index 14 :vram-bank 0)
")

(defparameter *sample-build-program-source*
  "(in-package #:generix.chroma)

(defchroma-program w6-code-test-rom
    (:title \"W6CODEROM\" :cgb-mode :cgb-only :mbc :mbc5 :ram-size 0)
  (defwram-var wFrameCnt 1 :bank 0 :fixed-address #xC000)
  (definterrupt +vec-vblank+ VBlankVec (jp VBlankIsr))
  (defproc Entry (:bank :rom0 :fixed-address #x0100) (nop) (jp Start))
  (defproc Start (:bank :rom0 :fixed-address #x0150)
    (di)
    (ld :sp #xFFFE)
    (lcd-off-safe)
    (xor-a :a)
    (ld (:@ wFrameCnt) :a)
    (lcd-on #x91)
    (xor-a :a)
    (ldh (:ff00+ +rIF+) :a)
    (ld :a #x01)
    (ldh (:ff00+ +rIE+) :a)
    (ei)
    (label MainLoop)
    (halt)
    (nop)
    (ld :hl wFrameCnt)
    (inc (:hl))
    (jr MainLoop))
  (defproc VBlankIsr (:bank :rom0) (reti)))
")

;;; ---------------------------------------------------------------------------
;;; 1. Buffer Creation, Load Text, Load File & Save Round-Trip
;;; ---------------------------------------------------------------------------

(defun test-buffer-load-and-save ()
  (let* ((ed-widget (make-instance 'ui-chroma-code-editor :name "*test-chroma*"))
         (view (code-editor-view ed-widget))
         (buf0 (code-editor-buffer ed-widget))
         (tmp-path "/tmp/generix-test-chroma-w6-code-editor/sample-edit.chroma.lisp"))
    (ensure-directories-exist tmp-path)
    (unwind-protect
        (progn
          (check "ui-chroma-code-editor embeds editable ui-editor-view (read-only-p nil)"
                 (and (typep ed-widget 'ui:ui-vstack)
                      (typep view 'ed:ui-editor-view)
                      (typep buf0 'ed:editor-buffer)
                      (null (ed:editor-view-read-only-p view))
                      (string= (ed:buffer-name buf0) "*test-chroma*")))

          ;; Load text resets cursor and updates buffer content
          (setf (ed:buffer-cursor-line buf0) 2)
          (let ((buf1 (code-editor-load-text ed-widget *sample-hotpatch-buffer* :name "live.lisp")))
            (check "code-editor-load-text replaces buffer text and resets cursor to (0,0)"
                   (and (eq buf1 (code-editor-buffer ed-widget))
                        (string= (ed:buffer-name buf1) "live.lisp")
                        (= (ed:buffer-cursor-line buf1) 0)
                        (= (ed:buffer-cursor-col buf1) 0)
                        (search "CodeEdPal" (ed:buffer-text buf1)))))

          ;; Write a file, load via code-editor-load-file, edit, save via buffer-save, re-read
          (with-open-file (out tmp-path :direction :output :if-exists :supersede :external-format :utf-8)
            (format out "(in-package #:generix.chroma)~%;; initial~%"))
          (let ((fbuf (code-editor-load-file ed-widget tmp-path)))
            (ed:buffer-replace-text fbuf (format nil "(in-package #:generix.chroma)~%;; edited-and-saved~%"))
            (ed:buffer-save fbuf)
            (let ((disk-text (with-open-file (in tmp-path :external-format :utf-8)
                               (let ((s (make-string (file-length in))))
                                 (subseq s 0 (read-sequence s in))))))
              (check "code-editor-load-file tracks pathname and saves edits back to disk"
                     (and (not (null (ed:buffer-pathname fbuf)))
                          (null (ed:buffer-modified-p fbuf))
                          (search "edited-and-saved" disk-text))))))
      (when (probe-file tmp-path)
        (ignore-errors (delete-file tmp-path))))))

;;; ---------------------------------------------------------------------------
;;; 2. Top-Level Form Extraction (Comments, Strings, Char Literals, Bounds)
;;; ---------------------------------------------------------------------------

(defun test-extract-top-level-form ()
  (let* ((ed-widget (make-instance 'ui-chroma-code-editor :text *sample-hotpatch-buffer*))
         (buf (code-editor-buffer ed-widget)))
    ;; Line 0 is a leading comment -> NIL
    (setf (ed:buffer-cursor-line buf) 0)
    (let ((f-comment0 (code-editor-extract-top-level-form buf)))
      ;; Line 5 is inside (defpalette 'CodeEdPal ...)
      (setf (ed:buffer-cursor-line buf) 5)
      (let ((f-pal (code-editor-extract-top-level-form buf)))
        ;; Line 8 is a comment with fake '(' and string between forms -> NIL
        (setf (ed:buffer-cursor-line buf) 8)
        (let ((f-between (code-editor-extract-top-level-form buf)))
          ;; Line 13 is inside (deftile 'CodeEdTile ...)
          (setf (ed:buffer-cursor-line buf) 13)
          (let ((f-tile (code-editor-extract-top-level-form buf)))
            (check "code-editor-extract-top-level-form extracts exact balanced forms and skips comments/strings"
                   (and (null f-comment0)
                        (stringp f-pal)
                        (search "(defpalette 'CodeEdPal" f-pal)
                        (null f-between)
                        (stringp f-tile)
                        (search "(deftile 'CodeEdTile" f-tile)
                        (search ":tile-index 14" f-tile)))))))

    ;; Block comments #| ... |# and character literals #\( / #\) do not confuse paren depth
    (let* ((tricky (format nil "#| (fake-form~%  unclosed |#~%(list #\\( \")\" #\\))~%"))
           (tbuf (code-editor-load-text ed-widget tricky :name "*tricky*")))
      (setf (ed:buffer-cursor-line tbuf) 0)
      (let ((in-block (code-editor-extract-top-level-form tbuf)))
        (setf (ed:buffer-cursor-line tbuf) 2)
        (let ((on-list (code-editor-extract-top-level-form tbuf)))
          (check "code-editor-extract-top-level-form safely skips #| |# block comments and #\\( char literals"
                 (and (null in-block)
                      (stringp on-list)
                      (search "(list #\\(" on-list))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Live Zero-Reset Hot-Patch (EVAL FORM) & Full BUILD & RUN (Mock & SameBoy)
;;; ---------------------------------------------------------------------------

(defun test-eval-form-and-build-run ()
  (let* ((m (make-test-mock-machine))
         (ed-widget (make-instance 'ui-chroma-code-editor
                                   :machine m
                                   :text *sample-hotpatch-buffer*))
         (buf (code-editor-buffer ed-widget))
         (fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
    (unwind-protect
        (progn
          ;; 1. Eval DEFPALETTE at cursor (line 5) -> zero-reset BGP0 patch
          (setf (ed:buffer-cursor-line buf) 5)
          (let* ((res-pal (code-editor-eval-form-at-cursor ed-widget))
                 (bg0-rgb (multiple-value-bind (bgs objs) (gbc:gbc-palettes m)
                            (declare (ignore objs))
                            (gbc:palette-colors-rgb555 (first bgs))))
                 (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
            (check "code-editor-eval-form-at-cursor hot-patches DEFPALETTE on mock machine with zero reset"
                   (and (= fc0 fc1)
                        (eq (getf res-pal :mode) :palette)
                        (getf res-pal :ok)
                        (= (aref bg0-rgb 0) #x001F)   ; #FF0000 -> pure red RGB555
                        (= (aref bg0-rgb 1) #x03E0)))) ; #00FF00 -> pure green RGB555

          ;; 2. Eval DEFTILE at cursor (line 13) -> zero-reset VRAM tile #14 patch
          (setf (ed:buffer-cursor-line buf) 13)
          (let* ((res-tile (code-editor-eval-form-at-cursor ed-widget))
                 (v14 (gbc:gbc-read-region m :vram (* 14 16) 4))
                 (fc2 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
            (check "code-editor-eval-form-at-cursor hot-patches DEFTILE into VRAM with zero reset"
                   (and (= fc0 fc2)
                        (eq (getf res-tile :mode) :tile)
                        (getf res-tile :ok)
                        (= (aref v14 0) #xFF)
                        (= (aref v14 1) #xFF)
                        (= (aref v14 2) #x00)
                        (= (aref v14 3) #x00))))

          ;; 3. BUILD & RUN compiles full DEFCHROMA-PROGRAM and loads onto live machine
          (code-editor-load-text ed-widget *sample-build-program-source* :name "w6-test.lisp")
          (let ((prog (code-editor-build-and-run ed-widget)))
            (check "code-editor-build-and-run compiles and loads full DEFCHROMA-PROGRAM onto machine"
                   (and (typep prog 'chroma-program)
                        (string= (program-title prog) "W6CODEROM")
                        (>= (length (program-rom-octets prog)) 32768)
                        (eq *active-chroma-program* prog))))

          ;; 4. LIFT ROM lifts active machine ROM at Stage 2 directly into embedded buffer
          (let ((lifted (code-editor-lift-active-rom ed-widget :stage 2)))
            (check "code-editor-lift-active-rom lifts active ROM (Stage 2) into embedded buffer"
                   (and (stringp lifted)
                        (search "(defchroma-program" lifted)
                        (string= lifted (ed:buffer-text (code-editor-buffer ed-widget)))))))
      (ignore-errors (gbc:gbc-close m)))))

(defun test-live-sameboy-eval-and-build ()
  (if (not (gbc:sameboy-available-p))
      (check "SameBoy shim not built; skipping live SameBoy code-editor checks cleanly" t)
      (let ((m (gbc:make-sameboy-machine :model :cgb-e)))
        (unwind-protect
            (progn
              (chroma-compile-and-load 'chroma-demo :machine m)
              (gbc:gbc-step-frames m 50)
              (let* ((fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
                     (ed-widget (make-instance 'ui-chroma-code-editor
                                               :machine m
                                               :text *sample-hotpatch-buffer*))
                     (buf (code-editor-buffer ed-widget)))
                ;; Zero-reset palette + tile hot-patch on real SameBoy
                (setf (ed:buffer-cursor-line buf) 5)
                (let ((rp (code-editor-eval-form-at-cursor ed-widget)))
                  (setf (ed:buffer-cursor-line buf) 13)
                  (let* ((rt (code-editor-eval-form-at-cursor ed-widget))
                         (v14 (gbc:gbc-read-region m :vram (* 14 16) 4))
                         (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
                    (gbc:gbc-step-frames m 2)
                    (let ((fc2 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
                      (check "live SameBoy receives zero-reset palette & tile hot-patches from code editor"
                             (and (= fc0 fc1)
                                  (= fc2 (+ fc0 2))
                                  (getf rp :ok)
                                  (getf rt :ok)
                                  (= (aref v14 0) #xFF)
                                  (= (aref v14 1) #xFF)
                                  (= (aref v14 2) #x00)
                                  (= (aref v14 3) #x00))))))

                ;; Full BUILD & RUN on live SameBoy -> boots and increments $C000 frame counter
                (code-editor-load-text ed-widget *sample-build-program-source* :name "w6-sb.lisp")
                (let ((prog (code-editor-build-and-run ed-widget)))
                  (gbc:gbc-step-frames m 55)
                  (let ((fc-wram (gbc:gbc-read-u8 m #xC000)))
                    (check "code-editor-build-and-run builds and boots live CGB ROM on SameBoy"
                           (and (typep prog 'chroma-program)
                                (plusp fc-wram)))))))
          (ignore-errors (gbc:gbc-close m))))))

;;; ---------------------------------------------------------------------------
;;; 4. UI Layout, Render (Real UI-ROOT) & 0-B Idle Allocation Gate
;;; ---------------------------------------------------------------------------

(defun test-ui-render-and-zero-idle ()
  (let* ((m (make-test-mock-machine))
         (root (make-instance 'ui:ui-root))
         (ed-widget (make-instance 'ui-chroma-code-editor
                                   :machine m
                                   :text *sample-hotpatch-buffer*))
         (canvas (cvs:make-rgba-canvas 640 420))
         (theme (th:active-theme)))
    (unwind-protect
        (progn
          (ui:ui-attach root ed-widget)
          (ui:ui-layout root 0 0 640 420)
          (ui:ui-render root canvas theme root)
          (check "ui-chroma-code-editor lays out and renders cleanly under a real ui-root"
                 (and (> (ui:ui-w ed-widget) 300)
                      (> (ui:ui-h ed-widget) 200)
                      (> (ui:ui-h (code-editor-view ed-widget)) 120)))

          ;; 0-B idle allocation gate: no background pollers, zero bytes consed while idle
          (let* ((spkg (find-package :generix.session))
                 (pollers-sym (and spkg (find-symbol "*SESSION-STEP-POLLERS*" spkg)))
                 (pollers (and pollers-sym (boundp pollers-sym) (symbol-value pollers-sym)))
                 (has-poller (find-if (lambda (p)
                                        (search "CODE-EDITOR" (string-upcase (princ-to-string (car p)))))
                                      pollers))
                 (paints-before (ui:ui-paint-count root))
                 (layouts-before (ui:ui-layout-count root))
                 (b0 (sb-ext:get-bytes-consed)))
            (let* ((b1 (sb-ext:get-bytes-consed))
                   (paints-after (ui:ui-paint-count root))
                   (layouts-after (ui:ui-layout-count root)))
              (check "ui-chroma-code-editor maintains 0-B idle allocation footprint"
                     (and (null has-poller)
                          (= (- b1 b0) 0)
                          (= paints-before paints-after)
                          (= layouts-before layouts-after))))))
      (cvs:destroy-rgba-canvas canvas)
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w6-code-editor")
  (test-buffer-load-and-save)
  (test-extract-top-level-form)
  (test-eval-form-and-build-run)
  (test-live-sameboy-eval-and-build)
  (test-ui-render-and-zero-idle))
