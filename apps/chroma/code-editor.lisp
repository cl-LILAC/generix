;;;; CHROMA Wave 6 Track 1: Embedded Workbench CHROMA Code Editor (HACK -> CODE).
;;;;
;;;; Reuses Generix Super-Workbench's real editable GENERIX.EDITOR:UI-EDITOR-VIEW
;;;; (Evil Normal/Insert/Visual modes, /search, :w save, Wayland clipboard yank,
;;;; and Lisp syntax highlighting) inside a Motif UI-VSTACK with live CHROMA
;;;; hot-patching, full ROM Build & Run, and Stage-2 CDL ROM Lifting.
;;;;
;;;; Exported API:
;;;;   - UI-CHROMA-CODE-EDITOR (UI-VSTACK subclass, 0 B idle)
;;;;   - CODE-EDITOR-VIEW, CODE-EDITOR-BUFFER
;;;;   - CODE-EDITOR-LOAD-TEXT, CODE-EDITOR-LOAD-FILE
;;;;   - CODE-EDITOR-LIFT-ACTIVE-ROM
;;;;   - CODE-EDITOR-EXTRACT-TOP-LEVEL-FORM
;;;;   - CODE-EDITOR-EVAL-FORM-AT-CURSOR
;;;;   - CODE-EDITOR-BUILD-AND-RUN

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Built-in Starter Templates & Machine/Studio Resolution
;;; ---------------------------------------------------------------------------

(defparameter *%chroma-code-starter-text*
  ";;;; CHROMA Live Code Buffer (Evil keys · EVAL FORM · BUILD & RUN · :w)
(in-package #:generix.chroma)

;; Place cursor inside any top-level form and press EVAL FORM for zero-reset hot-patch:
(defpalette 'LiveBg0 :bg 0
  '(\"#182034\" \"#385078\" \"#78B0E8\" \"#F0F8FF\")
  :bank :rom0)

(deftile 'LiveTile0
  '(\"33333333\"
    \"31111113\"
    \"31222213\"
    \"31233213\"
    \"31233213\"
    \"31222213\"
    \"31111113\"
    \"33333333\")
  :bank :rom0)
")

(defparameter *%chroma-demo-fallback-source*
  ";;;; Minimal Self-Contained CHROMA Demo ROM
(in-package #:generix.chroma)

(defchroma-program chroma-inline-demo
    (:title \"CHROMACODE\" :cgb-mode :cgb-only :mbc :mbc5 :ram-size 0)
  (defwram-var wFrame 1 :bank 0 :fixed-address #xC000)
  (definterrupt +vec-vblank+ VBlankVec (jp VBlankIsr))
  (defproc Entry (:bank :rom0 :fixed-address #x0100) (nop) (jp Start))
  (defproc Start (:bank :rom0 :fixed-address #x0150)
    (di)
    (ld :sp #xFFFE)
    (lcd-off-safe)
    (xor-a :a)
    (ld (:@ wFrame) :a)
    (load-cgb-bg-palettes InlineBgPal 8)
    (copy-bytes InlineTile +vram-tiles+ 16)
    (fill-bytes +vram-map0+ 0 1024)
    (lcd-on #x91)
    (xor-a :a)
    (ldh (:ff00+ +rIF+) :a)
    (ld :a #x01)
    (ldh (:ff00+ +rIE+) :a)
    (ei)
    (label MainLoop)
    (halt)
    (nop)
    (ld :hl wFrame)
    (inc (:hl))
    (jr MainLoop))
  (defproc VBlankIsr (:bank :rom0) (reti))
  (defpalette 'InlineBgPal :bg 0
    '(\"#102038\" \"#3878B8\" \"#88D0F8\" \"#F8F8FF\") :bank :rom0)
  (deftile 'InlineTile
    '(\".111111.\" \"12222221\" \"12333321\" \"123..321\"
      \"123..321\" \"12333321\" \"12222221\" \".111111.\")
    :bank :rom0))
")

(defun %code-editor-resolve-studio (ed)
  (or (and ed (code-editor-app ed))
      (and (boundp 'gbc:*active-gbc-studio*) gbc:*active-gbc-studio*)))

(defun %code-editor-resolve-machine (ed)
  "Resolve live GBC machine from ED's :MACHINE, (GBC:STUDIO-MACHINE APP),
or GBC:*ACTIVE-GBC-STUDIO*."
  (or (and ed (code-editor-machine ed))
      (let ((app (and ed (code-editor-app ed))))
        (and app (fboundp 'gbc:studio-machine) (ignore-errors (gbc:studio-machine app))))
      (and (boundp 'gbc:*active-gbc-studio*)
           gbc:*active-gbc-studio*
           (fboundp 'gbc:studio-machine)
           (ignore-errors (gbc:studio-machine gbc:*active-gbc-studio*)))))

(defun %code-editor-find-repo-file (rel-path)
  "Locate REL-PATH relative to the :GENERIX ASDF system directory or *DEFAULT-PATHNAME-DEFAULTS*."
  (let ((asd-dir (ignore-errors (asdf:system-source-directory :generix))))
    (or (and asd-dir (probe-file (merge-pathnames rel-path asd-dir)))
        (probe-file rel-path))))

(defun %code-editor-read-utf8-file (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let ((buf (make-string (file-length in))))
      (let ((n (read-sequence buf in)))
        (if (= n (length buf)) buf (subseq buf 0 n))))))

;;; ---------------------------------------------------------------------------
;;; 2. Widget Class: UI-CHROMA-CODE-EDITOR (UI-VSTACK Subclass, 0 B Idle)
;;; ---------------------------------------------------------------------------

(defclass ui-chroma-code-editor (generix.ui:ui-vstack)
  ((app          :initarg :app       :initform nil :accessor code-editor-app)
   (live-machine :initarg :machine   :initform nil :accessor code-editor-machine)
   (editor-view  :initform nil       :accessor code-editor-view)
   (action-bar   :initform nil       :accessor %code-editor-action-bar)
   (status-label :initform nil       :accessor %code-editor-status-label)
   (on-status    :initarg :on-status :initform nil :accessor code-editor-on-status)
   (last-result  :initform nil       :accessor %code-editor-last-result)
   (last-status  :initform ""        :accessor %code-editor-last-status))
  (:default-initargs :gap 4 :padding 4 :weight 1 :min-w 360 :min-h 240)
  (:documentation "Embedded Workbench CHROMA Lisp editor (UI-VSTACK) with live
EVAL FORM hot-patching, full BUILD & RUN compilation, Stage-2 ROM lifting, and 0 B idle cost."))

(defun code-editor-buffer (ed)
  "Return the underlying editable GENERIX.EDITOR:EDITOR-BUFFER for ED."
  (check-type ed ui-chroma-code-editor)
  (generix.editor:editor-view-buffer (code-editor-view ed)))

(defun %code-editor-set-status (ed msg)
  (let ((text (or msg "")))
    (setf (%code-editor-last-status ed) text)
    (let ((lbl (%code-editor-status-label ed)))
      (when lbl
        (setf (generix.ui:ui-label-text lbl) text)
        (generix.ui:ui-invalidate lbl)))
    (when (code-editor-on-status ed)
      (funcall (code-editor-on-status ed) text))
    text))

(defun %code-editor-save-buffer (ed)
  (let* ((buf (code-editor-buffer ed))
         (path (generix.editor:buffer-pathname buf)))
    (if path
        (handler-case
            (let ((saved (generix.editor:buffer-save buf)))
              (%code-editor-set-status ed (format nil "Saved ~A" (namestring saved)))
              (generix.ui:ui-invalidate (code-editor-view ed))
              saved)
          (error (e)
            (%code-editor-set-status ed (format nil "Save error: ~A" e))
            nil))
        (progn
          (%code-editor-set-status ed "No file path — load a file or use :w <path>")
          nil))))

(defun %code-editor-open-in-workbench (ed)
  (let* ((buf (code-editor-buffer ed))
         (path (generix.editor:buffer-pathname buf))
         (wb-pkg (find-package :generix.workbench))
         (open-cmd (and wb-pkg (find-symbol "OPEN-WORKBENCH" wb-pkg)))
         (open-at-fn (and wb-pkg (find-symbol "OPEN-FILE-AT-LINE" wb-pkg))))
    (handler-case
        (cond
          ((and path open-at-fn (fboundp open-at-fn)
                open-cmd (proto:find-command open-cmd))
           (let ((win (proto:invoke-command open-cmd nil)))
             (when win
               (funcall open-at-fn win path (1+ (generix.editor:buffer-cursor-line buf)))))
           (%code-editor-set-status ed (format nil "Opened ~A in Workbench" (file-namestring path)))
           t)
          ((and open-cmd (proto:find-command open-cmd))
           (proto:invoke-command open-cmd nil)
           (%code-editor-set-status ed "Opened Super-Workbench")
           t)
          (t
           (%code-editor-set-status ed "Workbench unavailable in standalone mode")
           nil))
      (error (e)
        (%code-editor-set-status ed (format nil "Workbench open skipped: ~A" e))
        nil))))

(defun %code-editor-load-builtin (ed rel-path fallback-text fallback-name)
  (let ((found (%code-editor-find-repo-file rel-path)))
    (if found
        (code-editor-load-file ed found)
        (code-editor-load-text ed fallback-text :name fallback-name))))

(defmethod initialize-instance :after ((ed ui-chroma-code-editor)
                                       &key (text nil text-p) (name "*chroma*") pathname)
  (let* ((initial-text (if text-p (or text "") *%chroma-code-starter-text*))
         (buf (generix.editor:make-editor-buffer
               :name (or name "*chroma*")
               :pathname (when pathname (pathname pathname))
               :text initial-text
               :syntax :lisp))
         (status-lbl (make-instance 'generix.ui:ui-label
                                    :text (format nil "CODE: ~A (~D lines) — ready"
                                                  (generix.editor:buffer-name buf)
                                                  (length (generix.editor:buffer-lines buf)))
                                    :font :mono-small))
         (view (make-instance 'generix.editor:ui-editor-view
                              :buffer buf
                              :read-only-p nil
                              :weight 1
                              :on-status (lambda (msg) (%code-editor-set-status ed msg))
                              :on-save (lambda (b)
                                         (%code-editor-set-status
                                          ed
                                          (format nil "Saved ~A"
                                                  (or (generix.editor:buffer-pathname b)
                                                      (generix.editor:buffer-name b))))))))
    (setf (code-editor-view ed) view
          (%code-editor-status-label ed) status-lbl
          (%code-editor-last-status ed) (generix.ui:ui-label-text status-lbl))
    (flet ((mk-btn (label fn)
             (make-instance 'generix.ui:ui-button
                            :label label
                            :action (lambda (b)
                                      (declare (ignore b))
                                      (handler-case (funcall fn)
                                        (error (e)
                                          (%code-editor-set-status ed (format nil "Error: ~A" e))))))))
      (let ((bar (make-instance
                  'generix.ui:ui-hstack
                  :gap 4
                  :padding 0
                  :children
                  (list (mk-btn "DEMO"
                                (lambda ()
                                  (%code-editor-load-builtin
                                   ed "apps/chroma/goal-game.lisp"
                                   *%chroma-demo-fallback-source* "*chroma-demo*")))
                        (mk-btn "QUEST"
                                (lambda ()
                                  (%code-editor-load-builtin
                                   ed "apps/chroma/scene-dsl.lisp"
                                   *%chroma-demo-fallback-source* "*chroma-quest*")))
                        (mk-btn "LIFT ROM"
                                (lambda () (code-editor-lift-active-rom ed :stage 2)))
                        (mk-btn "EVAL FORM"
                                (lambda () (code-editor-eval-form-at-cursor ed)))
                        (mk-btn "BUILD & RUN"
                                (lambda () (code-editor-build-and-run ed)))
                        (mk-btn "SAVE"
                                (lambda () (%code-editor-save-buffer ed)))
                        (mk-btn "WORKBENCH"
                                (lambda () (%code-editor-open-in-workbench ed)))))))
        (setf (%code-editor-action-bar ed) bar)
        (generix.ui:ui-attach ed bar)
        (generix.ui:ui-attach ed view)
        (generix.ui:ui-attach ed status-lbl)))))

;;; ---------------------------------------------------------------------------
;;; 3. Buffer Loading & ROM Lifting Operations
;;; ---------------------------------------------------------------------------

(defun code-editor-load-text (ed text &key (name "*chroma*") pathname)
  "Replace ED's embedded editor buffer with TEXT, reset cursor to (0,0),
and invalidate the editor view. Returns the new EDITOR-BUFFER."
  (check-type ed ui-chroma-code-editor)
  (let* ((buf (generix.editor:make-editor-buffer
               :name (or name "*chroma*")
               :pathname (when pathname (pathname pathname))
               :text (or text "")
               :syntax :lisp))
         (view (code-editor-view ed)))
    (setf (generix.editor:buffer-cursor-line buf) 0
          (generix.editor:buffer-cursor-col buf) 0
          (generix.editor:buffer-scroll-line buf) 0
          (generix.editor:buffer-scroll-col buf) 0
          (generix.editor:buffer-scroll-row buf) 0
          (generix.editor:editor-view-buffer view) buf)
    (%code-editor-set-status
     ed (format nil "Loaded ~A (~D lines)"
                (generix.editor:buffer-name buf)
                (length (generix.editor:buffer-lines buf))))
    (generix.ui:ui-invalidate view)
    (generix.ui:ui-invalidate ed)
    buf))

(defun code-editor-load-file (ed path)
  "Load a .lisp / .chroma.lisp file at PATH into ED's embedded buffer (recording
:PATHNAME so :w / SAVE writes back cleanly). Returns the new EDITOR-BUFFER."
  (check-type ed ui-chroma-code-editor)
  (let ((tru (or (probe-file path)
                 (error 'chroma-error
                        :format-control "CHROMA source file not found: ~A"
                        :format-arguments (list path)))))
    (let ((content (%code-editor-read-utf8-file tru)))
      (code-editor-load-text ed content
                             :name (file-namestring tru)
                             :pathname tru))))

(defun code-editor-lift-active-rom (ed &key (stage 2))
  "Lift the attached/active machine's ROM via GBC:LIFT-ROM-TO-CHROMA (STAGE 1 or 2)
directly into ED's embedded editor buffer. Returns the lifted CHROMA Lisp string."
  (check-type ed ui-chroma-code-editor)
  (let ((m (%code-editor-resolve-machine ed)))
    (unless m
      (error 'chroma-error
             :format-control "No live GBC machine attached to lift ROM into CODE editor."))
    (let* ((rom-size (gbc:gbc-region-size m :rom))
           (rom (if (plusp rom-size)
                    (gbc:gbc-read-region m :rom 0 rom-size)
                    (error 'chroma-error
                           :format-control "Active GBC machine has no ROM loaded to lift.")))
           (cdl (and (fboundp 'gbc:gbc-cdl-snapshot)
                     (ignore-errors (gbc:gbc-cdl-snapshot m))))
           (symtab (and (fboundp 'gbc:gbc-symbol-table)
                        (gbc:gbc-symbol-table m)))
           (raw-title (or (and (fboundp 'gbc:gbc-rom-title) (gbc:gbc-rom-title m))
                          "lifted-rom"))
           (prog-name (if (plusp (length raw-title))
                          (format nil "lifted-~A" (string-downcase raw-title))
                          "lifted-rom"))
           (src (gbc:lift-rom-to-chroma rom cdl
                                        :program-name prog-name
                                        :symbol-table symtab
                                        :stage stage))
           (buf-name (format nil "*lifted-s~D-~A*" stage
                             (if (plusp (length raw-title)) raw-title "rom"))))
      (code-editor-load-text ed src :name buf-name :pathname nil)
      (%code-editor-set-status
       ed (format nil "Lifted ROM (Stage ~D): ~D B -> ~D lines"
                  stage rom-size
                  (length (generix.editor:buffer-lines (code-editor-buffer ed)))))
      src)))

;;; ---------------------------------------------------------------------------
;;; 4. Top-Level Form Extraction, Live Hot-Patch Eval & Full Build-and-Run
;;; ---------------------------------------------------------------------------

(defun code-editor-extract-top-level-form (buffer)
  "Return the balanced top-level S-expression string enclosing
(GENERIX.EDITOR:BUFFER-CURSOR-LINE BUFFER), skipping line/block comments, strings,
and character literals safely, or NIL if cursor is not inside a balanced top-level form.
Accepts either a GENERIX.EDITOR:EDITOR-BUFFER or a UI-CHROMA-CODE-EDITOR.
Returns (VALUES form-string start-line end-line) or NIL."
  (let* ((buf (etypecase buffer
                (ui-chroma-code-editor (code-editor-buffer buffer))
                (generix.editor:editor-buffer buffer)))
         (text (generix.editor:buffer-text buf))
         (target-line (generix.editor:buffer-cursor-line buf))
         (len (length text))
         (line 0)
         (depth 0)
         (in-string nil)
         (in-line-comment nil)
         (block-comment 0)
         (in-pipe-sym nil)
         (form-start nil)
         (form-start-line 0)
         (i 0))
    (loop while (< i len) do
      (let* ((ch (char text i))
             (nxt (when (< (1+ i) len) (char text (1+ i)))))
        (cond
          ;; Newline ends line comment and advances line counter
          ((char= ch #\Newline)
           (setf in-line-comment nil)
           (incf line)
           (incf i))
          ;; Inside ';' line comment
          (in-line-comment
           (incf i))
          ;; Inside nested #| ... |# block comment
          ((plusp block-comment)
           (cond
             ((and (char= ch #\#) nxt (char= nxt #\|))
              (incf block-comment)
              (incf i 2))
             ((and (char= ch #\|) nxt (char= nxt #\#))
              (decf block-comment)
              (incf i 2))
             (t
              (incf i))))
          ;; Inside double-quoted string literal
          (in-string
           (cond
             ((char= ch #\\)
              (when (and nxt (char= nxt #\Newline))
                (incf line))
              (incf i (if nxt 2 1)))
             ((char= ch #\")
              (setf in-string nil)
              (incf i))
             (t
              (incf i))))
          ;; Inside |escaped symbol|
          (in-pipe-sym
           (cond
             ((char= ch #\\)
              (when (and nxt (char= nxt #\Newline))
                (incf line))
              (incf i (if nxt 2 1)))
             ((char= ch #\|)
              (setf in-pipe-sym nil)
              (incf i))
             (t
              (incf i))))
          ;; Start of ';' line comment
          ((char= ch #\;)
           (setf in-line-comment t)
           (incf i))
          ;; Start of #| block comment
          ((and (char= ch #\#) nxt (char= nxt #\|))
           (incf block-comment)
           (incf i 2))
          ;; Character literal #\x or #\Space (skip so #\( or #\" never skews depth)
          ((and (char= ch #\#) nxt (char= nxt #\\))
           (incf i 2)
           (when (< i len)
             (when (char= (char text i) #\Newline)
               (incf line))
             (incf i)
             (loop while (and (< i len)
                              (let ((c (char text i)))
                                (or (alphanumericp c) (char= c #\-) (char= c #\_))))
                   do (incf i))))
          ;; Single-character escape outside string/pipe (e.g. \()
          ((char= ch #\\)
           (when (and nxt (char= nxt #\Newline))
             (incf line))
           (incf i (if nxt 2 1)))
          ;; Double-quoted string open
          ((char= ch #\")
           (setf in-string t)
           (incf i))
          ;; Pipe-escaped symbol open
          ((char= ch #\|)
           (setf in-pipe-sym t)
           (incf i))
          ;; Opening paren
          ((char= ch #\()
           (when (zerop depth)
             (setf form-start i
                   form-start-line line))
           (incf depth)
           (incf i))
          ;; Closing paren
          ((char= ch #\))
           (when (plusp depth)
             (decf depth)
             (when (and (zerop depth) form-start)
               (let ((s form-start)
                     (sl form-start-line)
                     (el line))
                 (setf form-start nil)
                 (when (<= sl target-line el)
                   (return-from code-editor-extract-top-level-form
                     (values (subseq text s (1+ i)) sl el))))))
           (incf i))
          (t
           (incf i)))))
    nil))

(defun code-editor-eval-form-at-cursor (ed)
  "Extract the top-level CHROMA form enclosing the cursor in ED and apply a
zero-reset live hot-patch via CHROMA-WORKBENCH-EVAL-AND-PATCH against ED's
attached/active machine. Updates the status strip and returns the result plist (or NIL)."
  (check-type ed ui-chroma-code-editor)
  (let ((buf (code-editor-buffer ed)))
    (multiple-value-bind (form-str start-line end-line)
        (code-editor-extract-top-level-form buf)
      (declare (ignore start-line end-line))
      (unless form-str
        (%code-editor-set-status ed "No balanced top-level form at cursor")
        (return-from code-editor-eval-form-at-cursor nil))
      (let* ((m (%code-editor-resolve-machine ed))
             (res (chroma-workbench-eval-and-patch form-str :machine m)))
        (setf (%code-editor-last-result ed) res)
        (%code-editor-set-status
         ed (format nil "Hot-patch ~S ~:[FAIL~;OK~]~@[ (~A)~]"
                    (getf res :mode)
                    (getf res :ok)
                    (or (getf res :name) (getf res :section))))
        (generix.ui:ui-invalidate (code-editor-view ed))
        (generix.ui:ui-invalidate ed)
        res))))

(defun code-editor-build-and-run (ed)
  "Evaluate the full CHROMA Lisp buffer in ED in package #:GENERIX.CHROMA:
compiles any (DEFCHROMA-PROGRAM ...) and loads it into the attached/active
GBC machine via CHROMA-COMPILE-AND-LOAD (or falls back to
CHROMA-WORKBENCH-EVAL-AND-PATCH for standalone patch buffers).
Updates status strip and returns the compiled CHROMA-PROGRAM or result plist."
  (check-type ed ui-chroma-code-editor)
  (let* ((text (generix.editor:buffer-text (code-editor-buffer ed)))
         (forms (%read-chroma-forms-safe text))
         (m (%code-editor-resolve-machine ed))
         (st (%code-editor-resolve-studio ed)))
    (unless forms
      (%code-editor-set-status ed "Buffer contains no CHROMA forms to build")
      (return-from code-editor-build-and-run nil))
    (let* ((*package* (find-package :generix.chroma))
           (*%chroma-eval-machine* m)
           (*%chroma-eval-studio* st)
           (last-prog-name nil)
           (has-program-p nil))
      ;; Check whether buffer defines a DEFCHROMA-PROGRAM
      (dolist (f forms)
        (when (%head-named-p f "DEFCHROMA-PROGRAM")
          (setf has-program-p t)))
      (cond
        (has-program-p
         (dolist (f forms)
           (cond
             ((%head-named-p f "IN-PACKAGE")
              nil)
             ((%head-named-p f "DEFCHROMA-PROGRAM")
              (eval f)
              (setf last-prog-name (second f)))
             (t
              (eval f))))
         (let ((prog (if m
                         (chroma-compile-and-load last-prog-name :machine m :studio st)
                         (let ((p (%resolve-chroma-program last-prog-name :rebuild-if-builder t)))
                           (setf *active-chroma-program* p)
                           p))))
           (setf (%code-editor-last-result ed) prog)
           (%code-editor-set-status
            ed (format nil "Built & ~:[assembled~;loaded~] ~A (~:D B, ~,1F ms)"
                       (not (null m))
                       (program-name prog)
                       (length (program-rom-octets prog))
                       (program-compile-time-ms prog)))
           (generix.ui:ui-invalidate ed)
           prog))
        (t
         ;; No DEFCHROMA-PROGRAM: evaluate/hot-patch forms in order
         (let ((last-res nil))
           (dolist (f forms)
             (unless (%head-named-p f "IN-PACKAGE")
               (setf last-res (chroma-workbench-eval-and-patch f :machine m))))
           (setf (%code-editor-last-result ed) last-res)
           (%code-editor-set-status
            ed (format nil "Evaluated buffer (~S ~:[FAIL~;OK~])"
                       (and (listp last-res) (getf last-res :mode))
                       (and (listp last-res) (getf last-res :ok))))
           (generix.ui:ui-invalidate ed)
           last-res))))))
