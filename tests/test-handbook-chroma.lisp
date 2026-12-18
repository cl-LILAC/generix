;;;; Set HANDBOOK_CHROMA_PAGE to pages/chroma.md and load this file in a fresh SBCL.
;;;; The external Markdown must match the trusted example before any evaluation.
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix/chroma)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.handbook-chroma-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:ev #:generix.workbench-eval) (#:gbc #:generix.gbc-studio)))
(in-package #:generix.handbook-chroma-tests)

(defun palette-source (first second)
  (format nil "(generix.workbench-eval:queue-desktop-command
 (lambda ()
   (chroma:chroma-workbench-eval-and-patch
    '(defpalette \"lava-floor\" :bg 0
      '(~S ~S \"#5A6C8E\" \"#161B28\")))))" first second))

(defun checked-example ()
  ;; Compare text before invoking any Lisp reader, including the live evaluator's.
  (let* ((path (or (uiop:getenv "HANDBOOK_CHROMA_PAGE")
                   (error "Set HANDBOOK_CHROMA_PAGE to the Handbook CHROMA page.")))
         (lines (uiop:read-file-lines path :external-format :utf-8))
         (marker "```lisp try id=lava-floor live scope=snippet")
         (trusted (palette-source "#401808" "#F08A30")))
    (unless (= 1 (count marker lines :test #'string=))
      (error "Expected exactly one lava-floor example in ~A" path))
    (let* ((body (cdr (member marker lines :test #'string=)))
           (end (or (position "```" body :test #'string=) (error "Unclosed example")))
           (source (format nil "~{~A~^~%~}" (subseq body 0 end))))
      (unless (string= trusted source)
        (error "The lava-floor example changed. Review it before updating the test."))
      source)))

(defun await-command (job)
  (loop with deadline = (+ (get-internal-real-time) (* 5 internal-time-units-per-second))
        for snapshot = (ev:job-snapshot job)
        do (case (getf snapshot :state)
             (:ok (return (getf snapshot :value)))
             (:running (when (> (get-internal-real-time) deadline)
                         (error "Timed out waiting for the live evaluator"))
                       (sleep .005))
             (otherwise (error "Live evaluation failed with state ~S" (getf snapshot :state))))))

(defun region (machine name)
  (gbc:gbc-read-region machine name 0 (gbc:gbc-region-size machine name)))

(defun exercise-example (source owner machine)
  (let* ((program (chroma:chroma-compile-and-load 'chroma:chroma-slime-arena :machine machine))
         (rom (copy-seq (chroma:program-rom-octets program)))
         ;; Little-endian RGB555 for the two floor palettes in ArenaBgPalettes.
         (floor-bytes #(#xc5 #x20 #x07 #x2d #xab #x45 #x62 #x14
                        #xa4 #x1c #xe6 #x2c #x8a #x41 #x62 #x10))
         (offset (or (search floor-bytes rom) (error "Missing Slime Arena floor palettes")))
         (original (subseq rom offset (+ offset 64)))
         (sprites (region machine :obp))
         (lava (replace (copy-seq original) #(#x68 #x04 #x3e #x1a))))
    ;; The mock does not execute the game's startup copy from ROM to palette RAM.
    (gbc:gbc-write-region machine :bgp 0 original)
    (gbc:gbc-step-frames machine 5)
    (flet ((patch (package text before after)
             (let ((command (await-command
                             (ev:submit-evaluation owner text :target :live :package package))))
               (run-check (format nil "~A queues one edit without touching palette RAM" package)
                 (and (eq :queued (ev:command-snapshot command))
                      (equalp before (region machine :bgp))
                      (equalp sprites (region machine :obp))))
               (unless (= 1 (ev:drain-desktop-commands owner))
                 (error "Expected exactly one desktop command"))
               (multiple-value-bind (state result) (ev:command-snapshot command)
                 (run-check (format nil "~A dispatches the quoted form to BG palette zero" package)
                   (and (eq :ok state) (getf result :ok) (eq :palette (getf result :mode))
                        (eq :bg (getf result :kind)) (eql 0 (getf result :index))
                        (equalp (subseq after 0 8) (getf result :bytes)))))
               (run-check (format nil "~A changes only BG0 and preserves frame and ROM bytes" package)
                 (and (equalp after (region machine :bgp))
                      (equalp sprites (region machine :obp))
                      (= 5 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu machine)))
                      (equalp rom (region machine :rom))
                      (equalp rom (chroma:program-rom-octets program)))))))
      (patch "CL-USER" source original lava)
      (patch "GENERIX.CHROMA" (palette-source "#283044" "#38445E") lava original))))

(with-checks ("Handbook CHROMA live example on the Lisp mock")
  (let* ((source (checked-example))
         (gbc:*gbc-studios* nil)
         (gbc:*active-gbc-studio* nil)
         (chroma:*active-chroma-program* nil)
         (machine (gbc:make-gbc-machine :backend :mock))
         (owner (ev:make-evaluator)))
    (unwind-protect
         (progn
           (make-instance 'gbc:gbc-studio-app :machine machine)
           (exercise-example source owner machine))
      (ev:close-evaluator owner)
      (gbc:gbc-close machine))))
