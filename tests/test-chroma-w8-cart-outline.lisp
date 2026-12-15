;;;; Standalone unit test suite for CHROMA Wave 8 Track 1:
;;;; Cart / Project Asset Outline, Surgical Source-Form Patcher,
;;;; Asset Router & MAKE -> CART Workspace Dashboard.
;;;;
;;;; Run standalone via:
;;;;   HOME=/tmp/generix-test-chroma-w8-cart-outline sbcl --noinform --non-interactive \
;;;;     --load tests/test-chroma-w8-cart-outline.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w8-cart-outline")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w8-outline-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w8-outline-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w8-outline-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w8-outline-root*))
(asdf:load-system :generix/chroma)
(unless (and (find-symbol "CHROMA-PARSE-SOURCE-OUTLINE" :generix.chroma)
             (fboundp (find-symbol "CHROMA-PARSE-SOURCE-OUTLINE" :generix.chroma)))
  (load (merge-pathnames "apps/chroma/cart-outline.lisp" cl-user::*chroma-w8-outline-root*)))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w8-cart-outline-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui  #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th  #:generix.theme)))
(in-package #:generix.chroma-w8-cart-outline-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Sample Multi-Asset CHROMA Cart Source
;;; ---------------------------------------------------------------------------

(defparameter *sample-cart-source*
  ";;;; Sample Wave 8 Cart
(in-package #:generix.chroma)

;; Top-level economy table
(defdata-table commodities
  (:base-address #xC100 :count 4 :stride 4 :region :wram)
  (price :u16) (stock :u8) (vol :u8))

;; Main cartridge program
(defchroma-program wave8-demo-cart
    (:title \"W8CART\" :cgb-mode :cgb-only :mbc :mbc5 :ram-size 0)
  ;; Player state
  (defwram player (:bank 0)
    (credits :u16 :init 500)
    (hull    :u8  :init 10))
  ;; Audio SFX & Song
  (def-sfx SfxLaser (:channel :ch1 :bank :rom0)
    (:frames 4 :duty 2 :env #xF2 :note :e5))
  (def-song SpaceTheme (:ticks-per-row 6 :title \"SPACE\" :bank :auto)
    (:ch1 :c4 :e4 :g4 :c5))
  ;; Entity & Interrupt & Proc
  (defentity enemy (:pool 4 :bank 0)
    (x :u8 :init 80) (y :u8 :init 40)
    (:state :idle (:tick (inc! (self x)))))
  (definterrupt +vec-vblank+ VBlankVec
    (jp VBlankIsr))
  (defproc Start (:bank :rom0 :fixed-address #x0150)
    (di) (ld :sp #xFFFE) (halt))
  ;; Visual assets (comment preserved across surgical edit!)
  (defpalette 'SpaceBgPal :bg 0
    '(\"#101828\" \"#284068\" \"#68A0E0\" \"#F0F8FF\")
    :bank :rom0)
  (deftile 'ShipTile
    '(\"..3333..\" \".311113.\" \"31222213\" \"31233213\"
      \"31233213\" \"31222213\" \".311113.\" \"..3333..\")
    :bank :rom0)
  (defmetasprite 'ShipMeta
    '((0 0 1 :pal 0 :bank 0))
    :bank :rom0)
  (defscene bridge-room (:width 20 :height 18 :bank :auto)
    (:tiles (\"####################\"))
    (:collision (\"####################\"))))
")

;;; ---------------------------------------------------------------------------
;;; 1. Source Outline Parsing (Top-Level + Nested, Exact Offsets & Line Numbers)
;;; ---------------------------------------------------------------------------

(defun test-parse-source-outline ()
  (let* ((outline (chroma-parse-source-outline *sample-cart-source* :pathname "/tmp/w8.chroma.lisp"))
         (find-entry (lambda (kind name)
                       (find-if (lambda (e)
                                  (and (eq (getf e :kind) kind)
                                       (string-equal (getf e :name) name)))
                                outline))))
    (let ((e-tbl  (funcall find-entry :data-table "commodities"))
          (e-prg  (funcall find-entry :program    "wave8-demo-cart"))
          (e-wram (funcall find-entry :wram       "player"))
          (e-sfx  (funcall find-entry :sfx        "SfxLaser"))
          (e-song (funcall find-entry :song       "SpaceTheme"))
          (e-ent  (funcall find-entry :entity     "enemy"))
          (e-isr  (funcall find-entry :proc       "VBlankVec"))
          (e-proc (funcall find-entry :proc       "Start"))
          (e-pal  (funcall find-entry :palette    "SpaceBgPal"))
          (e-tile (funcall find-entry :tile       "ShipTile"))
          (e-meta (funcall find-entry :metasprite "ShipMeta"))
          (e-sc   (funcall find-entry :scene      "bridge-room")))
      (check "chroma-parse-source-outline finds top-level & nested CHROMA definers with exact offsets & lines"
             (and e-tbl e-prg e-wram e-sfx e-song e-ent e-isr e-proc e-pal e-tile e-meta e-sc
                  (string= (getf e-pal :pathname) "/tmp/w8.chroma.lisp")
                  (plusp (getf e-pal :line))
                  (> (getf e-pal :line) (getf e-prg :line))
                  ;; Verify start-pos / end-pos slice matches exact (defpalette ...) text!
                  (let ((slice (subseq *sample-cart-source*
                                       (getf e-pal :start-pos)
                                       (getf e-pal :end-pos))))
                    (and (eql 0 (search "(defpalette 'SpaceBgPal" slice))
                         (char= (char slice (1- (length slice))) #\))))
                  ;; Verify DEFINTERRUPT captures VBlankVec as name (3rd token)
                  (string-equal (getf e-isr :name) "VBlankVec"))))))

;;; ---------------------------------------------------------------------------
;;; 2. Live Program Outline Builder
;;; ---------------------------------------------------------------------------

(defun test-outline-from-program ()
  (let* ((prog (chroma-slime-arena))
         (outline (chroma-outline-from-program prog)))
    (check "chroma-outline-from-program lists program, palettes, tiles, sfx, song, structs, entities & procs"
           (and (find :program outline :key (lambda (e) (getf e :kind)))
                (find :palette outline :key (lambda (e) (getf e :kind)))
                (find :tileset outline :key (lambda (e) (getf e :kind)))
                (find :sfx     outline :key (lambda (e) (getf e :kind)))
                (find :song    outline :key (lambda (e) (getf e :kind)))
                (find :wram    outline :key (lambda (e) (getf e :kind)))
                (find :entity  outline :key (lambda (e) (getf e :kind)))
                (find :proc    outline :key (lambda (e) (getf e :kind)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Surgical Source-Form Replacement & Clean Append
;;; ---------------------------------------------------------------------------

(defun test-replace-source-form ()
  (let ((new-pal "(defpalette 'SpaceBgPal :bg 0
    '(\"#FF0000\" \"#00FF00\" \"#0000FF\" \"#FFFFFF\")
    :bank :rom0)")
        (new-sfx "(def-sfx SfxBoom (:channel :ch4 :bank :rom0)
    (:frames 6 :env #xF3 :poly #x44))"))
    ;; 1. Surgical in-place replacement preserves surrounding comments & other forms
    (multiple-value-bind (updated replaced-p)
        (chroma-replace-source-form *sample-cart-source* :palette "spacebgpal" new-pal)
      (check "chroma-replace-source-form surgically replaces existing form while preserving comments"
             (and replaced-p
                  (search ";; Visual assets (comment preserved across surgical edit!)" updated)
                  (search "\"#FF0000\"" updated)
                  (null (search "\"#101828\"" updated))
                  (search "(deftile 'ShipTile" updated))))

    ;; 2. Append when missing inserts inside defchroma-program cleanly and returns NIL
    (multiple-value-bind (appended replaced-p)
        (chroma-replace-source-form *sample-cart-source* :sfx "SfxBoom" new-sfx)
      (let ((new-outline (chroma-parse-source-outline appended)))
        (check "chroma-replace-source-form appends new form cleanly inside defchroma-program"
               (and (null replaced-p)
                    (search "(def-sfx SfxBoom" appended)
                    (find-if (lambda (e)
                               (and (eq (getf e :kind) :sfx)
                                    (string-equal (getf e :name) "SfxBoom")))
                             new-outline)))))))

;;; ---------------------------------------------------------------------------
;;; 4. Outline Asset Navigation Router
;;; ---------------------------------------------------------------------------

(defun test-open-outline-asset ()
  (let ((pairs '((:palette    . (:make . :pal))
                 (:tile       . (:make . :spr))
                 (:tileset    . (:make . :spr))
                 (:metasprite . (:make . :spr))
                 (:map        . (:make . :map))
                 (:scene      . (:make . :map))
                 (:sfx        . (:make . :sfx))
                 (:song       . (:make . :uge))
                 (:data-table . (:make . :data))
                 (:wram       . (:make . :data))
                 (:proc       . (:hack . :code))
                 (:entity     . (:hack . :code))
                 (:program    . (:hack . :code)))))
    (check "chroma-open-outline-asset routes every asset kind to the exact (deck . tab)"
           (every (lambda (pair)
                    (equal (chroma-open-outline-asset nil (list :kind (car pair) :name "X")
                                                      :source-text "(nop)")
                           (cdr pair)))
                  pairs))))

;;; ---------------------------------------------------------------------------
;;; 5. UI-CHROMA-CART-WORKSPACE Layout, Render, Pointer Clicks & 0-B Idle Gate
;;; ---------------------------------------------------------------------------

(defun test-cart-workspace-widget-and-zero-idle ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (root (make-instance 'ui:ui-root))
         (status-log nil)
         (canvas (cvs:make-rgba-canvas 640 360))
         (theme (th:active-theme)))
    (unwind-protect
        (progn
          (chroma-compile-and-load 'chroma-demo :machine m)
          (let ((ws (make-instance 'ui-chroma-cart-workspace
                                   :machine m
                                   :source-text *sample-cart-source*
                                   :on-status (lambda (s) (push s status-log)))))
            (ui:ui-attach root ws)
            (ui:ui-layout root 0 0 640 360)
            (ui:ui-render root canvas theme root)

            (check "ui-chroma-cart-workspace populates outline & bank map and renders cleanly under ui-root"
                   (and (>= (generix.chroma::%cart-ws-row-count ws) 10)
                        (>= (generix.chroma::%cart-ws-bank-count ws) 1)
                        (> (ui:ui-w ws) 400)
                        (> (ui:ui-h ws) 240)))

            ;; Click row 0 in Asset Outline (top-level commodities -> (:make . :data))
            (multiple-value-bind (lx lw rx rw by bh row-h)
                (generix.chroma::%cart-ws-pane-metrics ws)
              (declare (ignore lw rx rw bh row-h))
              (ui:ui-handle-pointer ws :press
                                    (+ (ui:ui-x ws) lx 12)
                                    (+ (ui:ui-y ws) by 24)
                                    272 0))
            (check "clicking Asset Outline row routes to target (deck . tab) and updates status"
                   (and (equal (generix.chroma::%cart-ws-last-opened ws) '(:make . :data))
                        (not (null status-log))))

            ;; Warm up render & settle SBCL GC/finalizers before strict 0-B idle measurement
            (loop repeat 8 do (ui:ui-render ws canvas theme root))
            (sb-ext:gc :full t)
            (sb-impl::run-pending-finalizers)
            (sb-ext:gc :full t)
            (sleep 0.05)
            (let ((b0 (sb-ext:get-bytes-consed)))
              (loop repeat 64 do (ui:ui-render ws canvas theme root))
              (let ((render-bytes (- (sb-ext:get-bytes-consed) b0)))
                (check "ui-chroma-cart-workspace allocates strictly 0 B across repeated idle renders"
                       (zerop render-bytes))))))
      (cvs:destroy-rgba-canvas canvas)
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w8-cart-outline")
  (test-parse-source-outline)
  (test-outline-from-program)
  (test-replace-source-form)
  (test-open-outline-asset)
  (test-cart-workspace-widget-and-zero-idle))
