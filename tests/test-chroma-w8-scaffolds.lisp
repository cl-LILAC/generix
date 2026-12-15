;;;; Standalone test suite for Wave 8 Track 2:
;;;; Starter Cart Scaffolds (:SPACE-TRADERS, :SHMUP, :TOPDOWN) & Visual ROM Bank Map.
;;;;
;;;;   HOME=/tmp/generix-test-chroma-w8-scaffolds sbcl --noinform --non-interactive --load tests/test-chroma-w8-scaffolds.lisp
;;;;
;;;; Verifies:
;;;;   1. *CHROMA-SCAFFOLD-TEMPLATES* registry & CHROMA-GENERATE-SCAFFOLD
;;;;   2. CHROMA-CREATE-SCAFFOLD-PROJECT generating, writing to temp dir, evaluating,
;;;;      compiling & linking ALL 3 scaffolds (:space-traders, :shmup, :topdown) into
;;;;      valid >= 32768-byte .gbc ROMs with valid Nintendo logo, header & global checksums,
;;;;      plus live machine loading (mock + live SameBoy when available)
;;;;   3. CHROMA-COMPUTE-BANK-MAP across live CHROMA-PROGRAM (:source :program),
;;;;      raw 64 KiB ROM in MOCK-GBC-MACHINE (:source :rom), and empty state (:source :empty)

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w8-scaffolds")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w8-scaf-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w8-scaf-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w8-scaf-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w8-scaf-root*))
(asdf:load-system :generix/core)
(asdf:load-system :generix/gbc-studio)
(asdf:load-system :generix/chroma)

;; Standalone conditional load before Track 2 is wired into generix.asd.
(unless (and (find-symbol "CHROMA-GENERATE-SCAFFOLD" :generix.chroma)
             (fboundp (find-symbol "CHROMA-GENERATE-SCAFFOLD" :generix.chroma)))
  (load (merge-pathnames "apps/chroma/cart-scaffolds.lisp" cl-user::*chroma-w8-scaf-root*)))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w8-scaffolds-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)))
(in-package #:generix.chroma-w8-scaffolds-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun %valid-gbc-rom-p (rom)
  "Verify ROM is a >= 32768-byte power-of-two CGB ROM with valid Nintendo logo & checksums."
  (and (vectorp rom)
       (not (stringp rom))
       (>= (length rom) 32768)
       (zerop (logand (length rom) (1- (length rom))))
       (equalp (subseq rom #x0104 #x0134) +nintendo-logo-bytes+)
       (= (aref rom #x014D) (compute-header-checksum rom))
       (= (logior (ash (aref rom #x014E) 8) (aref rom #x014F))
          (compute-global-checksum rom))))

(defun %read-file-text (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let* ((buf (make-string (file-length in)))
           (n (read-sequence buf in)))
      (subseq buf 0 n))))

;;; ---------------------------------------------------------------------------
;;; 1. Scaffold Templates Registry & Generator
;;; ---------------------------------------------------------------------------

(defun test-scaffold-templates-and-generator ()
  (let ((keys (mapcar (lambda (e) (getf e :key)) *chroma-scaffold-templates*)))
    (check "*chroma-scaffold-templates* registers :space-traders, :shmup, and :topdown"
           (and (= (length *chroma-scaffold-templates*) 3)
                (member :space-traders keys)
                (member :shmup keys)
                (member :topdown keys)
                (every (lambda (e)
                         (and (stringp (getf e :label))
                              (stringp (getf e :description))
                              (stringp (getf e :default-title))))
                       *chroma-scaffold-templates*))))

  (let ((s1 (chroma-generate-scaffold :space-traders :name "my-trader" :title "FREEPORT"))
        (s2 (chroma-generate-scaffold :shmup :name "my-shmup" :title "NOVAFIRE"))
        (s3 (chroma-generate-scaffold :topdown :name "my-rpg" :title "GLADEQUEST"))
        (err-caught nil))
    (handler-case (chroma-generate-scaffold :unknown-genre)
      (chroma-error () (setf err-caught t)))
    (check "chroma-generate-scaffold produces customized source for all 3 templates and rejects unknown keys"
           (and (search "(defchroma-program my-trader" s1)
                (search "\"FREEPORT\"" s1)
                (search "(defdata-table commodities" s1)
                (search "(defchroma-program my-shmup" s2)
                (search "\"NOVAFIRE\"" s2)
                (search "(defentity enemy" s2)
                (search "(defchroma-program my-rpg" s3)
                (search "\"GLADEQUEST\"" s3)
                (search "(defscene starter-glade" s3)
                err-caught))))

;;; ---------------------------------------------------------------------------
;;; 2. Create, Write, Evaluate, Compile & Link ALL 3 Scaffolds
;;; ---------------------------------------------------------------------------

(defun test-compile-all-three-scaffolds ()
  (let* ((tmp-dir (format nil "~A/scaffolds/" (sb-posix:getenv "HOME")))
         (mock (gbc:make-mock-gbc-machine))
         (prev-active *active-chroma-program*))
    (ensure-directories-exist tmp-dir)
    (unwind-protect
         (progn
           ;; 2a. :space-traders
           (let* ((path1 (concatenate 'string tmp-dir "space-traders.chroma.lisp"))
                  (res1 (chroma-create-scaffold-project :space-traders path1
                                                        :name "w8-test-traders"
                                                        :title "W8TRADER"
                                                        :machine mock
                                                        :compile-p t))
                  (prog1 (getf res1 :program))
                  (rom1 (and prog1 (program-rom-octets prog1))))
             (check ":space-traders scaffold writes, compiles, links valid >=32KiB CGB ROM, and loads onto machine"
                    (and (eq (getf res1 :ok) t)
                         (eq (getf res1 :template) :space-traders)
                         (probe-file path1)
                         (string= (%read-file-text path1) (getf res1 :source))
                         (typep prog1 'chroma-program)
                         (%valid-gbc-rom-p rom1)
                         (>= (getf res1 :rom-bytes) 32768)
                         (= (gbc:gbc-region-size mock :rom) (length rom1))
                         (find-table-schema 'commodities)
                         (find-struct-schema 'trader-player prog1)
                         (eq *active-chroma-program* prog1))))

           ;; 2b. :shmup
           (let* ((path2 (concatenate 'string tmp-dir "shmup.chroma.lisp"))
                  (res2 (chroma-create-scaffold-project :shmup path2
                                                        :name "w8-test-shmup"
                                                        :title "W8SHMUP"
                                                        :machine mock
                                                        :compile-p t))
                  (prog2 (getf res2 :program))
                  (rom2 (and prog2 (program-rom-octets prog2))))
             (check ":shmup scaffold writes, compiles, links valid >=32KiB CGB ROM with entity pool & SFX"
                    (and (eq (getf res2 :ok) t)
                         (eq (getf res2 :template) :shmup)
                         (probe-file path2)
                         (typep prog2 'chroma-program)
                         (%valid-gbc-rom-p rom2)
                         (>= (getf res2 :rom-bytes) 32768)
                         (find-entity-schema 'enemy prog2)
                         (= (length (program-sfx prog2)) 1)
                         (= (gbc:gbc-region-size mock :rom) (length rom2)))))

           ;; 2c. :topdown
           (let* ((path3 (concatenate 'string tmp-dir "topdown.chroma.lisp"))
                  (res3 (chroma-create-scaffold-project :topdown path3
                                                        :name "w8-test-topdown"
                                                        :title "W8RPG"
                                                        :machine mock
                                                        :compile-p t))
                  (prog3 (getf res3 :program))
                  (rom3 (and prog3 (program-rom-octets prog3))))
             (check ":topdown scaffold writes, compiles, links valid >=32KiB CGB ROM with Layer-3 scene & dialog"
                    (and (eq (getf res3 :ok) t)
                         (eq (getf res3 :template) :topdown)
                         (probe-file path3)
                         (typep prog3 'chroma-program)
                         (%valid-gbc-rom-p rom3)
                         (>= (getf res3 :rom-bytes) 32768)
                         (find-scene-asset 'starter-glade prog3)
                         (find-struct-schema 'hero prog3)
                         (= (gbc:gbc-region-size mock :rom) (length rom3)))))

           ;; 2d. :compile-p nil and :machine nil preserve *active-chroma-program*
           (let* ((saved-active *active-chroma-program*)
                  (path4 (concatenate 'string tmp-dir "nocompile.chroma.lisp"))
                  (res4 (chroma-create-scaffold-project :shmup path4
                                                        :name "w8-nocompile"
                                                        :compile-p nil))
                  (path5 (concatenate 'string tmp-dir "nomachine.chroma.lisp"))
                  (res5 (chroma-create-scaffold-project :space-traders path5
                                                        :name "w8-nomachine"
                                                        :machine nil
                                                        :compile-p t)))
             (check "chroma-create-scaffold-project respects :compile-p nil and preserves *active-chroma-program* when :machine nil"
                    (and (eq (getf res4 :ok) t)
                         (null (getf res4 :program))
                         (= (getf res4 :rom-bytes) 0)
                         (probe-file path4)
                         (eq (getf res5 :ok) t)
                         (typep (getf res5 :program) 'chroma-program)
                         (>= (getf res5 :rom-bytes) 32768)
                         (eq *active-chroma-program* saved-active))))

           ;; 2e. Live SameBoy boot verification on :space-traders scaffold (when available)
           (if (not (gbc:sameboy-available-p))
               (check "SameBoy unavailable; skipping live scaffold boot verification cleanly" t)
               (let ((sb (gbc:make-sameboy-machine :model :cgb-e))
                     (sb-path (concatenate 'string tmp-dir "sb-traders.chroma.lisp")))
                 (unwind-protect
                      (let* ((sb-res (chroma-create-scaffold-project :space-traders sb-path
                                                                     :name "w8-sb-traders"
                                                                     :title "SBTRADER"
                                                                     :machine sb
                                                                     :compile-p t)))
                        (gbc:gbc-step-frames sb 60)
                        (let* ((frame-cnt (gbc:gbc-read-u8 sb #xC000))
                               (rows (chroma-read-table sb 'commodities))
                               (row0-name (cdr (assoc :name (getf (first rows) :fields)))))
                          (check "live SameBoy boots :space-traders scaffold, advances frame counter, and seeds WRAM commodities"
                                 (and (eq (getf sb-res :ok) t)
                                      (plusp frame-cnt)
                                      (= (length rows) 4)
                                      (stringp row0-name)
                                      (search "FUEL" row0-name)))))
                   (ignore-errors (gbc:gbc-close sb))))))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; 3. CHROMA-COMPUTE-BANK-MAP (Live Program, Raw ROM & Empty)
;;; ---------------------------------------------------------------------------

(defun test-compute-bank-map ()
  (let ((mock (gbc:make-mock-gbc-machine))
        (prev-active *active-chroma-program*))
    (unwind-protect
         (progn
           ;; 3a. Live CHROMA-PROGRAM bank map (using space-traders scaffold with code+tiles+audio+data)
           (let* ((tmp-path (format nil "~A/bankmap-prog.chroma.lisp" (sb-posix:getenv "HOME")))
                  (res (chroma-create-scaffold-project :space-traders tmp-path
                                                       :name "w8-bm-traders"
                                                       :machine mock
                                                       :compile-p t))
                  (prog (getf res :program))
                  (bm (chroma-compute-bank-map mock :program prog))
                  (b0 (first (getf bm :banks)))
                  (all-banks-valid
                    (every (lambda (b)
                             (let ((cap (getf b :capacity))
                                   (used (getf b :used))
                                   (free (getf b :free))
                                   (seg-sum (reduce #'+ (getf b :segments)
                                                    :key (lambda (s) (getf s :size)))))
                               (and (= cap 16384)
                                    (= (+ used free) cap)
                                    (= (+ (getf b :code-bytes)
                                          (getf b :tile-bytes)
                                          (getf b :audio-bytes)
                                          (getf b :data-bytes))
                                       used)
                                    (= seg-sum cap))))
                           (getf bm :banks))))
             (check "chroma-compute-bank-map reports exact per-bank code/tiles/audio/data/free segments for live program"
                    (and (eq (getf bm :source) :program)
                         (>= (getf bm :total-bytes) 32768)
                         (>= (getf bm :bank-count) 2)
                         (= (+ (getf bm :used-bytes) (getf bm :free-bytes))
                            (getf bm :total-bytes))
                         all-banks-valid
                         (plusp (getf b0 :code-bytes))
                         (plusp (getf b0 :tile-bytes))
                         (plusp (getf b0 :audio-bytes))
                         (plusp (getf b0 :data-bytes)))))

           ;; 3b. Raw 64 KiB (4-bank) ROM in mock-gbc-machine (independent of *active-chroma-program*)
           (let ((raw-rom (make-array 65536 :element-type '(unsigned-byte 8) :initial-element #xFF)))
             ;; Populate Bank 0 header/code ($0100..$05FF) and Bank 1 data ($4000..$47FF); leave Banks 2 & 3 free
             (loop for i from #x0100 below #x0600 do (setf (aref raw-rom i) #x3E))
             (loop for i from #x4000 below #x4800 do (setf (aref raw-rom i) #xA5))
             (gbc:gbc-load-rom-octets mock raw-rom :title "RAW64K")
             (gbc:gbc-cdl-start mock)
             (gbc:gbc-step-frames mock 2)
             (let* ((bm-raw (chroma-compute-bank-map mock))
                    (banks (getf bm-raw :banks))
                    (b2 (nth 2 banks))
                    (b3 (nth 3 banks))
                    (segs-sum-ok
                      (every (lambda (b)
                               (= (reduce #'+ (getf b :segments) :key (lambda (s) (getf s :size)))
                                  (getf b :capacity)))
                             banks)))
               (check "chroma-compute-bank-map analyzes raw 64 KiB ROM in mock-gbc-machine with :source :rom"
                      (and (eq (getf bm-raw :source) :rom)
                           (= (getf bm-raw :total-bytes) 65536)
                           (= (getf bm-raw :bank-count) 4)
                           (= (+ (getf bm-raw :used-bytes) (getf bm-raw :free-bytes)) 65536)
                           segs-sum-ok
                           (plusp (getf (first banks) :used))
                           (plusp (getf (second banks) :used))
                           (= (getf b2 :used) 0)
                           (= (getf b2 :free) 16384)
                           (= (getf b3 :used) 0)
                           (= (getf b3 :free) 16384)))))

           ;; 3c. Empty state when machine is NIL and *active-chroma-program* is NIL
           (setf *active-chroma-program* nil)
           (let ((bm-empty (chroma-compute-bank-map nil)))
             (check "chroma-compute-bank-map returns clean :source :empty when no machine or program"
                    (and (eq (getf bm-empty :source) :empty)
                         (= (getf bm-empty :total-bytes) 0)
                         (= (getf bm-empty :bank-count) 0)
                         (null (getf bm-empty :banks))))))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w8-scaffolds")
  (test-scaffold-templates-and-generator)
  (test-compile-all-three-scaffolds)
  (test-compute-bank-map))
