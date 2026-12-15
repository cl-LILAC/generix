;;;; Standalone test suite for Wave 5 Track 4: Live Data-Table Inspector (`DATA`)
;;;;   - *CHROMA-TABLE-SCHEMAS*, DEFDATA-TABLE, MAKE-CHROMA-TABLE-SCHEMA, FIND-TABLE-SCHEMA
;;;;   - Live CHROMA-READ-TABLE & CHROMA-WRITE-TABLE-CELL (:ascii, :u16, :u8, :s8,
;;;;     :fixed8.8, :enum, :bits across :wram & :rom with zero reset)
;;;;   - Auto-inspection & live mutation of CHROMA-SLIME-ARENA entities & structs
;;;;     on both mock and live SameBoy
;;;;   - UI-CHROMA-DATA-INSPECTOR Motif spreadsheet rendering, cell selection,
;;;;     -10/-1/+1/+10 live value nudgers, and 0-B idle allocation gate
;;;;   - `chroma_inspect_table` MCP tool (list, read, live write, auto-entity)
;;;;
;;;;   HOME=/tmp/generix-test-chroma-w5-data sbcl --noinform --non-interactive \
;;;;     --load tests/test-chroma-w5-data-inspector.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w5-data")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w5-di-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w5-di-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w5-di-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w5-di-test-root*))
(asdf:load-system :generix/chroma)

;; Standalone compatibility before generix.asd wires data-inspector.lisp
(let ((sym (find-symbol "CHROMA-READ-TABLE" :generix.chroma)))
  (unless (and sym (fboundp sym))
    (load (merge-pathnames "apps/chroma/data-inspector.lisp" cl-user::*chroma-w5-di-test-root*))))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w5-data-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc  #:generix.gbc-studio)
                    (#:ui   #:generix.ui)
                    (#:cvs  #:generix.canvas)
                    (#:th   #:generix.theme)
                    (#:json #:generix.json)))
(in-package #:generix.chroma-w5-data-tests)

(setf *failure-limit* nil)

(defmacro check (label form)
  `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun %row-field (row key)
  (cdr (assoc key (getf row :fields))))

(defun %canvas-non-uniform-p (canvas)
  (let* ((w (cvs:canvas-width canvas))
         (h (cvs:canvas-height canvas))
         (sap (cvs:canvas-sap canvas))
         (n (* w h 4)))
    (when (and sap (>= n 8))
      (let ((first-word (sb-sys:sap-ref-32 sap 0)))
        (loop for off from 4 below n by 4
              when (/= (sb-sys:sap-ref-32 sap off) first-word)
                return t)))))

(defun %mcp-call-tool (server id tool-name &rest arg-kvs)
  (let ((args (make-hash-table :test #'equal))
        (params (make-hash-table :test #'equal))
        (req (make-hash-table :test #'equal)))
    (loop for (k v) on arg-kvs by #'cddr
          do (setf (gethash k args) v))
    (setf (gethash "name" params) tool-name
          (gethash "arguments" params) args
          (gethash "jsonrpc" req) "2.0"
          (gethash "id" req) id
          (gethash "method" req) "tools/call"
          (gethash "params" req) params)
    (let* ((line (gbc::%json-encode req))
           (resp-line (gbc:handle-mcp-json-line server line)))
      (and resp-line (json:parse-json resp-line)))))

(defun %click-node-local (node lx ly)
  (ui:ui-handle-pointer node :press
                        (+ (ui:ui-x node) lx)
                        (+ (ui:ui-y node) ly)
                        272 0))

;;; ---------------------------------------------------------------------------
;;; Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w5-data-inspector")
  ;; -------------------------------------------------------------------------
  ;; 1. Exports & DEFDATA-TABLE schema definitions
  ;; -------------------------------------------------------------------------
  (check "All Wave 5 Track 4 symbols are exported and defined"
         (and (boundp '*chroma-table-schemas*)
              (hash-table-p *chroma-table-schemas*)
              (fboundp 'make-chroma-table-schema)
              (macro-function 'defdata-table)
              (fboundp 'find-table-schema)
              (fboundp 'chroma-read-table)
              (fboundp 'chroma-write-table-cell)
              (find-class 'ui-chroma-data-inspector nil)
              (fboundp 'register-chroma-data-mcp-tools)
              (fboundp 'unregister-chroma-data-mcp-tools)))

  ;; Space Traders economy commodities table in WRAM ($C300, safe above game structs)
  (let ((comm (defdata-table commodities
                  (:base-address #xC300 :count 4 :region :wram)
                (:name :ascii :size 8)
                (:price :u16)
                (:stock :u8)
                (:volatility :enum (:low :med :high))
                (:flags :bits (:legal :scarce :contraband))
                (:trend :s8)
                (:mult :fixed8.8)))
        (waves (defdata-table enemy-waves
                   (:base-address #x0200 :count 3 :region :rom)
                 (:spawn-frame :u16)
                 (:kind :enum (:drone :turret :boss))
                 (:x :u8)
                 (:hp :u8))))
    (check "defdata-table registers typed economy & shmup wave schemas with exact strides"
           (and (typep comm 'chroma-table-schema)
                (typep waves 'chroma-table-schema)
                (eq comm (find-table-schema 'commodities))
                (eq comm (find-table-schema "commodities"))
                (eq waves (find-table-schema :enemy-waves))
                (= (generix.chroma::table-stride comm) 16)
                (= (generix.chroma::table-stride waves) 5)
                (eq (generix.chroma::table-region comm) :wram)
                (eq (generix.chroma::table-region waves) :rom))))

  ;; -------------------------------------------------------------------------
  ;; 2. Live CHROMA-READ-TABLE & CHROMA-WRITE-TABLE-CELL on mock-gbc-machine
  ;; -------------------------------------------------------------------------
  (let ((mock (gbc:make-mock-gbc-machine)))
    (unwind-protect
         (progn
           (gbc:gbc-step-frames mock 5)
           (let ((fc-before (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu mock))))
             ;; Seed row 0 & row 1 of commodities with every supported field type
             (chroma-write-table-cell mock 'commodities 0 :name "WATER")
             (chroma-write-table-cell mock 'commodities 0 :price 120)
             (chroma-write-table-cell mock 'commodities 0 :stock 45)
             (chroma-write-table-cell mock 'commodities 0 :volatility :low)
             (chroma-write-table-cell mock 'commodities 0 :flags '(:legal))
             (chroma-write-table-cell mock 'commodities 0 :trend -5)
             (chroma-write-table-cell mock 'commodities 0 :mult 1.5)

             (chroma-write-table-cell mock 'commodities 1 :name "SPICE")
             (chroma-write-table-cell mock 'commodities 1 :price 2400)
             (chroma-write-table-cell mock 'commodities 1 :stock 8)
             (chroma-write-table-cell mock 'commodities 1 :volatility :high)
             (chroma-write-table-cell mock 'commodities 1 :flags '(:scarce :contraband))
             (chroma-write-table-cell mock 'commodities 1 :trend 12)
             (let ((r1-updated (chroma-write-table-cell mock 'commodities 1 :mult 3.25))
                   (fc-after (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu mock)))
                   (rows (chroma-read-table mock 'commodities)))
               (check "chroma-read-table & chroma-write-table-cell decode :ascii/:u16/:u8/:enum/:bits/:s8/:fixed8.8 with zero reset"
                      (and (= fc-before fc-after)
                           (= (length rows) 4)
                           (= (getf (first rows) :index) 0)
                           (= (getf (first rows) :address) #xC300)
                           (string= (%row-field (first rows) :name) "WATER")
                           (= (%row-field (first rows) :price) 120)
                           (= (%row-field (first rows) :stock) 45)
                           (eq (%row-field (first rows) :volatility) :low)
                           (equal (%row-field (first rows) :flags) '(:legal))
                           (= (%row-field (first rows) :trend) -5)
                           (< (abs (- (%row-field (first rows) :mult) 1.5d0)) 0.01d0)
                           (string= (%row-field r1-updated :name) "SPICE")
                           (= (%row-field r1-updated :price) 2400)
                           (eq (%row-field r1-updated :volatility) :high)
                           (equal (%row-field r1-updated :flags) '(:scarce :contraband))
                           (= (%row-field r1-updated :trend) 12)
                           (< (abs (- (%row-field r1-updated :mult) 3.25d0)) 0.01d0)))))

           ;; ROM-region wave table live patch
           (chroma-write-table-cell mock 'enemy-waves 1 :spawn-frame 360)
           (chroma-write-table-cell mock 'enemy-waves 1 :kind :boss)
           (chroma-write-table-cell mock 'enemy-waves 1 :x 80)
           (let* ((w1 (chroma-write-table-cell mock 'enemy-waves 1 :hp 25))
                  (all-w (chroma-read-table mock 'enemy-waves)))
             (check "ROM-region wave table patches and reads back cleanly"
                    (and (= (length all-w) 3)
                         (= (getf w1 :address) (+ #x0200 5))
                         (= (%row-field w1 :spawn-frame) 360)
                         (eq (%row-field w1 :kind) :boss)
                         (= (%row-field w1 :x) 80)
                         (= (%row-field w1 :hp) 25)))))
      (ignore-errors (gbc:gbc-close mock))))

  ;; -------------------------------------------------------------------------
  ;; 3. Auto-inspection of CHROMA-SLIME-ARENA entities & structs (+ live SameBoy)
  ;; -------------------------------------------------------------------------
  (let* ((slime-prog (build-chroma-slime-arena))
         (slime-rom (program-rom-octets slime-prog))
         (*active-chroma-program* slime-prog))
    ;; Mock auto-inspection check (always runs)
    (let ((mock (gbc:make-mock-gbc-machine)))
      (unwind-protect
           (progn
             (gbc:gbc-load-rom-octets mock slime-rom :title "SLIMEARENA")
             (chroma-write-table-cell mock 'slime 0 :hp 7 :program slime-prog)
             (chroma-write-table-cell mock 'slime 0 :state :hop :program slime-prog)
             (chroma-write-table-cell mock 'player 0 :score 33 :program slime-prog)
             (let ((slime-rows (chroma-read-table mock 'slime :program slime-prog))
                   (player-rows (chroma-read-table mock 'player :program slime-prog)))
               (check "Auto-inspection reads/writes chroma-slime-arena entities & structs on mock"
                      (and (= (length slime-rows) 4)
                           (= (%row-field (first slime-rows) :hp) 7)
                           (eq (%row-field (first slime-rows) :state) :hop)
                           (= (length player-rows) 1)
                           (= (%row-field (first player-rows) :score) 33)))))
        (ignore-errors (gbc:gbc-close mock))))

    ;; Live SameBoy verification when available
    (if (gbc:sameboy-available-p)
        (let ((sb (gbc:make-sameboy-machine :model :cgb-e)))
          (unwind-protect
               (progn
                 (gbc:gbc-load-rom-octets sb slime-rom :title "SLIMEARENA")
                 ;; Step >= 95 frames past CGB boot ROM so slime-arena initializes WRAM & spawns 4 slimes
                 (gbc:gbc-step-frames sb 95)
                 (let* ((fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu sb)))
                        ;; 1. Live defdata-table on SameBoy WRAM ($C300)
                        (_w0 (chroma-write-table-cell sb 'commodities 0 :name "FUEL"))
                        (_w1 (chroma-write-table-cell sb 'commodities 0 :price 425))
                        (_w2 (chroma-write-table-cell sb 'commodities 0 :volatility :med))
                        (c0 (first (chroma-read-table sb 'commodities)))
                        ;; 2. Auto-inspect live slime entities & patch slot 0
                        (slimes-before (chroma-read-table sb 'slime :program slime-prog))
                        (s0-patched (chroma-write-table-cell sb 'slime 0 :hp 9 :program slime-prog))
                        (s0-state (chroma-write-table-cell sb 'slime 0 :state :hop :program slime-prog))
                        ;; 3. Auto-inspect live player struct & patch score
                        (p-before (first (chroma-read-table sb 'player :program slime-prog)))
                        (p-after (chroma-write-table-cell sb 'player 0 :score 77 :program slime-prog))
                        (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu sb))))
                   (declare (ignore _w0 _w1 _w2))
                   (check "Live SameBoy data-table + chroma-slime-arena entity/struct inspection & zero-reset patching"
                          (and (= fc0 fc1)
                               (string= (%row-field c0 :name) "FUEL")
                               (= (%row-field c0 :price) 425)
                               (eq (%row-field c0 :volatility) :med)
                               (= (length slimes-before) 4)
                               (= (%row-field (first slimes-before) :active) 1)
                               (= (%row-field s0-patched :hp) 9)
                               (eq (%row-field s0-state :state) :hop)
                               (= (%row-field p-before :hp) 10)
                               (= (%row-field p-after :score) 77)))))
            (ignore-errors (gbc:gbc-close sb))))
        (format t "~&[INFO] SameBoy unavailable; skipping live SameBoy data-inspector checks.~%"))

    ;; -----------------------------------------------------------------------
    ;; 4. Motif UI-CHROMA-DATA-INSPECTOR: render, cell click, nudgers & 0-B idle
    ;; -----------------------------------------------------------------------
    (let* ((mock (gbc:make-mock-gbc-machine))
           (root (make-instance 'ui:ui-root))
           (insp (make-instance 'ui-chroma-data-inspector
                                :app nil
                                :machine mock
                                :program slime-prog
                                :table "COMMODITIES"))
           (canvas (cvs:make-rgba-canvas 560 300))
           (theme (th:active-theme)))
      (unwind-protect
           (progn
             (gbc:gbc-load-rom-octets mock slime-rom :title "SLIMEARENA")
             (chroma-write-table-cell mock 'commodities 0 :name "ORE")
             (chroma-write-table-cell mock 'commodities 0 :price 100)
             (chroma-write-table-cell mock 'commodities 0 :stock 20)
             (chroma-write-table-cell mock 'commodities 0 :volatility :low)
             (ui:ui-attach root insp)
             (ui:ui-layout root 0 0 560 300)
             (ui:ui-render root canvas theme root)

             (check "ui-chroma-data-inspector lays out and renders Motif spreadsheet pixels"
                    (and (typep insp 'ui:ui-node)
                         (= (ui:ui-w insp) 560)
                         (= (ui:ui-h insp) 300)
                         (%canvas-non-uniform-p canvas)))

             ;; Click cell (row 0, col 1 = :price) then click +10 (idx 3) and -1 (idx 1)
             (multiple-value-bind (cx cy cw ch) (generix.chroma::%data-inspector-cell-rect insp 0 1)
               (%click-node-local insp (+ cx (floor cw 2)) (+ cy (floor ch 2))))
             (multiple-value-bind (bx by bw bh) (generix.chroma::%data-inspector-nudge-rect insp 3) ; +10
               (%click-node-local insp (+ bx (floor bw 2)) (+ by (floor bh 2))))
             (multiple-value-bind (bx by bw bh) (generix.chroma::%data-inspector-nudge-rect insp 1) ; -1
               (%click-node-local insp (+ bx (floor bw 2)) (+ by (floor bh 2))))
             (let ((p-after (%row-field (first (chroma-read-table mock 'commodities)) :price)))
               (check "Clicking spreadsheet cell and +10/-1 nudger buttons live-patches WRAM (100 -> 109)"
                      (= p-after 109)))

             ;; Click cell (row 0, col 3 = :volatility) and click +1 (idx 2) -> cycles :low -> :med
             (multiple-value-bind (cx cy cw ch) (generix.chroma::%data-inspector-cell-rect insp 0 3)
               (%click-node-local insp (+ cx (floor cw 2)) (+ cy (floor ch 2))))
             (multiple-value-bind (bx by bw bh) (generix.chroma::%data-inspector-nudge-rect insp 2) ; +1
               (%click-node-local insp (+ bx (floor bw 2)) (+ by (floor bh 2))))
             (let ((v-after (%row-field (first (chroma-read-table mock 'commodities)) :volatility)))
               (check "Nudging :enum cell cycles enum values live (:low -> :med)"
                      (eq v-after :med)))

             ;; Switch table via clicking a table pill (e.g. index 1)
             (when (>= (length (generix.chroma::%di-cached-tables insp)) 2)
               (let ((target-name (aref (generix.chroma::%di-cached-tables insp) 1)))
                 (multiple-value-bind (px py pw ph) (generix.chroma::%data-inspector-pill-rect insp 1)
                   (%click-node-local insp (+ px (floor pw 2)) (+ py (floor ph 2))))
                 (check "Clicking table selector pill switches active table cleanly"
                        (string-equal (generix.chroma::data-inspector-selected-table insp) target-name))))

             ;; 0-B Idle Allocation Gate
             (ui:ui-render root canvas theme root)
             (let* ((spkg (find-package :generix.session))
                    (pollers-sym (and spkg (find-symbol "*SESSION-STEP-POLLERS*" spkg)))
                    (pollers (and pollers-sym (boundp pollers-sym) (symbol-value pollers-sym)))
                    (has-di-poller (find-if (lambda (p)
                                              (search "DATA-INSPECTOR" (string-upcase (princ-to-string (car p)))))
                                            pollers))
                    (paints0 (ui:ui-paint-count root))
                    (layouts0 (ui:ui-layout-count root)))
               (dotimes (i 64) (generix.chroma::%data-inspector-ensure-cache insp))
               (sb-ext:gc :full t)
               (let ((b0 (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096) (generix.chroma::%data-inspector-ensure-cache insp))
                 (let ((idle-bytes (- (sb-ext:get-bytes-consed) b0)))
                   (check (format nil "ui-chroma-data-inspector 0-B idle gate (4096 checks = ~D B, 0 pollers)" idle-bytes)
                          (and (null has-di-poller)
                               (zerop idle-bytes)
                               (= paints0 (ui:ui-paint-count root))
                               (= layouts0 (ui:ui-layout-count root))))))))
        (ignore-errors (cvs:destroy-rgba-canvas canvas))
        (ignore-errors (gbc:gbc-close mock))))

    ;; -----------------------------------------------------------------------
    ;; 5. MCP Tool: chroma_inspect_table
    ;; -----------------------------------------------------------------------
    (register-chroma-data-mcp-tools)
    (let* ((defs (gbc:gbc-mcp-tool-definitions))
           (names (map 'list (lambda (d) (gethash "name" d)) defs)))
      (check "register-chroma-data-mcp-tools exposes chroma_inspect_table"
             (not (null (member "chroma_inspect_table" names :test #'string=)))))

    (let ((mock (gbc:make-mock-gbc-machine)))
      (unwind-protect
           (progn
             (gbc:gbc-load-rom-octets mock slime-rom :title "SLIMEARENA")
             (chroma-write-table-cell mock 'commodities 0 :name "GEMS")
             (chroma-write-table-cell mock 'commodities 0 :price 500)
             (let* ((srv (make-instance 'gbc:gbc-mcp-server :machine mock))
                    (r-list (%mcp-call-tool srv 1 "chroma_inspect_table"))
                    (sc-list (gethash "structuredContent" (gethash "result" r-list)))
                    (r-read (%mcp-call-tool srv 2 "chroma_inspect_table"
                                            "table" "COMMODITIES" "row" 0))
                    (sc-read (gethash "structuredContent" (gethash "result" r-read)))
                    (r-write (%mcp-call-tool srv 3 "chroma_inspect_table"
                                             "table" "COMMODITIES" "row" 0
                                             "field" "price" "value" 888))
                    (sc-write (gethash "structuredContent" (gethash "result" r-write)))
                    (r-ent (%mcp-call-tool srv 4 "chroma_inspect_table"
                                           "table" "slime"
                                           "program" "chroma-slime-arena"))
                    (sc-ent (gethash "structuredContent" (gethash "result" r-ent))))
               (check "MCP chroma_inspect_table lists declared tables, entities, and structs"
                      (and sc-list
                           (>= (gethash "count" sc-list) 2)
                           (find "COMMODITIES" (gethash "tables" sc-list) :test #'string-equal)))
               (check "MCP chroma_inspect_table reads decoded row fields"
                      (and sc-read
                           (= (gethash "row_count" sc-read) 1)
                           (let* ((row0 (aref (gethash "rows" sc-read) 0))
                                  (flds (gethash "fields" row0)))
                             (and (string= (gethash "name" flds) "GEMS")
                                  (= (gethash "price" flds) 500)))))
               (check "MCP chroma_inspect_table live-patches cell value with zero reset"
                      (and sc-write
                           (eq (gethash "patched" sc-write) t)
                           (= (gethash "price" (gethash "fields" (gethash "updated_row" sc-write))) 888)
                           (= (%row-field (first (chroma-read-table mock 'commodities)) :price) 888)))
               (check "MCP chroma_inspect_table auto-inspects chroma-slime-arena entities"
                      (and sc-ent
                           (= (gethash "row_count" sc-ent) 4)))))
        (ignore-errors (gbc:gbc-close mock))))

    (unregister-chroma-data-mcp-tools)
    (let* ((defs (gbc:gbc-mcp-tool-definitions))
           (names (map 'list (lambda (d) (gethash "name" d)) defs)))
      (check "unregister-chroma-data-mcp-tools removes chroma_inspect_table cleanly"
             (null (member "chroma_inspect_table" names :test #'string=))))
    (register-chroma-data-mcp-tools)))
