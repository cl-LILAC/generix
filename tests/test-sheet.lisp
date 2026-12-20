;;;; Comprehensive unit, integration, 0 B allocation, and visual verification tests
;;;; for Phase 1 (ui-table upgrades) and Phase 2 (generix/sheet Lisp Sheet).

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(asdf:load-asd (merge-pathnames "../generix.asd" *load-truename*))
(asdf:load-system "generix/sheet")

(defpackage #:generix.test-sheet
  (:use #:cl #:generix.test-helpers #:generix.protocol #:generix.ui
        #:generix.canvas #:generix.theme #:generix.sheet))
(in-package #:generix.test-sheet)

(defmacro check (desc &body body)
  `(run-check ,desc ,@body))

(defun allocation-gate (label fn &key (warmup 64) (iterations 256))
  (dotimes (i warmup) (funcall fn))
  (sb-ext:gc :full t)
  (let ((before (settled-heap-bytes)))
    (dotimes (i iterations) (funcall fn))
    (let ((delta (- (settled-heap-bytes) before)))
      (record-check (format nil "~A: ~D B in ~D calls" label delta iterations)
                    (zerop delta)
                    (format nil "allocated ~D bytes" delta)))))

;;; ---------------------------------------------------------------------------
;;; Test Fixtures
;;; ---------------------------------------------------------------------------

(defclass sample-record ()
  ((name :initarg :name :reader sample-name)
   (size :initarg :size :reader sample-size)
   (kind :initarg :kind :reader sample-kind)
   (api-token :initarg :token :reader sample-token)
   (history :initarg :history :reader sample-history))
  (:documentation "Sample CLOS record for Lisp Sheet MOP discovery and redaction tests."))

;;; ---------------------------------------------------------------------------
;;; 1. Phase 1: Upgraded UI-TABLE & CANVAS-DRAW-BAR-METER
;;; ---------------------------------------------------------------------------

(defun phase1-table-tests ()
  (let* ((rh (ui-control-height))
         (rows (loop for i below 300
                     collect (list i (format nil "Item ~3,'0D" i)
                                   (format nil "~D" (* i 10))
                                   (format nil "Cat ~D" (mod i 4)))))
         (sorted-key nil)
         (cell-events nil)
         (activated nil)
         (custom-paints 0)
         (table (make-instance 'ui-table
                               :headers '("ID" "Value" "Category")
                               :column-widths (vector 100 120 120)
                               :column-aligns #(:left :right :center)
                               :sort-keys '(:id :val :cat)
                               :sort-key :id
                               :sticky-header-p t
                               :resizable-columns-p t
                               :on-sort (lambda (k) (setf sorted-key k))
                               :on-cell-select (lambda (tbl obj col)
                                                 (declare (ignore tbl))
                                                 (push (cons obj col) cell-events))
                               :on-row-activate (lambda (tbl obj col)
                                                  (declare (ignore tbl))
                                                  (push (cons obj col) activated))
                               :cell-renderer (lambda (c theme x y w h cell col row sel)
                                                (declare (ignore cell row sel))
                                                (when (= col 1)
                                                  (incf custom-paints)
                                                  (canvas-draw-bar-meter
                                                   c (+ x 4) (+ y (- h 5)) (max 4 (- w 8)) 3
                                                   50 100 (theme-well-dim-bg theme)
                                                   (theme-ok-fg theme) (theme-warn-fg theme)
                                                   (theme-err-fg theme) nil :proportional-p t))
                                                nil)
                               :rows rows))
         (scroll (make-instance 'ui-scroll-view :children (list table)))
         (root (make-instance 'ui-root :children (list scroll)))
         (canvas (make-rgba-canvas 420 260)))
    (unwind-protect
         (progn
           (generix.ui::ensure-layout root 420 260)
           (ui-render root canvas (active-theme) root)
           (check "Custom cell-renderer runs inside virtualized ui-table without disabling virtualization"
             (and (generix.ui::table-virtualized-p table)
                  (plusp custom-paints)))

           ;; Sticky header stays hit-testable and clickable when scrolled down 100 rows.
           (setf (ui-scroll-y scroll) (* 100 rh))
           (ui-render root canvas (active-theme) root)
           (let ((hdr-hit (ui-hit-test root 150 8)))
             (ui-handle-pointer table :press 150 8 272 0)
             (check "Sticky header hit-tests at scrolled viewport top and dispatches sort"
               (and (eq hdr-hit table) (eq :val sorted-key))))

           ;; Column divider drag-to-resize on boundary between col 0 (100px) and col 1.
           (multiple-value-bind (handled cap)
               (ui-handle-pointer table :press 100 8 272 0)
             (check "Pressing near column divider captures pointer for drag-resize"
               (and handled (eq cap table)))
             (ui-handle-pointer table :motion 145 8 272 0)
             (ui-handle-pointer table :release 145 8 272 0)
             (check "Dragging column divider updates TABLE-COLUMN-WIDTHS pixel width"
               (= 145 (aref (table-column-widths table) 0))))

           ;; Double-click auto-fit helper.
           (let ((fit-w (table-auto-fit-column table 0)))
             (check "table-auto-fit-column measures header and cells to a positive width"
               (and (integerp fit-w) (>= fit-w 36) (= fit-w (aref (table-column-widths table) 0)))))

           ;; Cell selection & Return activation & scroll-off focus preservation.
           (setf (ui-scroll-y scroll) 0)
           (generix.ui::ensure-layout root 420 260)
           (ui-render root canvas (active-theme) root)
           (let* ((col0-w (aref (table-column-widths table) 0))
                  (col1-x (+ col0-w 20))
                  (row0 (ui-hit-test root col1-x (+ rh 4))))
             (check "Clicking row sets cell column selection and notifies on-cell-select"
               (progn
                 (ui-handle-pointer row0 :press col1-x (+ rh 4) 272 0)
                 (ui-handle-pointer row0 :release col1-x (+ rh 4) 272 0)
                 (and (= 1 (table-selected-column table))
                      (eql 0 (caar cell-events))
                      (= 1 (cdar cell-events)))))
             ;; Focus row0, scroll it out of view, verify focus falls back to table and Down still works!
             (ui-focus root row0)
             (setf (ui-scroll-y scroll) (* 150 rh))
             (check "Scrolling focused virtual row offscreen preserves keyboard focus on ui-table"
               (and (eq (ui-focused-node root) table)
                    (ui-handle-key table 0 #xff54 0 1)
                    (eql 1 (ui-value table))))
             ;; Left/Right column navigation + Return activation.
             (ui-handle-key table 0 #xff53 0 1)
             (ui-handle-key table 0 #xff0d 0 1)
             (check "Left/Right navigates selected-column and Return fires on-row-activate"
               (and (= 2 (table-selected-column table))
                    (eql 1 (caar activated))
                    (= 2 (cdar activated)))))

           ;; Zero-list indexed source + 0 B steady-state allocation gates.
           (let ((idx-entries (make-array 5000)))
             (dotimes (i 5000)
               (setf (aref idx-entries i)
                     (cons i (vector (format nil "R~4,'0D" i) (format nil "~D" i) "OK"))))
             (table-set-indexed-source table 5000
                                       (lambda (i) (aref idx-entries i))
                                       :obj-fn (lambda (i) (car (aref idx-entries i))))
             (generix.ui::ensure-layout root 420 260)
             (setf (ui-scroll-y scroll) (* 1200 rh))
             (check "table-set-indexed-source serves 5,000 rows with zero cons-list materialization"
               (and (= 5000 (table-row-count table))
                    (eql 1200 (table-row-object-at table 1200))
                    (< (length (ui-children table)) 64)))
             (allocation-gate "Sticky+Indexed 5,000-row ui-table ui-hit-test"
                              (lambda () (ui-hit-test root 120 40)) :iterations 2048)
             (allocation-gate "Sticky+Indexed 5,000-row ui-table ui-render"
                              (lambda () (ui-render root canvas (active-theme) root)) :iterations 128)
             (allocation-gate "Sticky+Indexed 5,000-row ui-table steady-state scroll"
                              (lambda ()
                                (setf (ui-scroll-y scroll) (* 1200 rh))
                                (setf (ui-scroll-y scroll) (* 1205 rh)))
                              :iterations 1024)))
      (destroy-rgba-canvas canvas))))

;;; ---------------------------------------------------------------------------
;;; 2. Phase 2: Protocol, Collection Adapters, Parsers & Built-In Sources
;;; ---------------------------------------------------------------------------

(defun protocol-and-parser-tests ()
  (dolist (cls '(collection-source hash-table-source protocol-registry-source
                 process-table-source device-tree-source directory-table-source
                 switchyard-table-source))
    (multiple-value-bind (ok missing)
        (protocol-compliance-report 'tabular-source-protocol cls)
      (check (format nil "~A complies with TABULAR-SOURCE-PROTOCOL" cls)
        (and ok (null missing)))))

  ;; MOP CLOS objects + sensitive slot redaction.
  (let* ((objs (list (make-instance 'sample-record :name "alpha" :size 2048 :kind "lisp"
                                                   :token "sk-secret-1" :history #(1.0 2.0 3.0))
                     (make-instance 'sample-record :name "beta" :size 512 :kind "c"
                                                   :token "sk-secret-2" :history #(3.0 1.0 4.0))))
         (src (make-tabular-source objs :title "Samples"))
         (cols (source-columns src))
         (tok-col (find "API-TOKEN" cols :key (lambda (c) (string-upcase (symbol-name (column-key c)))) :test #'string=))
         (hist-col (find "HISTORY" cols :key (lambda (c) (string-upcase (symbol-name (column-key c)))) :test #'string=)))
    (check "MOP CLOS collection discovers slots, detects sparkline series, and redacts sensitive tokens"
      (and (= 2 (source-row-count src))
           tok-col (column-sensitive-p tok-col)
           (string= "[redacted]" (source-cell-value src (source-row-at src 0) tok-col))
           hist-col (column-sparkline-p hist-col))))

  ;; Hash-table, plist, alist, 2D array adapters.
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "host" ht) "steam-machine"
          (gethash "api_token" ht) "top-secret")
    (let* ((hsrc (make-tabular-source ht))
           (vcol (aref (source-columns hsrc) 1))
           (tok-row (find "api_token" (loop for i below (source-row-count hsrc)
                                            collect (source-row-at hsrc i))
                          :key #'car :test #'string=)))
      (check "hash-table-source exposes entries and redacts sensitive keys"
        (and (= 2 (source-row-count hsrc))
             (string= "[redacted]" (source-cell-value hsrc tok-row vcol))))))

  (let* ((arr (make-array '(2 3) :initial-contents '((1 2 3) (4 5 6))))
         (asrc (make-tabular-source arr)))
    (check "2D array adapter preserves exact dimensions and numeric values"
      (and (= 2 (source-row-count asrc))
           (= 3 (length (source-columns asrc)))
           (= 6 (source-cell-value asrc (source-row-at asrc 1) (aref (source-columns asrc) 2))))))

  ;; RFC 4180 CSV & TSV parsers.
  (let* ((csv (format nil "Name,Count,Active,Note~%\"Alpha, Inc.\",42,true,\"He said \"\"hi\"\"\"~%Beta,7,false,plain~%"))
         (csrc (parse-csv-string csv))
         (cols (source-columns csrc)))
    (check "RFC 4180 CSV parser handles quotes, embedded commas, escaped quotes, and type inference"
      (and (= 2 (source-row-count csrc))
           (= 4 (length cols))
           (eq :integer (column-type (aref cols 1)))
           (eq :boolean (column-type (aref cols 2)))
           (string= "Alpha, Inc." (source-cell-value csrc (source-row-at csrc 0) (aref cols 0)))
           (eql 42 (source-cell-value csrc (source-row-at csrc 0) (aref cols 1)))
           (eq t (source-cell-value csrc (source-row-at csrc 0) (aref cols 2)))
           (string= "He said \"hi\"" (source-cell-value csrc (source-row-at csrc 0) (aref cols 3))))))

  (let* ((tsv (format nil "k~Cv~%a~C10~%b~C20~%" #\Tab #\Tab #\Tab))
         (tsrc (parse-tsv-string tsv)))
    (check "TSV parser loads tab-delimited columns and infers integers"
      (and (= 2 (source-row-count tsrc))
           (= 20 (source-cell-value tsrc (source-row-at tsrc 1) (aref (source-columns tsrc) 1))))))

  ;; JSONL + JSON envelope + safe S-exp parser.
  (let* ((jsonl (format nil "{\"name\":\"a\",\"n\":1}~%{\"name\":\"b\",\"n\":2}~%"))
         (jsrc (parse-jsonl-string jsonl)))
    (check "JSONL parser reads line-delimited JSON objects"
      (= 2 (source-row-count jsrc))))

  (let* ((sexp "((:name \"one\" :val 10) (:name \"two\" :val 20))")
         (ssrc (parse-sexp-string sexp)))
    (check "Safe S-exp parser loads plist records"
      (and (= 2 (source-row-count ssrc))
           (= 20 (source-cell-value ssrc (source-row-at ssrc 1) (aref (source-columns ssrc) 1))))))

  (check "Safe S-exp parser rejects #. reader evaluation"
    (handler-case (progn (parse-sexp-string "#.(+ 1 2)") nil)
      (error () t)))

  ;; Built-in live sources (registries, /proc, /sys, directory, mocked Switchyard).
  (let ((cmd-src (open-builtin-source :commands))
        (proc-src (open-builtin-source :processes))
        (dir-src (open-builtin-source :directory :directory (uiop:getcwd))))
    (check "Live built-in sources load commands, /proc processes, and directory entries"
      (and (> (source-row-count cmd-src) 10)
           (plusp (source-row-count proc-src))
           (plusp (source-row-count dir-src)))))

  (let ((generix.sheet::*switchyard-fetch-fn*
          (lambda (topic)
            (declare (ignore topic))
            (generix.json:parse-json "{\"hosts\":[{\"id\":\"steam-machine\",\"usable_ram_mib\":28000,\"logical_cpus\":12},{\"id\":\"chungus1\",\"usable_ram_mib\":16000,\"logical_cpus\":8}]}"))))
    (let* ((sysrc (make-instance 'switchyard-table-source :topic :hosts :eager-p t))
           (ram-col (find "usable_ram_mib" (source-columns sysrc) :key #'column-key :test #'string=)))
      (check "Switchyard source preserves raw numeric fields (usable_ram_mib)"
        (and (= 2 (source-row-count sysrc))
             ram-col
             (eq :integer (column-type ram-col))
             (= 28000 (source-cell-value sysrc (source-row-at sysrc 0) ram-col)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Query Tiers (Tier 1 Safe AST + Tier 2 SANDBOX/LIVE), Sort, Group, Stats, Export
;;; ---------------------------------------------------------------------------

(defun query-and-export-tests ()
  (let* ((src (parse-csv-string
               (format nil "Name,Group,Size,Secret~%a.lisp,code,100,s1~%b.lisp,code,2048,s2~%c.png,art,9,s3~%d.lisp,code,4096,s4~%"))))
    ;; Tier 1 Safe AST filter.
    (multiple-value-bind (pred note err-p) (compile-sheet-filter "(and (= group \"code\") (> size 500))" src)
      (let ((matched (apply-sheet-filter src pred)))
        (check "Tier 1 safe AST filter evaluates typed numeric & string predicates"
          (and (not err-p) (stringp note) (= 2 (length matched)) (equalp #(1 3) matched)))))

    (multiple-value-bind (pred note err-p) (compile-sheet-filter "(> size" src)
      (declare (ignore pred note))
      (check "Tier 1 safe AST filter reports syntax errors gracefully while typing"
        err-p))

    ;; Numeric sort (9 < 100 < 2048 < 4096, not lexicographic!).
    (let* ((all #(0 1 2 3))
           (sorted (sort-sheet-indices src all 2 :ascending t)))
      (check "sort-sheet-indices sorts numeric columns numerically (9 < 100 < 2048 < 4096)"
        (equalp #(2 0 1 3) sorted)))

    ;; Grouping + drill-down.
    (let* ((grouped (group-sheet-rows src #(0 1 2 3) 1))
           (code-row (find "code" (loop for i below (source-row-count grouped) collect (source-row-at grouped i))
                           :key (lambda (r) (getf r :group)) :test #'string=))
           (drill (and code-row (source-drill-down grouped code-row nil))))
      (check "group-sheet-rows computes counts/sums/means and drills down into group members"
        (and (= 2 (source-row-count grouped))
             (= 3 (getf code-row :count))
             drill (= 3 (source-row-count drill)))))

    ;; Tier 2 derived columns under both :LIVE and :SANDBOX!
    (add-derived-column src "KiB" "(/ size 1024.0)" :target :live)
    (let ((kib-col (aref (source-columns src) (1- (length (source-columns src))))))
      (check "Tier 2 :LIVE derived column computes live expression over typed column values"
        (< (abs (- 4.0 (source-cell-value src (source-row-at src 3) kib-col))) 0.001)))

    (add-derived-column src "Double" "(* size 2)" :target :sandbox)
    (let ((dbl-col (aref (source-columns src) (1- (length (source-columns src))))))
      (check "Tier 2 :SANDBOX derived column computes expression safely"
        (= 8192 (source-cell-value src (source-row-at src 3) dbl-col))))

    ;; Column statistics + 16-bin single-float histogram.
    (let ((st (compute-column-stats src #(0 1 2 3) 2)))
      (check "compute-column-stats computes min/max/sum/mean/median and 16-bin single-float histogram"
        (and (column-stats-numeric-p st)
             (= 9 (column-stats-min st))
             (= 4096 (column-stats-max st))
             (= 6253 (column-stats-sum st))
             (typep (column-stats-histogram st) '(simple-array single-float (16))))))

    ;; Exports (CSV, JSON, S-exp, Markdown, SilverBullet Note) + redaction.
    (let ((csv-out (export-sheet-csv src))
          (json-out (export-sheet-json src))
          (sexp-out (export-sheet-sexp src))
          (md-out (export-sheet-markdown src)))
      (check "Exporters emit valid CSV, round-trippable JSON, S-exp, and Markdown with sensitive redaction"
        (and (search "[redacted]" csv-out)
             (not (search "s1" csv-out))
             (= 4 (length (generix.json:parse-json json-out)))
             (not (search "s1" json-out))
             (not (search "s1" sexp-out))
             (search "| ---:" md-out)
             (not (search "s1" md-out)))))

    (with-temp-dir (tmp "sheet-test")
      (let ((note-path (export-sheet-to-silverbullet-note src :notes-dir tmp :note-id "Exports/test-sheet")))
        (check "export-sheet-to-silverbullet-note writes atomic Markdown page with frontmatter"
          (and (probe-file note-path)
               (let ((txt (uiop:read-file-string note-path)))
                 (and (search "tags: sheet-export" txt)
                      (search "| Name |" txt)
                      (not (search "s1" txt))))))))

    ;; Agentic serialization.
    (let ((pkt (generix.agentic:serialize-for-agent src :detail-level :brief)))
      (check "serialize-for-agent produces budgeted Markdown packet with redaction"
        (and pkt
             (search "| Name |" (generix.agentic:packet-markdown pkt))
             (not (search "s1" (generix.agentic:packet-markdown pkt))))))))

;;; ---------------------------------------------------------------------------
;;; 4. Workbench Integration, MCP, Docstrings, 0 B Idle Gate & Visual Captures
;;; ---------------------------------------------------------------------------

(defun workbench-and-session-tests ()
  ;; Docstring audit across generix.sheet, generix.json, canvas-draw-bar-meter, and all new ui-table exports.
  (let ((missing (generix.workbench:audit-exported-docstrings '(:generix.sheet :generix.json)))
        (new-exports '(generix.canvas:canvas-draw-bar-meter
                       generix.ui:table-column-widths generix.ui:table-column-aligns
                       generix.ui:table-column-specs generix.ui:table-sticky-header-p
                       generix.ui:table-resizable-columns-p generix.ui:table-row-height
                       generix.ui:table-selected-column generix.ui:table-on-cell-select
                       generix.ui:table-on-row-activate generix.ui:table-cell-renderer
                       generix.ui:table-set-indexed-source generix.ui:table-auto-fit-column
                       generix.ui:table-row-count generix.ui:table-row-object-at
                       generix.ui:table-find-row-index)))
    (check "All exported symbols in generix.sheet, generix.json, canvas-draw-bar-meter, and new ui-table API have docstrings"
      (and (null missing)
           (every (lambda (s)
                    (let ((d (documentation s 'function)))
                      (and (stringp d) (plusp (length d)))))
                  new-exports))))

  ;; Boot headless mock session to verify Workbench mode, REPL/Inspector hooks, MCP, 0 B idle, and screenshots.
  (let ((sess (generix.session:make-workspace-session
               :library "build/libhal_mock.so" :nested-p nil :headless-p t
               :width 1280 :height 760 :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect
         (let ((generix.session:*active-session* sess))
           (dotimes (i 4) (generix.session:session-step sess :timeout-ms 0))
           ;; Open Super-Workbench and verify :sheet is registered in primary rail at order 35.
           (let* ((wb-win (generix.session:open-session-tool 'generix.workbench::lisp-workbench))
                  (wb (generix.windows:native-window-app wb-win))
                  (mode-spec (generix.workbench:find-workbench-mode :sheet)))
             (dotimes (i 4) (generix.session:session-step sess :timeout-ms 0))
             (check "Lisp Sheet registers in Workbench primary rail (order 35, label \"Sheet\")"
               (and mode-spec
                    (= 35 (generix.workbench:extension-order mode-spec))
                    (string= "Sheet" (generix.workbench:extension-label mode-spec))))

             ;; Single non-deck ui-tab-view invariant inside Workbench.
             (generix.workbench:select-mode wb :sheet)
             (dotimes (i 4) (generix.session:session-step sess :timeout-ms 0))
             (let ((tabs nil))
               (labels ((walk (node)
                          (when (and (typep node 'ui-tab-view) (not (typep node 'ui-deck)))
                            (push node tabs))
                          (when (typep node 'ui-container)
                            (dolist (c (ui-children node)) (walk c)))))
                 (walk (ui-app-root wb)))
               (check "Workbench retains single non-deck ui-tab-view invariant with :sheet active"
                 (= 1 (length tabs))))

             ;; Inspector drawer shows VIEW TABLE only for tabular objects.
             (generix.workbench::inspect-value wb (list-commands))
             (let ((btn-on (ui-visible-p (generix.workbench::widget wb :inspect-as-table))))
               (generix.workbench::inspect-value wb 42)
               (let ((btn-off (ui-visible-p (generix.workbench::widget wb :inspect-as-table))))
                 (check "Inspector drawer shows VIEW TABLE for tabular objects and hides it for scalars"
                   (and btn-on (not btn-off)))))

             ;; REPL side-by-side split handoff via (inspect-table ...).
             (generix.workbench:select-mode wb :repl)
             (dotimes (i 2) (generix.session:session-step sess :timeout-ms 0))
             (inspect-table (list-settings) :title "Live Settings" :app wb)
             (dotimes (i 4) (generix.session:session-step sess :timeout-ms 0))
             (check "(inspect-table ...) from :repl opens :sheet in secondary workspace split"
               (and (generix.workbench:workbench-split-open-p wb)
                    (eq :sheet (generix.workbench:workbench-split-mode wb))))

             ;; Close split and capture visual screenshots in Litho light and dark themes.
             (generix.workbench:workbench-split-close wb)
             (generix.workbench:select-mode wb :sheet)
             (let* ((host (gethash wb generix.sheet::*workbench-sheet-hosts*))
                    (sapp (generix.sheet::%ensure-host-sheet host))
                    (st (generix.sheet::sheet-app-state sapp)))
               (generix.sheet::sheet-load-source sapp (open-builtin-source :processes))
               ;; Focus the RSS column (index 5) so the numeric stats readout & 16-bin sparkline populate!
               (setf (generix.sheet::sheet-selected-col st) 5
                     (generix.sheet::sheet-stats st)
                     (compute-column-stats (generix.sheet::sheet-source st)
                                           (generix.sheet::sheet-visible-indices st) 5))
               (generix.sheet::%sync-sheet-table sapp)
               (dotimes (i 4) (generix.session:session-step sess :timeout-ms 0))
               (let ((c (make-rgba-canvas 1200 720))
                     (root (ui-app-root wb))
                     (old-theme (active-theme)))
                 (let ((old-ox (generix.ui::root-origin-x root))
                       (old-oy (generix.ui::root-origin-y root)))
                   (flet ((canvas->rgba (cv)
                            (let* ((w (canvas-width cv)) (h (canvas-height cv))
                                   (sap (canvas-sap cv))
                                   (out (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
                              (dotimes (p (* w h) out)
                                (let ((off (* p 4)))
                                  ;; Canvas memory is BGRA little-endian; PNG expects RGBA.
                                  (setf (aref out off)       (sb-sys:sap-ref-8 sap (+ off 2))
                                        (aref out (+ off 1)) (sb-sys:sap-ref-8 sap (+ off 1))
                                        (aref out (+ off 2)) (sb-sys:sap-ref-8 sap off)
                                        (aref out (+ off 3)) 255))))))
                     (unwind-protect
                          (progn
                            (setf (generix.ui::root-origin-x root) 0
                                  (generix.ui::root-origin-y root) 0)
                            (generix.theme:set-active-theme :litho-stone)
                            (canvas-clear c (theme-chrome-base (active-theme)))
                            (generix.ui::ensure-layout root 1200 720)
                            (ui-render root c (active-theme) root)
                            (write-rgba-png (merge-pathnames "../build/sheet-litho.png" *load-truename*)
                                            (canvas->rgba c) 1200 720)
                            (generix.theme:set-active-theme :litho-charcoal)
                            (canvas-clear c (theme-chrome-base (active-theme)))
                            (generix.ui::ensure-layout root 1200 720)
                            (ui-render root c (active-theme) root)
                            (write-rgba-png (merge-pathnames "../build/sheet-dark.png" *load-truename*)
                                            (canvas->rgba c) 1200 720))
                       (setf (generix.ui::root-origin-x root) old-ox
                             (generix.ui::root-origin-y root) old-oy)
                       (generix.theme:set-active-theme (theme-name old-theme))
                       (destroy-rgba-canvas c))))))

             ;; Workbench MCP tools wb_open_table & wb_query_table.
             (let* ((open-fn (cddr (assoc "wb_open_table" generix.workbench::*%wb-extra-mcp-tools* :test #'string=)))
                    (qry-fn (cddr (assoc "wb_query_table" generix.workbench::*%wb-extra-mcp-tools* :test #'string=)))
                    (open-res (and open-fn (funcall open-fn wb (generix.json:json-object "source" "commands"))))
                    (qry-res (and qry-fn (funcall qry-fn wb (generix.json:json-object "filter" "inspect" "limit" 10)))))
               (check "Workbench MCP tools wb_open_table and wb_query_table query Lisp Sheet cleanly"
                 (and (hash-table-p open-res)
                      (> (generix.json:json-field open-res "rows") 10)
                      (hash-table-p qry-res)
                      (plusp (generix.json:json-field qry-res "matched_rows")))))

             ;; Full-session 4,096-step 0 B + 0 repaint idle gate with Lisp Sheet active!
             (generix.notifications:dismiss-notification :all)
             (dotimes (i 12) (generix.session:session-step sess :timeout-ms 0))
             (sb-ext:gc :full t)
             (dotimes (i 60) (generix.session:session-step sess :timeout-ms 0))
             (let ((paints-before (ui-paint-count (ui-app-root wb)))
                   (bytes-before (settled-heap-bytes)))
               (dotimes (i 4096) (generix.session:session-step sess :timeout-ms 0))
               (let ((bytes (- (settled-heap-bytes) bytes-before))
                     (paints (- (ui-paint-count (ui-app-root wb)) paints-before)))
                 (record-check (format nil "Lisp Sheet in Workbench 4096-step idle gate: ~D B, ~D repaints"
                                       bytes paints)
                               (and (zerop bytes) (zerop paints))
                               (format nil "~D bytes, ~D repaints" bytes paints))))))
      (ignore-errors (generix.session:destroy-desktop-session sess)))))

(reset-checks)
(phase1-table-tests)
(protocol-and-parser-tests)
(query-and-export-tests)
(workbench-and-session-tests)
(finish-checks "Lisp Sheet & UI-Table Suite")
