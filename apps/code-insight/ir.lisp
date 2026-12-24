;;;; View-agnostic Code Insight Truth IR, coupling/drift analyzer, and
;;;; deterministic squarified treemap layout engine.

(in-package #:generix.code-insight)

;;; ---------------------------------------------------------------------------
;;; 1. Normalized Code Graph IR
;;; ---------------------------------------------------------------------------

(defstruct insight-symbol
  "A top-level definition or symbol extracted from a module."
  (kind :defun :type keyword)
  (name "" :type string)
  (line 1 :type fixnum))

(defstruct insight-commit
  "A recent git commit touching one or more modules."
  (hash "" :type string)
  (subject "" :type string)
  (age "" :type string)
  (files nil :type list))

(defstruct insight-module
  "Normalized architectural unit (source file / module) in an INSIGHT-GRAPH."
  (id "" :type string)
  (name "" :type string)
  (stem "" :type string)
  (ext "" :type string)
  (subsystem "root" :type string)
  (subsystem-name "Root" :type string)
  (role :app :type keyword)          ; :core :app :studio :hal :test
  (package-name "" :type string)
  (loc 0 :type fixnum)
  (bytes 0 :type fixnum)
  (form-count 0 :type fixnum)
  (class-count 0 :type fixnum)
  (method-count 0 :type fixnum)
  (symbols nil :type list)
  (doc "" :type string)
  (commits-7d 0 :type fixnum)
  (commits-30d 0 :type fixnum)
  (recent-commits nil :type list)
  (live-state :disk :type keyword)   ; :loaded :redefined :tier2 :disk
  (live-details "" :type string)
  (handbook-topic "" :type string)
  (fan-in 0 :type fixnum)
  (fan-out 0 :type fixnum)
  (cycle-p nil :type boolean)
  (boundary-warn "" :type string)
  ;; Deterministic layout coordinates in world space [0..world-size]
  (wx 0.0f0 :type single-float)
  (wy 0.0f0 :type single-float)
  (ww 1.0f0 :type single-float)
  (wh 1.0f0 :type single-float)
  (stories 1.0f0 :type single-float)
  ;; Pre-cached strings for 0 B steady-state rendering
  (cached-short-label "" :type string)
  (cached-row-loc "" :type string))

(defstruct insight-subsystem
  "Aggregated subsystem (directory / architectural layer) containing modules."
  (id "" :type string)
  (name "" :type string)
  (role :app :type keyword)
  (loc 0 :type fixnum)
  (file-count 0 :type fixnum)
  (commits-7d 0 :type fixnum)
  (loaded-count 0 :type fixnum)
  (redefined-count 0 :type fixnum)
  (wx 0.0f0 :type single-float)
  (wy 0.0f0 :type single-float)
  (ww 1.0f0 :type single-float)
  (wh 1.0f0 :type single-float)
  (cached-upper-name "" :type string))

(defstruct insight-edge
  "Directed dependency or call edge between two module IDs."
  (source "" :type string)
  (target "" :type string)
  (kind :pkg-ref :type keyword)      ; :asd :pkg-ref :import :include :xref
  (weight 1 :type fixnum)
  (cycle-p nil :type boolean)
  (warning "" :type string))

(defstruct insight-graph
  "Complete view-agnostic architectural snapshot for a repository."
  (repo-id "generix" :type string)
  (repo-root "" :type string)
  (provider-id :local-git :type keyword)
  (branch "main" :type string)
  (head-sha "" :type string)
  (subsystems nil :type list)
  (modules nil :type list)
  (edges nil :type list)
  (recent-commits nil :type list)
  (module-table (make-hash-table :test #'equal))
  (subsystem-table (make-hash-table :test #'equal))
  (incoming-table (make-hash-table :test #'equal))
  (outgoing-table (make-hash-table :test #'equal))
  (world-size 132.0f0 :type single-float)
  (built-at 0 :type integer))

(defun find-insight-module (graph id)
  "Look up an INSIGHT-MODULE by relative path ID inside GRAPH."
  (when (and graph id)
    (gethash id (insight-graph-module-table graph))))

(defun find-insight-subsystem (graph id)
  "Look up an INSIGHT-SUBSYSTEM by subsystem ID inside GRAPH."
  (when (and graph id)
    (gethash id (insight-graph-subsystem-table graph))))

(defun module-incoming-edges (graph id)
  "Return the list of incoming INSIGHT-EDGEs targeting module ID in GRAPH."
  (when (and graph id)
    (gethash id (insight-graph-incoming-table graph))))

(defun module-outgoing-edges (graph id)
  "Return the list of outgoing INSIGHT-EDGEs leaving module ID in GRAPH."
  (when (and graph id)
    (gethash id (insight-graph-outgoing-table graph))))

;;; ---------------------------------------------------------------------------
;;; 2. Coupling, Cycle & Boundary Drift Analyzer
;;; ---------------------------------------------------------------------------

(defun analyze-graph-metrics (graph)
  "Populate lookup tables, fan-in/fan-out counts, cycle flags, boundary warnings,
and subsystem aggregates on GRAPH. Returns GRAPH."
  (let ((mtab (insight-graph-module-table graph))
        (stab (insight-graph-subsystem-table graph))
        (intab (insight-graph-incoming-table graph))
        (outtab (insight-graph-outgoing-table graph))
        (edge-pairs (make-hash-table :test #'equal)))
    (clrhash mtab)
    (clrhash stab)
    (clrhash intab)
    (clrhash outtab)
    (dolist (m (insight-graph-modules graph))
      (setf (gethash (insight-module-id m) mtab) m
            (insight-module-fan-in m) 0
            (insight-module-fan-out m) 0
            (insight-module-cycle-p m) nil
            (insight-module-boundary-warn m) ""
            (insight-module-cached-short-label m)
            (if (> (length (insight-module-stem m)) 18)
                (subseq (insight-module-stem m) 0 18)
                (insight-module-stem m))
            (insight-module-cached-row-loc m)
            (format nil "~D" (insight-module-loc m))))
    ;; Index directed edge pairs
    (let ((valid-edges nil))
      (dolist (e (insight-graph-edges graph))
        (let ((s (insight-edge-source e))
              (tt (insight-edge-target e)))
          (when (and (not (string= s tt))
                     (gethash s mtab)
                     (gethash tt mtab))
            (setf (gethash (cons s tt) edge-pairs) t)
            (push e valid-edges))))
      (setf (insight-graph-edges graph) (nreverse valid-edges)))
    ;; Compute cycles, architectural boundary rules, and fan-in / fan-out
    (dolist (e (insight-graph-edges graph))
      (let* ((s (insight-edge-source e))
             (tt (insight-edge-target e))
             (sm (gethash s mtab))
             (tm (gethash tt mtab)))
        (push e (gethash s outtab))
        (push e (gethash tt intab))
        (incf (insight-module-fan-out sm))
        (incf (insight-module-fan-in tm))
        ;; Mutual cycle check
        (when (gethash (cons tt s) edge-pairs)
          (setf (insight-edge-cycle-p e) t
                (insight-module-cycle-p sm) t
                (insight-module-cycle-p tm) t))
        ;; Architectural layering guardrails
        (cond
          ((and (eq (insight-module-role sm) :core)
                (string= (insight-module-subsystem sm) "core-kernel")
                (uiop:string-prefix-p "apps/" (insight-module-id tm)))
           (setf (insight-edge-warning e) "core->app"
                 (insight-module-boundary-warn sm) "core->app"))
          ((and (eq (insight-module-role sm) :hal)
                (string-equal (insight-module-ext sm) ".c")
                (string-equal (insight-module-ext tm) ".lisp"))
           (setf (insight-edge-warning e) "hal->lisp"
                 (insight-module-boundary-warn sm) "hal->lisp")))))
    ;; Aggregate subsystems
    (dolist (m (insight-graph-modules graph))
      (let* ((sid (insight-module-subsystem m))
             (sub (or (gethash sid stab)
                      (setf (gethash sid stab)
                            (make-insight-subsystem
                             :id sid
                             :name (insight-module-subsystem-name m)
                             :role (insight-module-role m)
                             :cached-upper-name (string-upcase (insight-module-subsystem-name m)))))))
        (incf (insight-subsystem-loc sub) (insight-module-loc m))
        (incf (insight-subsystem-file-count sub))
        (incf (insight-subsystem-commits-7d sub) (insight-module-commits-7d m))
        (case (insight-module-live-state m)
          (:loaded (incf (insight-subsystem-loaded-count sub)))
          (:redefined (incf (insight-subsystem-redefined-count sub))))))
    (let ((subs nil))
      (maphash (lambda (k v) (declare (ignore k)) (push v subs)) stab)
      (setf (insight-graph-subsystems graph)
            (sort subs #'> :key #'insight-subsystem-loc)))
    graph))

;;; ---------------------------------------------------------------------------
;;; 3. Deterministic Squarified Treemap Layout (Spacious Corridors)
;;; ---------------------------------------------------------------------------

(defun %squarify-rects (weighted-items x y w h)
  "Partition rectangle (X Y W H) deterministically across WEIGHTED-ITEMS ((item . weight)).
Returns list of (item rx ry rw rh)."
  (when (or (null weighted-items) (<= w 0.0f0) (<= h 0.0f0))
    (return-from %squarify-rects nil))
  (let* ((sorted (sort (copy-list weighted-items) #'> :key #'cdr))
         (rem sorted)
         (rem-total (max 1.0f0 (reduce #'+ sorted :key #'cdr :initial-value 0.0f0)))
         (rx (float x 1.0f0))
         (ry (float y 1.0f0))
         (rw (float w 1.0f0))
         (rh (float h 1.0f0))
         (out nil))
    (loop while rem do
      (let* ((horiz (>= rw rh))
             (side (max 0.001f0 (if horiz rh rw)))
             (row nil)
             (row-sum 0.0f0)
             (best-worst most-positive-single-float)
             (count 0))
        (loop for cell on rem
              for i from 0
              for item-w = (float (cdar cell) 1.0f0)
              for test-sum = (+ row-sum item-w)
              for strip-len = (/ (* (/ test-sum rem-total) (* rw rh)) side)
              do (let ((worst 0.0f0))
                   (loop for j from 0 to i
                         for sub-w = (float (cdr (nth j rem)) 1.0f0)
                         for area = (* (/ sub-w rem-total) (* rw rh))
                         for len = (/ area (max 0.0001f0 strip-len))
                         for ar = (max (/ strip-len (max 0.0001f0 len))
                                       (/ len (max 0.0001f0 strip-len)))
                         when (> ar worst) do (setf worst ar))
                   (if (or (<= worst best-worst) (zerop count))
                       (progn
                         (setf best-worst worst
                               row-sum test-sum)
                         (push (car cell) row)
                         (incf count))
                       (return))))
        (setf row (nreverse row))
        (let* ((frac (/ row-sum (max 0.0001f0 rem-total)))
               (thick (* (if horiz rw rh) frac))
               (offset 0.0f0))
          (dolist (pair row)
            (let ((span (* (/ (float (cdr pair) 1.0f0) (max 0.0001f0 row-sum)) side)))
              (if horiz
                  (push (list (car pair) rx (+ ry offset) thick span) out)
                  (push (list (car pair) (+ rx offset) ry span thick) out))
              (incf offset span)))
          (if horiz
              (progn (incf rx thick) (decf rw thick))
              (progn (incf ry thick) (decf rh thick))))
        (setf rem (nthcdr count rem))
        (decf rem-total row-sum)))
    (nreverse out)))

(defun compute-architecture-layout (graph &key (show-tests-p t))
  "Compute deterministic spacious squarified treemap coordinates for all subsystems
and visible modules in GRAPH. Modifies layout fields in place and returns GRAPH."
  (when (null graph) (return-from compute-architecture-layout nil))
  (let* ((world (insight-graph-world-size graph))
         (by-sub (make-hash-table :test #'equal))
         (visible-subs nil))
    (dolist (m (insight-graph-modules graph))
      (if (or show-tests-p (not (eq (insight-module-role m) :test)))
          (push m (gethash (insight-module-subsystem m) by-sub))
          ;; Hide off-map by setting ww/wh to 0
          (setf (insight-module-ww m) 0.0f0
                (insight-module-wh m) 0.0f0)))
    (dolist (s (insight-graph-subsystems graph))
      (let ((mods (gethash (insight-subsystem-id s) by-sub)))
        (if mods
            (let ((w (max 2600.0f0
                          (loop for m in mods
                                sum (expt (float (max 140 (insight-module-loc m)) 1.0f0) 0.78f0)))))
              (push (cons s w) visible-subs))
            (setf (insight-subsystem-ww s) 0.0f0
                  (insight-subsystem-wh s) 0.0f0))))
    ;; Lay out subsystems with generous inter-subsystem corridors
    (dolist (entry (%squarify-rects visible-subs 0.0f0 0.0f0 world world))
      (destructuring-bind (sub rx ry rw rh) entry
        (let* ((pad (min 3.4f0 (* rw 0.11f0) (* rh 0.11f0)))
               (dx (+ rx pad))
               (dy (+ ry pad))
               (dw (max 4.0f0 (- rw (* 2.0f0 pad))))
               (dh (max 4.0f0 (- rh (* 2.0f0 pad))))
               (inner-pad (min 1.45f0 (* dw 0.08f0) (* dh 0.08f0)))
               (mods (gethash (insight-subsystem-id sub) by-sub))
               (weighted-mods
                 (loop for m in mods
                       collect (cons m
                                     (max 36.0f0
                                          (+ (* (expt (float (+ (insight-module-form-count m) 14) 1.0f0) 0.74f0) 3.8f0)
                                             (sqrt (float (max 90 (insight-module-loc m)) 1.0f0))))))))
          (setf (insight-subsystem-wx sub) dx
                (insight-subsystem-wy sub) dy
                (insight-subsystem-ww sub) dw
                (insight-subsystem-wh sub) dh)
          ;; Lay out modules inside subsystem pad with crisp spacing
          (dolist (me (%squarify-rects weighted-mods
                                       (+ dx inner-pad) (+ dy inner-pad)
                                       (max 1.5f0 (- dw (* 2.0f0 inner-pad)))
                                       (max 1.5f0 (- dh (* 2.0f0 inner-pad)))))
            (destructuring-bind (m bx by bw bh) me
              (let* ((margin (min 0.88f0 (* bw 0.22f0) (* bh 0.22f0)))
                     (mx (+ bx margin))
                     (my (+ by margin))
                     (mw (max 0.85f0 (- bw (* 2.0f0 margin))))
                     (mh (max 0.85f0 (- bh (* 2.0f0 margin))))
                     (stories (max 1.2f0
                                   (min 30.0f0
                                        (expt (/ (float (max 45 (insight-module-loc m)) 1.0f0) 48.0f0) 0.70f0)))))
                (setf (insight-module-wx m) mx
                      (insight-module-wy m) my
                      (insight-module-ww m) mw
                      (insight-module-wh m) mh
                      (insight-module-stories m) stories)))))))
    graph))

;;; ---------------------------------------------------------------------------
;;; 4. Diff Blast-Radius Slice Helper
;;; ---------------------------------------------------------------------------

(defun diff-slice-module-set (graph slice)
  "Return a hash-table of module IDs touched by SLICE (:all -> NIL, :recent-5,
:recent-12, or a commit hash string)."
  (when (or (null graph) (null slice) (eq slice :all))
    (return-from diff-slice-module-set nil))
  (let ((set (make-hash-table :test #'equal))
        (commits (insight-graph-recent-commits graph)))
    (cond
      ((eq slice :recent-5)
       (loop for c in commits repeat 5 do
         (dolist (f (insight-commit-files c)) (setf (gethash f set) t))))
      ((eq slice :recent-12)
       (loop for c in commits repeat 12 do
         (dolist (f (insight-commit-files c)) (setf (gethash f set) t))))
      ((stringp slice)
       (let ((found (find slice commits :key #'insight-commit-hash :test #'string=)))
         (when found
           (dolist (f (insight-commit-files found)) (setf (gethash f set) t))))))
    set))

;;; ---------------------------------------------------------------------------
;;; 5. v0.2 Additions (New Structs Only -- Zero Mutations to v0.1 Struct Layouts!)
;;; ---------------------------------------------------------------------------

(defstruct insight-subsystem-edge
  "Aggregated directed dependency edge between two subsystem IDs."
  (source "" :type string)
  (target "" :type string)
  (weight 1 :type fixnum)
  (cycle-p nil :type boolean)
  (warning "" :type string))

(defstruct insight-repo-card
  "Lightweight summary card for a local repository in the ~/Repos workspace zoom level."
  (id "" :type string)
  (name "" :type string)
  (path "" :type string)
  (branch "main" :type string)
  (commits-7d 0 :type fixnum)
  (file-count 0 :type fixnum)
  (primary-lang "Lisp" :type string)
  (role :app :type keyword)
  (wx 0.0f0 :type single-float)
  (wy 0.0f0 :type single-float)
  (ww 10.0f0 :type single-float)
  (wh 10.0f0 :type single-float)
  (cached-meta "" :type string)
  (cached-branch "" :type string))

(defstruct insight-workspace
  "Multi-repository constellation snapshot for the top-level ~/Repos semantic zoom level."
  (root-label "~/Repos" :type string)
  (repos nil :type list)
  (world-w 1040.0f0 :type single-float)
  (world-h 620.0f0 :type single-float)
  (built-at 0 :type integer))

(defparameter *%subsystem-blurbs*
  '(("ui-editor"     . "Retained Motif toolkit, Evil+SLIME editor & syntax engine.")
    ("side2"         . "Multi-host AI terminal bridge, Mission Control & chat desk.")
    ("c-hal"         . "Thin C11 Wayland/wlroots, DRM/KMS, EGL, font & PTY shims.")
    ("session-shell" . "Compositor loop, windows, Front Panel, Meta-Run & plugins.")
    ("workbench"     . "Super-Workbench shell: Code, REPL, Notes, Docs, Insight & MCP.")
    ("code-insight"  . "2D Blueprint, 4-level semantic zoom & live SBCL explorer.")
    ("visual-prog"   . "Conductor node-graph boards & Afterimage GLisp studio.")
    ("rendering"     . "Canvas rasterizer, Motif/Lithograph themes & GPU-UI.")
    ("core-kernel"   . "Foundational packages, protocols, World/Sandbox & Tier-1.")
    ("chroma-gbc"    . "CHROMA GBC macro-assembler/GOAL & SameBoy debugger studio.")
    ("dev-ai-apps"   . "Epoch updater, Handbook, Git, Microbench & Agent Bus.")
    ("system-apps"   . "File Browser, Process Inspector, Calendar, Service Mgr.")
    ("creative-apps" . "LispAmp, Smallweb/Folio HN reader, Garden & Image Studios.")
    ("tests"         . "Headless verification suites & 0 B idle allocation gates.")))

(defun subsystem-blurb (subsystem)
  "Return a concise deterministic 1-line architectural description for SUBSYSTEM."
  (if (null subsystem)
      ""
      (or (cdr (assoc (insight-subsystem-id subsystem) *%subsystem-blurbs* :test #'string=))
          (format nil "~D modules | ~,1Fk LOC | ~D commits/7d."
                  (insight-subsystem-file-count subsystem)
                  (/ (float (insight-subsystem-loc subsystem) 1.0f0) 1000.0f0)
                  (insight-subsystem-commits-7d subsystem)))))

(defun compute-subsystem-edges (graph)
  "Roll up module edges in GRAPH into a list of weighted INSIGHT-SUBSYSTEM-EDGEs."
  (when (null graph) (return-from compute-subsystem-edges nil))
  (let ((table (make-hash-table :test #'equal))
        (edges nil))
    (dolist (e (insight-graph-edges graph))
      (let ((sm (find-insight-module graph (insight-edge-source e)))
            (tm (find-insight-module graph (insight-edge-target e))))
        (when (and sm tm
                   (plusp (insight-module-ww sm))
                   (plusp (insight-module-ww tm))
                   (not (string= (insight-module-subsystem sm)
                                 (insight-module-subsystem tm))))
          (let* ((sa (insight-module-subsystem sm))
                 (sb (insight-module-subsystem tm))
                 (key (cons sa sb))
                 (se (or (gethash key table)
                         (setf (gethash key table)
                               (make-insight-subsystem-edge :source sa :target sb :weight 0)))))
            (incf (insight-subsystem-edge-weight se))
            (when (insight-edge-cycle-p e)
              (setf (insight-subsystem-edge-cycle-p se) t))
            (when (and (plusp (length (insight-edge-warning e)))
                       (zerop (length (insight-subsystem-edge-warning se))))
              (setf (insight-subsystem-edge-warning se) (insight-edge-warning e)))))))
    (maphash (lambda (k v)
               (when (gethash (cons (cdr k) (car k)) table)
                 (setf (insight-subsystem-edge-cycle-p v) t))
               (push v edges))
             table)
    (sort edges #'> :key #'insight-subsystem-edge-weight)))

(defun compute-workspace-layout (workspace)
  "Compute deterministic spacious 2D squarified treemap coordinates for all repo cards in WORKSPACE."
  (when (null workspace) (return-from compute-workspace-layout nil))
  (let* ((repos (insight-workspace-repos workspace))
         (ww (insight-workspace-world-w workspace))
         (wh (insight-workspace-world-h workspace))
         (weighted (loop for r in repos
                         collect (cons r (max 18.0f0
                                              (+ (float (max 8 (insight-repo-card-file-count r)) 1.0f0)
                                                 (* 6.0f0 (float (insight-repo-card-commits-7d r) 1.0f0))))))))
    (dolist (entry (%squarify-rects weighted 14.0f0 14.0f0 (- ww 28.0f0) (- wh 28.0f0)))
      (destructuring-bind (card rx ry rw rh) entry
        (let ((gap 9.0f0))
          (setf (insight-repo-card-wx card) (+ rx gap)
                (insight-repo-card-wy card) (+ ry gap)
                (insight-repo-card-ww card) (max 40.0f0 (- rw (* 2.0f0 gap)))
                (insight-repo-card-wh card) (max 34.0f0 (- rh (* 2.0f0 gap)))
                (insight-repo-card-cached-meta card)
                (format nil "~A | ~D files | ~Dc/7d"
                        (insight-repo-card-primary-lang card)
                        (insight-repo-card-file-count card)
                        (insight-repo-card-commits-7d card))
                (insight-repo-card-cached-branch card)
                (format nil "branch: ~A" (insight-repo-card-branch card))))))
    workspace))
