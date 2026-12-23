;;;; Conductor C5 reusable module tests: model equivalence, JSON v5 & library,
;;;; multi-select, breadcrumb editing, atomic Step, read-only trace drill-down,
;;;; live playback, and 0 B steady-state allocation across all themes.
(in-package #:generix.conductor)

(defun grouped-color-duet ()
  (group-selection (color-duet) '(3 4 5 6) :name "Swatch motion"))

(defun compare-corona-inputs (flat-parts grouped-parts sample)
  (let* ((flat-run (dry-run flat-parts sample))
         (grp-run (dry-run grouped-parts sample))
         (flat-rec (record-for flat-run 7))
         (grp-rec (record-for grp-run 7)))
    (cond ((and (null flat-rec) (null grp-rec)) t)
          ((or (null flat-rec) (null grp-rec)) nil)
          (t (let ((fi (reading-inputs flat-rec)) (gi (reading-inputs grp-rec)))
               (and (= (length fi) (length gi))
                    (loop for (fk . fr) in fi for (gk . gr) in gi
                          always (and (string= fk gk)
                                      (= (reading-ms fr) (reading-ms gr))
                                      (eql (reading-hold-ms fr) (reading-hold-ms gr))
                                      (< (abs (- (reading-value fr) (reading-value gr))) 1e-6)))))))))

(defun test-module-graph ()
  (let ((flat (color-duet)))
    (multiple-value-bind (grouped mod-id) (grouped-color-duet)
      (let ((mod (by-id grouped mod-id)))
        (check "Grouping Color Duet collapses 4 middle cards into one Swatch motion module"
          (and (= 4 (length grouped)) (= 7 (expanded-part-count grouped))
               (module-node-p mod) (string= "Swatch motion" (title mod))
               (= 1 (length (module-inputs mod))) (= 2 (length (module-outputs mod)))
               (equal '("Color") (mapcar #'mport-label (module-inputs mod)))
               (equal '("Hue" "Glow") (mapcar #'mport-label (module-outputs mod)))
               (equal (make-wire mod-id "hue") (input-from grouped 7 "HUE"))
               (equal (make-wire mod-id "glow") (input-from grouped 7 "GLOW"))))
        (check "Grouped Color Duet matches flat Color Duet on Turquoise, Gray, and File"
          (and (compare-corona-inputs flat grouped #x25cabaff)
               (compare-corona-inputs flat grouped #x888888ff)
               (compare-corona-inputs flat grouped :other)))
        (check "Gray leaves Hue untouched inside Swatch motion while moving Glow over 500 ms"
          (let* ((run (dry-run grouped #x888888ff))
                 (mrec (record-for run mod-id))
                 (sub (reading-subrun mrec))
                 (corona (record-for run 7)))
            (and mrec sub
                 (null (cdr (assoc "hue" (reading-outputs mrec) :test #'string=)))
                 (cdr (assoc "glow" (reading-outputs mrec) :test #'string=))
                 (= 500 (reading-ms (cdr (assoc "glow" (reading-outputs mrec) :test #'string=))))
                 (equal '("GLOW") (mapcar #'car (reading-inputs corona)))
                 (some (lambda (r) (and (eq :hue (part-op (reading-node r))) (filtered-p r)))
                       (run-records sub)))))
        (check "Two independent copies of Swatch motion can diverge without affecting each other"
          (let* ((copy (copy-graph grouped))
                 (clone-data (clone-subpatch (part-param (by-id copy mod-id))))
                 (second-id 9)
                 (glide (find-if (lambda (p) (and (eq :glide (part-op p)) (= 3000 (part-param p))))
                                 (subpatch-parts clone-data))))
            (setf (part-param glide) 1000)
            (let* ((two (append copy (list (part second-id :module 356 260 nil clone-data)
                                           (part 10 :afterimage 718 260 (make-wire second-id "hue")))))
                   (run (dry-run two #x25cabaff))
                   (first-hue (cdr (assoc "HUE" (reading-inputs (record-for run 7)) :test #'string=)))
                   (second-hue (record-for run 10)))
              (and (= 3000 (reading-ms first-hue)) (= 1000 (reading-ms second-hue))
                   (< (abs (- (reading-value first-hue) (reading-value second-hue))) 1e-6)))))
        (check "Ungrouping Swatch motion restores equivalent flat behavior"
          (multiple-value-bind (restored ids) (ungroup-module grouped mod-id)
            (and (= 4 (length ids)) (= 7 (length restored))
                 (not (by-op restored :module))
                 (compare-corona-inputs flat restored #x25cabaff)
                 (compare-corona-inputs flat restored #x888888ff)
                 (compare-corona-inputs flat restored :other))))
        (check "Apply preserves outer cables across socket rename and reorder, and blocks removing wired ports"
          (let* ((data (clone-subpatch (part-param mod)))
                 (ins (subpatch-inputs data))
                 (outs (subpatch-outputs data))
                 (interior (subpatch-parts data))
                 (glow-port (find "glow" outs :key #'mport-key :test #'string=))
                 (glow-card (find-if (lambda (p) (and (eq :module-out (part-op p))
                                                      (string= "glow" (part-param p))))
                                     interior)))
            ;; Rename Glow -> Brightness and move it above Hue vertically
            (setf (mport-label glow-port) "Brightness"
                  (part-y glow-card) -100)
            (let* ((updated (apply-subpatch-edit grouped mod-id "Swatch motion" ins outs interior))
                   (umod (by-id updated mod-id)))
              (and (equal '("Brightness" "Hue") (mapcar #'mport-label (module-outputs umod)))
                   (equal (make-wire mod-id "hue") (input-from updated 7 "HUE"))
                   (equal (make-wire mod-id "glow") (input-from updated 7 "GLOW"))
                   (compare-corona-inputs flat updated #x25cabaff)
                   (compare-corona-inputs flat updated #x888888ff)
                   ;; Removing wired output fails cleanly
                   (rejects (apply-subpatch-edit
                             grouped mod-id "Swatch motion" ins
                             (remove "hue" outs :key #'mport-key :test #'string=)
                             (remove-if (lambda (p) (and (eq :module-out (part-op p))
                                                         (string= "hue" (part-param p))))
                                        interior)))))))
        (check "Grouping rejects sources, actions, instruments, nested modules, and non-convex cycles"
          (and (rejects (group-selection flat '(1 2)))
               (rejects (group-selection flat '(5 7)))
               (rejects (group-selection grouped (list mod-id)))
               ;; Selecting Hue (3) and Corona's neighbor without the middle node creates a cycle
               (let ((chain (list (part 1 :pin 0 0) (part 2 :swatch 100 0 1)
                                  (part 3 :hue 200 0 2) (part 4 :invert 300 0 3)
                                  (part 5 :glide 400 0 4 500) (part 6 :afterimage 500 0 5))))
                 (rejects (group-selection chain '(3 5))))))
        (check "Wire validation rejects missing module port keys, bogus ports, and expanded-limit bypass"
          (let ((bad-bare (copy-graph grouped))
                (bad-extra (copy-graph flat))
                (overflow (copy-graph grouped)))
            (setf (knob-from (knob-by-key (by-id bad-bare 7) "HUE")) mod-id)
            (setf (part-from (by-id bad-extra 3)) (make-wire 2 "bogus"))
            ;; Adding 7 more copies of 4-card Swatch motion => 3 + 8*4 = 35 > 32 expanded limit
            (loop for id from 20 below 27 do
              (push (part id :module 0 0 nil (clone-subpatch (part-param mod))) overflow))
            (and (rejects (graph-order bad-bare))
                 (rejects (graph-order bad-extra))
                 (rejects (graph-order overflow)))))
        (check "Image ready? inside a module still requires a Folder source on the outer board"
          (let* ((pf (photo-finish)))
            (multiple-value-bind (gpf _id) (group-selection pf '(2) :name "Photo gate")
              (declare (ignore _id))
              (let ((wrong (copy-graph gpf)))
                (setf (part-op (by-id wrong 1)) :window)
                (and (graph-order gpf :complete t)
                     (rejects (graph-order wrong :complete t)))))))))))

(defun test-module-documents ()
  (multiple-value-bind (grouped mod-id) (grouped-color-duet)
    (let* ((text (patch-text grouped))
           (parsed (parse-patch text))
           (mod (by-id grouped mod-id)))
      (check "Grouped boards serialize as v5 and round-trip identically while v1-v4 stay unchanged"
        (and (eql 5 (gethash "version" (json:parse-json text)))
             (eql 1 (gethash "version" (json:parse-json (patch-text (play-a-color)))))
             (eql 2 (gethash "version" (json:parse-json (patch-text (color-duet)))))
             (same-graph-p grouped parsed)
             (compare-corona-inputs (color-duet) parsed #x25cabaff)
             (compare-corona-inputs (color-duet) parsed #x888888ff)))
      (check "Version 4 rejects module cards and object wire references; malformed v5 fails cleanly"
        (let ((v4 (copy-seq text)))
          (setf (char v4 (+ (search "\"version\":5" text) 10)) #\4)
          (and (rejects (parse-patch v4))
               (rejects (parse-patch "{\"version\":5,\"nodes\":[{\"id\":1,\"op\":\"module-in\",\"x\":0,\"y\":0,\"from\":null,\"param\":\"x\"}]}"))
               (rejects (parse-module-text "{\"version\":1,\"module\":{\"name\":\"../bad\",\"inputs\":[],\"outputs\":[],\"nodes\":[]}}"))
               (rejects (module-path "../escape")))))
      (check "Saved module library stores independent copies that survive deleting the source board"
        (write-patch "Temp Source" grouped)
        (write-module "Swatch motion" (part-param mod))
        (delete-file (document-path "Temp Source"))
        (let* ((loaded (read-module "Swatch motion"))
               (second-board (list (part 1 :pin 0 0) (part 2 :swatch 180 0 1)
                                   (part 3 :module 360 0 nil loaded)
                                   (part 4 :afterimage 560 0 (make-wire 3 "hue")))))
          (setf (mport-from (first (module-inputs (by-id second-board 3)))) 2)
          (let* ((run (dry-run second-board #x25cabaff))
                 (res (record-for run 4))
                 (ok (and (member "Swatch motion" (module-names) :test #'string=)
                          (null (mport-from (first (subpatch-inputs (read-module "Swatch motion")))))
                          (= 3000 (reading-ms res))
                          (= 174 (round (* 360 (reading-value res)))))))
            (delete-file (module-path "Swatch motion"))
            ok))))))

(defun shift-click-node (s win app id)
  (let* ((b (board app)) (node (by-id (active-parts app) id)))
    (point-at s win b (+ (left-x b node) (floor (px b (node-width node)) 2))
              (+ (top-y b node) (floor (px b (node-height node)) 2)))
    (generix.hal:hal-inject-pointer-button (session:session-backend s) 272 1 1)
    (pump s)
    (generix.hal:hal-inject-pointer-button (session:session-backend s) 272 0 1)
    (pump s)))

(defun test-module-board (s win app)
  (open-document app "Color Duet" (color-duet))
  (pump s)
  (let ((b (board app)) (flat (copy-graph (parts app))))
    ;; Multi-select cards 3, 4, 5, 6 with click + Shift-clicks
    (select-node app (by-id (parts app) 3))
    (pump s)
    (dolist (id '(4 5 6)) (shift-click-node s win app id))
    (check "Shift-click multi-selects four transforms and reveals the Group button"
      (and (= 4 (length (selected-ids app)))
           (every (lambda (id) (member id (selected-ids app))) '(3 4 5 6))
           (ui-visible-p (widget app :module-tools))
           (ui-enabled-p (widget app :group))))
    (click s win :group)
    (let ((mod-id (selected app)))
      (check "Group collapses the selection into one module with preserved external wires"
        (and (module-node-p (by-id (parts app) mod-id))
             (= 4 (length (parts app)))
             (equal (make-wire mod-id "hue") (input-from (parts app) 7 "HUE"))
             (equal (make-wire mod-id "glow") (input-from (parts app) 7 "GLOW"))))
      (click s win :undo)
      (check "One Undo restores the flat Color Duet board and layout"
        (same-graph-p flat (parts app)))
      (click s win :redo)
      (check "Redo restores the grouped module"
        (and (= 4 (length (parts app))) (module-node-p (by-id (parts app) mod-id))))
      ;; Enter breadcrumb edit mode, rename module and socket, test Cancel and Apply
      (click s win :edit-module)
      (check "Edit inside opens the in-window breadcrumb draft with boundary sockets"
        (and (editing-module-p app)
             (ui-visible-p (widget app :module-bar))
             (= 7 (length (active-parts app)))
             (= 1 (count :module-in (active-parts app) :key #'part-op))
             (= 2 (count :module-out (active-parts app) :key #'part-op))))
      (setf (ui-value (widget app :module-name)) "Discarded Name")
      (click s win :cancel-module)
      (check "Cancel discards private interior edits and restores the parent board"
        (and (not (module-view app)) (string= "Module 1" (title (by-id (parts app) mod-id)))))
      (click s win :edit-module)
      (setf (ui-value (widget app :module-name)) "Swatch motion")
      ;; Select the Glow :module-out boundary card and rename its label
      (let ((glow-out (find-if (lambda (n) (and (eq :module-out (part-op n))
                                                (string= "glow" (part-param n))))
                               (active-parts app))))
        (select-node app glow-out)
        (pump s)
        (check "Selecting a boundary socket reveals the Socket label/type bar"
          (and (ui-visible-p (widget app :port-tools))
               (string= "Glow" (ui-value (widget app :port-label)))))
        (edit-port-label app (widget app :port-label) "Brightness")
        ;; Try deleting the wired Hue output and clicking Apply -> must refuse!
        (let ((hue-out (find-if (lambda (n) (and (eq :module-out (part-op n))
                                                 (string= "hue" (part-param n))))
                                (active-parts app))))
          (select-node app hue-out)
          (remove-selected app)
          (click s win :apply-module)
          (check "Apply refuses to sever a connected outer output cable"
            (and (editing-module-p app)
                 (search "Unplug" (ui-label-text (widget app :message)))))
          (click s win :undo) ; local interior undo restores Hue output!
          (check "Interior Undo restores the deleted socket without touching the parent board"
            (and (editing-module-p app) (= 2 (length (module-scope-outputs (module-view app))))))))
      (click s win :apply-module)
      (check "Apply commits rename + socket label as one undoable parent edit while keeping cables"
        (let ((mod (by-id (parts app) mod-id)))
          (and (not (module-view app))
               (string= "Swatch motion" (title mod))
               (string= "Brightness" (mport-label (module-output-by-key mod "glow")))
               (equal (make-wire mod-id "hue") (input-from (parts app) 7 "HUE"))
               (equal (make-wire mod-id "glow") (input-from (parts app) 7 "GLOW")))))
      ;; Save to module library and verify reuse via + Module
      (click s win :save-module)
      (check "Save module writes Swatch motion into the local module library"
        (member "Swatch motion" (module-names) :test #'string=))
      ;; Atomic Step on Gray + read-only Trace inside
      (setf (ui-value (widget app :sample)) #x828282ff)
      (click s win :step) ; Pin
      (click s win :step) ; Is swatch?
      (click s win :step) ; Swatch motion (atomic!)
      (check "Step executes the module atomically in one step and updates cached outputs"
        (and (eql mod-id (selected app))
             (record-for (current-run app) mod-id)
             (not (record-for (current-run app) 7))))
      (click s win :step) ; Corona
      (check "Next step delivers only Glow on Gray to Corona"
        (equal '("GLOW") (mapcar #'car (reading-inputs (record-for (current-run app) 7)))))
      ;; Hover a module output row and check 0 B paint + idle budget across all 10 themes!
      (let ((mod (by-id (parts app) mod-id)))
        (point-at s win b (- (+ (left-x b mod) (px b (node-width mod))) 10)
                  (module-row-y b mod 1))
        (check "Hovering a module output row probes that exact output port"
          (and (mport-p (probe b)) (string= "glow" (mport-key (probe b))))))
      (generix.test-helpers:capture-session-png s "build/conductor-c5-grouped.png")
      (budget s win :all-themes t)
      ;; Trace inside (read-only)
      (select-node app (by-id (parts app) mod-id))
      (click s win :trace-module)
      (check "Trace inside displays the recorded interior run with zero live effects"
        (and (tracing-module-p app)
             (null (editors app)) (not (armed app))
             (some (lambda (r) (and (eq :hue (part-op (reading-node r))) (filtered-p r)))
                   (run-records (displayed-run app)))))
      (generix.test-helpers:capture-session-png s "build/conductor-c5-inside.png")
      (budget s win :all-themes t)
      (click s win :exit-trace)
      (check "Back to board returns to the exact parent run"
        (and (not (module-view app)) (eql mod-id (selected app))
             (record-for (current-run app) 7)))
      ;; Arm grouped Color Duet and verify live playback + Runs interior trace
      (click s win :arm)
      (let* ((link (first (editors app))) (dst (editor-window link)) (synth (editor-app link))
             (h (route-for link "HUE")) (g (route-for link "GLOW")))
        (generix.afterimage::toggle-pause synth)
        (sh:pin-item s (sh:describe-item 501))
        (pin-turquoise s)
        (finish-glides s app)
        (check "Armed grouped Color Duet drives both Hue and Glow live"
          (and (= 48 (route-meter h)) (= 47 (route-meter g))))
        (sh:pin-item s (sh:describe-item (generix.image-studio:make-color-swatch 216 216 216)))
        (finish-glides s app)
        (check "Live Gray pin moves Glow while holding Hue untouched through Swatch motion"
          (and (= 48 (route-meter h)) (= 85 (route-meter g))))
        (click s win :runs)
        (check "Runs log includes indented interior trace showing where Hue stopped"
          (some (lambda (line) (and (search "Swatch motion" line) (search "No hue" line)))
                (output-lines (widget app :output))))
        (click s win :trace)
        (enter-module-trace app (by-id (parts app) mod-id))
        (check "Drilling into a historical run while armed stays read-only and keeps listening"
          (and (armed app) (tracing-module-p app) (reviewing app)))
        (click s win :exit-trace)
        (click s win :latest)
        (click s win :arm)
        (close-test-window s dst)
        (reveal-board app)
        (pump s))
      ;; Test Duplicate and Ungroup on the grouped board
      (select-node app (by-id (parts app) mod-id))
      (click s win :duplicate-module)
      (check "Duplicate module creates a second independent copy with a fresh ID"
        (and (= 2 (count-if #'module-node-p (parts app)))
             (not (eq (part-param (by-id (parts app) mod-id))
                      (part-param (by-id (parts app) (selected app)))))))
      (click s win :undo)
      (click s win :ungroup)
      (check "Ungroup restores the four transforms and rewires Corona identically"
        (and (= 7 (length (parts app))) (not (by-op (parts app) :module))
             (compare-corona-inputs flat (parts app) #x25cabaff)
             (compare-corona-inputs flat (parts app) #x888888ff)))
      (click s win :undo)
      (check "Undo after Ungroup restores the grouped module"
        (and (= 4 (length (parts app))) (module-node-p (by-id (parts app) mod-id))))
      ;; Verify inserting saved module from library onto a brand-new board
      (click s win :new)
      (open-document app "Second Board" (list (part 1 :pin 0 0) (part 2 :swatch 180 0 1)))
      (let ((sw (by-id (parts app) 2)))
        (point-at s win b (socket-x b sw t) (socket-y b sw t))
        (button s 1)
        (point-at s win b (+ (socket-x b sw t) 140) (socket-y b sw t))
        (button s 0)
        (pick-text s "swatch motion")
        (check "Dragging a Color wire into empty space lets you insert saved Swatch motion wired"
          (let ((m (by-op (parts app) :module)))
            (and m (string= "Swatch motion" (title m))
                 (eql 2 (mport-from (first (module-inputs m)))))))))))
