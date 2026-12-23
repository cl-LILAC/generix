;;;; Conductor C7 Live Lisp transform tests: safe reader, sandbox trust boundary,
;;;; fuel budget, Convert to Lisp equivalence, JSON v6 inert-on-open, inline
;;;; split editor & last-working recovery, C5/C6 integration, and 0 B gates.
(in-package #:generix.conductor)

(defun test-lisp-sandbox ()
  (flet ((eval-expr (src &key (input :level) (output :level) (val 0.5f0) (ms 0) hold)
           (let* ((code (lisp-code "Test" input output src))
                  (node (part 2 :lisp 0 0 1 code))
                  (up (reading (part 1 :pin 0 0) val "Sample" ms nil hold)))
             (evaluate-lisp-code code node up))))
    (check "Safe reader rejects reader macros, quotes, packages, loops, I/O, and multi-forms without interning"
      (let ((sentinel "UNINTERNED_CONDUCTOR_PROBE_XYZ_99"))
        (ignore-errors (read-safe-lisp (format nil "(~A x)" sentinel)))
        (and (null (find-symbol sentinel :generix.conductor))
             (null (find-symbol sentinel :cl-user))
             (rejects (read-safe-lisp "#.(error :pwn)"))
             (rejects (read-safe-lisp "'(1 2 3)"))
             (rejects (read-safe-lisp "(cl:eval 1)"))
             (rejects (compile-lisp-transform (lisp-code "T" :level :level "(loop (print x))")))
             (rejects (compile-lisp-transform (lisp-code "T" :level :level "(setf x 1)")))
             (rejects (compile-lisp-transform (lisp-code "T" :level :level "(open \"/etc/passwd\")")))
             (rejects (compile-lisp-transform (lisp-code "T" :level :level "(+ x unknown-var)")))
             (rejects (read-safe-lisp "(+ 1 2) (+ 3 4)"))
             (rejects (read-safe-lisp "(level 0.5 :eval 1)"))
             (rejects (read-safe-lisp (concatenate 'string (make-string 40 :initial-element #\()
                                                   "1" (make-string 40 :initial-element #\))))))))
    (check "Step fuel budget bounds evaluation and catches divide-by-zero / bad sqrt / wrong output types"
      ;; Build a valid AST of ~200 nested additions? Actually 260 nodes exceeds AST limit,
      ;; while 250-node expression with let* exceeds 512 steps or rejects cleanly on AST node cap.
      (let* ((wide (format nil "(+ ~{~A~^ ~})" (make-list 300 :initial-element "1")))
             (deep-let (with-output-to-string (s)
                         (write-string "(let* ((a (+ 1 1)) (b (+ a a)) (c (+ b b)) (d (+ c c))) " s)
                         (write-string "(+ " s)
                         (dotimes (i 120) (write-string "(+ a b c d) " s))
                         (write-string "))" s))))
        (and (rejects (read-safe-lisp wide))
             (rejects (eval-expr deep-let))
             (rejects (eval-expr "(/ 1 0)"))
             (rejects (eval-expr "(sqrt -1)"))
             (rejects (eval-expr "(expt 2 99)"))
             (rejects (eval-expr "\"not-a-level\"")))))
    (check "Math, conditionals, let*, color helpers, level options, and stop work accurately"
      (multiple-value-bind (r1 steps1)
          (eval-expr "(let* ((h (hue x)) (shifted (if h (mod (+ h 0.25) 1.0) (stop \"No hue\")))) (level shifted :glide 1200 :hold 500))"
                     :input :color :output :level :val #x25cabaff)
        (multiple-value-bind (r2 steps2)
            (eval-expr "(let ((h (hue x))) (if h h (stop \"Gray blocked\")))"
                       :input :color :output :level :val #x888888ff)
          (multiple-value-bind (r3 _s3)
              (eval-expr "(rgb (red x) (green x) (blue x) (alpha x))"
                         :input :color :output :color :val #x25cabaff)
            (declare (ignore _s3))
            (multiple-value-bind (r4 _s4)
                (eval-expr "(if (and (not (leaving-p x)) (ends-with-p (name x) \".png\")) x (stop \"Skip\"))"
                           :input :event :output :event :val (observation :folder :saved "photo.png"))
              (declare (ignore _s4))
              (and (plusp steps1) (< steps1 +max-lisp-steps+)
                   (= 264 (round (* 360 (reading-value r1))))
                   (= 1200 (reading-ms r1)) (= 500 (reading-hold-ms r1))
                   (plusp steps2) (filtered-p r2) (string= "Gray blocked" (reading-label r2))
                   (= #x25cabaff (reading-value r3))
                   (not (filtered-p r4))
                   (string= "photo.png" (observation-name (reading-value r4)))))))))))

(defun test-lisp-documents ()
  (let* ((flat (color-duet))
         (converted (mapcar (lambda (n)
                              (if (member (part-id n) '(3 4 5 6))
                                  (convert-part-to-lisp n)
                                  (clone-node n)))
                            flat)))
    (check "Converting Color Duet's 4 middle cards to Live Lisp preserves exact behavior on Turquoise, Gray, and File"
      (and (compare-corona-inputs flat converted #x25cabaff)
           (compare-corona-inputs flat converted #x888888ff)
           (compare-corona-inputs flat converted :other)))
    (multiple-value-bind (grouped mod-id) (group-selection converted '(3 4 5 6) :name "Lisp Swatch")
      (let* ((text (patch-text grouped))
             (parsed (parse-patch text))
             (v5 (copy-seq text)))
        (setf (char v5 (+ (search "\"version\":6" text) 10)) #\5)
        (check "Lisp cards inside C5 modules serialize as JSON v6, round-trip identically, and reject v5 downgrade"
          (and (eql 6 (gethash "version" (json:parse-json text)))
               (same-graph-p grouped parsed)
               (rejects (parse-patch v5))
               (compare-corona-inputs flat parsed #x25cabaff)
               (compare-corona-inputs flat parsed #x888888ff)))
        (write-module "Lisp Swatch" (part-param (by-id grouped mod-id)))
        (let ((loaded (read-module "Lisp Swatch")))
          (check "C5 module library round-trips modules containing Live Lisp cards"
            (and (subpatch-has-op-p loaded :lisp)
                 (string= "Lisp Swatch" (subpatch-name loaded)))))
        (delete-file (module-path "Lisp Swatch"))))
    (let* ((bad-board (list (part 1 :pin 0 0) (part 2 :swatch 160 0 1)
                            (part 3 :lisp 320 0 2 (lisp-code "Bad" :color :level "#.(error :never-read)"))
                            (part 4 :afterimage 480 0 3)))
           (json-text (patch-text bad-board))
           (loaded (parse-patch json-text)))
      (check "Opening a saved v6 board with broken/malicious Lisp stays completely inert; Test/Arm rejects it"
        (and (same-graph-p bad-board loaded)
             (rejects (graph-order loaded :complete t)))))))

(defun test-lisp-board (s win app)
  (open-document app "Play a Color" (play-a-color))
  (pump s)
  (let ((original (copy-graph (parts app))))
    (select-node app (by-id (parts app) 3)) ; Hue
    (pump s)
    (check "Selecting a built-in transform reveals To Lisp in the inspector"
      (ui-visible-p (widget app :to-lisp)))
    (click s win :to-lisp)
    (check "To Lisp converts Hue into a typed Live Lisp card as one undoable edit"
      (let ((n (by-id (parts app) 3)))
        (and (lisp-node-p n) (eq :color (inlet n)) (eq :level (outlet n))
             (ui-visible-p (widget app :edit-lisp)))))
    (click s win :undo)
    (check "Undo restores the built-in Hue card" (same-graph-p original (parts app)))
    (click s win :redo)
    ;; Open the inline split Live Lisp editor
    (click s win :edit-lisp)
    (pump s)
    (check "Edit Lisp opens the inline split editor with live Turquoise preview"
      (and (editing-lisp-p app) (ui-visible-p (widget app :lisp-pane))
           (search "0.4838" (ui-label-text (widget app :lisp-preview-out)))
           (null (lisp-editor-scope-preview-error (lisp-edit app)))))
    (generix.test-helpers:capture-session-png s "build/conductor-c7-lisp-editor.png")
    (budget s win :all-themes t)
    ;; Introduce an error -> Try & Apply must reject and keep last working version!
    (set-lisp-editor-text app "(loop (print x))")
    (click s win :lisp-try)
    (check "Broken Lisp shows error in preview and keeps the board's last working source"
      (and (lisp-editor-scope-preview-error (lisp-edit app))
           (search "not in the safe" (ui-label-text (widget app :lisp-preview-status)))
           (search "(hue x)" (lisp-code-source (part-param (by-id (parts app) 3))))))
    (click s win :lisp-apply)
    (check "Apply refuses invalid Lisp and keeps the editor open without mutating the board"
      (and (editing-lisp-p app)
           (search "(hue x)" (lisp-code-source (part-param (by-id (parts app) 3))))))
    (click s win :lisp-revert)
    (check "Revert restores the last working Lisp expression and clears the error"
      (and (null (lisp-editor-scope-preview-error (lisp-edit app)))
           (search "(hue x)" (lisp-editor-text app))))
    ;; Author a valid shifted hue transform, preview Gray & Turquoise, and Apply
    (set-lisp-editor-text app "(let ((h (hue x))) (if h (mod (+ h 0.25) 1.0) (stop \"No hue\")))")
    (setf (ui-value (widget app :sample)) #x828282ff)
    (click s win :lisp-try)
    (check "Live preview shows Gray cleanly blocked by (stop \"No hue\")"
      (search "Blocked: No hue" (ui-label-text (widget app :lisp-preview-out))))
    (setf (ui-value (widget app :sample)) #x25cabaff)
    (click s win :lisp-try)
    (click s win :lisp-apply)
    (check "Apply commits the verified Live Lisp expression as one undoable edit"
      (and (not (editing-lisp-p app))
           (search "+ h 0.25" (lisp-code-source (part-param (by-id (parts app) 3))))))
    (click s win :test)
    (check "Board Test runs the custom Live Lisp transform (264 deg, 3000 ms glide)"
      (let ((res (record-for (current-run app) 5)))
        (and res (= 3000 (reading-ms res)) (= 264 (round (* 360 (reading-value res)))))))
    (generix.test-helpers:capture-session-png s "build/conductor-c7-board.png")
    (budget s win :all-themes t)
    ;; Edit a Live Lisp card INSIDE a C5 reusable module!
    (multiple-value-bind (grouped mod-id) (group-selection (parts app) '(3 4) :name "Shifted Hue")
      (open-document app "Lisp Module" grouped)
      (enter-module-edit app (by-id (parts app) mod-id))
      (let ((inner-lisp (find-if #'lisp-node-p (active-parts app))))
        (enter-lisp-edit app inner-lisp)
        (set-lisp-editor-text app "(let ((h (hue x))) (if h (mod (+ h 0.5) 1.0) (stop \"No hue\")))")
        (click s win :lisp-apply)
        (check "Applying a Live Lisp edit inside a C5 module returns to the module draft"
          (and (not (editing-lisp-p app)) (editing-module-p app)))
        (click s win :apply-module)
        (test-sample app nil)
        (check "Edited Live Lisp inside a C5 module drives the parent board (354 deg)"
          (= 354 (round (* 360 (reading-value (record-for (current-run app) 5))))))))
    ;; C6 Resident integration: resident build rule using a Live Lisp project filter!
    (let ((res-parts (list (part 1 :build 0 0)
                           (part 2 :lisp 180 0 1
                                 (lisp-code "Blink only" :build :build
                                            "(if (and (passed-p x) (contains-p (project x) \"blink\")) x (stop \"Other\"))"))
                           (part 3 :announce 360 0 2))))
      (open-document app "Lisp Resident" res-parts)
      (start-resident-from-app app)
      (let ((rule (find-resident-rule s "Lisp Resident")))
        (toggle-resident-auto-start s rule)
        (generix.notifications:dismiss-notification :all)
        (build-finished s :microbench :success :project "OtherProj" :exit-code 0)
        (check "Resident Live Lisp filter blocks non-matching builds"
          (null (generix.notifications:list-notifications)))
        (build-finished s :microbench :success :project "Blink" :exit-code 0)
        (check "Resident Live Lisp filter passes matching builds"
          (= 1 (length (generix.notifications:list-notifications))))
        ;; Tampering with the Lisp source on disk breaks SHA-256 on fresh login!
        (write-patch "Lisp Resident"
                     (list (part 1 :build 0 0)
                           (part 2 :lisp 180 0 1 (lisp-code "Blink only" :build :build "x"))
                           (part 3 :announce 360 0 2)))
        (teardown-resident-session s)
        (bootstrap-resident-rules s)
        (let ((reloaded (find-resident-rule s "Lisp Resident")))
          (check "Tampered Live Lisp source on disk is rejected by C6's SHA-256 ledger on login"
            (and reloaded (eq :error (rule-status reloaded))
                 (search "Board changed" (rule-status-reason reloaded))))
          (revoke-resident-rule s reloaded))))))
