;;;; Regression tests for Wave 3A: Generix Native Apps & Bridges Performance,
;;;; Retention & Main-Thread Stall Fixes.
;;;;
;;;; Run standalone:
;;;;   sbcl --non-interactive --load tests/test-perf-apps.lisp
(require :asdf)
(require :sb-posix)
(require :sb-bsd-sockets)

;; Isolate HOME / XDG before loading Generix so user state is untouched.
(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 (concatenate 'string (string-right-trim "/" caller) "/")
                 "/tmp/generix-test-perf-apps/")))
  (ensure-directories-exist home)
  (sb-posix:setenv "HOME" home 1)
  (sb-posix:setenv "XDG_CONFIG_HOME" (concatenate 'string home ".config") 1)
  (sb-posix:setenv "XDG_CACHE_HOME" (concatenate 'string home ".cache") 1)
  (sb-posix:setenv "XDG_STATE_HOME" (concatenate 'string home ".local/state") 1))

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-apps-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.test-helpers)
  (:local-nicknames (#:fb #:generix.file-browser)
                    (#:wb #:generix.workbench)
                    (#:ed #:generix.editor)
                    (#:ag #:generix.agentic)
                    (#:img #:generix.image)
                    (#:is #:generix.image-studio)
                    (#:nyxt #:generix.nyxt-bridge)
                    (#:am #:generix.process-inspector)
                    (#:q #:generix.ai-quota)
                    (#:sy #:generix.switchyard-app)
                    (#:gbc #:generix.gbc-studio)
                    (#:ch #:generix.chroma)
                    (#:s2 #:generix.side2)
                    (#:s2ui #:generix.side2-ui)
                    (#:fp #:generix.front-panel)))
(in-package #:generix.perf-apps-tests)

(defmacro check (description &body body)
  `(run-check ,description ,@body))

(defun make-solid-image (w h &optional (r 120) (g 180) (b 240) (a 255))
  (let ((rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i (* w h))
      (let ((o (* 4 i)))
        (setf (aref rgba o) r
              (aref rgba (+ o 1)) g
              (aref rgba (+ o 2)) b
              (aref rgba (+ o 3)) a)))
    (img:make-generix-image w h rgba :format :png :name (format nil "img-~Dx~D" w h))))

(defun write-solid-png (path w h &optional (r 64) (g 128) (b 200))
  (let ((im (make-solid-image w h r g b 255)))
    (img:write-rgba-png path (img:image-rgba im) w h)
    path))

;;; ---------------------------------------------------------------------------
;;; 1. File Browser: Downscaled Thumbnails, LRU Eviction, Cached .git Probes
;;; ---------------------------------------------------------------------------

(defun test-file-browser (dir)
  (let* ((fb-dir (merge-pathnames "fb/" dir))
         (git-sub (merge-pathnames "repo-sub/" fb-dir))
         (plain-sub (merge-pathnames "plain-sub/" fb-dir)))
    (ensure-directories-exist (merge-pathnames ".git/" git-sub))
    (ensure-directories-exist plain-sub)
    (let ((big-png (write-solid-png (merge-pathnames "big-512x256.png" fb-dir) 512 256 200 80 40))
          (app (make-instance 'fb:file-browser-app :directory fb-dir)))
      ;; 1a. Downscaling caps cached thumbnail to <= *thumb-max-dim* (128x128) preserving aspect.
      (let* ((entry (fb:intern-fs-entry big-png))
             (thumb (fb::load-image-cached app entry :allow-external nil))
             (full (fb::load-full-preview-image app entry :allow-external nil)))
        (check "File Browser thumb-cache stores downscaled <=128px thumbnail while preview stays full-res"
          (and thumb full
               (<= (img:image-width thumb) fb::*thumb-max-dim*)
               (<= (img:image-height thumb) fb::*thumb-max-dim*)
               (= (img:image-width thumb) 128)
               (= (img:image-height thumb) 64)
               (= (img:image-width full) 512)
               (= (img:image-height full) 256))))

      ;; 1b. LRU eviction preserves recently touched entries instead of wholesale clrhash.
      (let ((fb::*thumb-cache-max-entries* 4))
        (clrhash (fb::thumb-cache app))
        (clrhash (fb::thumb-cache-lru app))
        (let ((entries
                (loop for i below 6
                      for p = (write-solid-png (merge-pathnames (format nil "t~D.png" i) fb-dir) 32 32 (* i 30) 90 140)
                      collect (fb:intern-fs-entry p))))
          ;; Load 0, 1, 2, 3 -> cache full (4 entries). Touch 0 to make it MRU.
          (dolist (e (subseq entries 0 4))
            (fb::load-image-cached app e :allow-external nil))
          (fb::load-image-cached app (first entries) :allow-external nil)
          ;; Load 4 -> should evict 1 (LRU), keeping 0, 2, 3, 4 (count = 4, NOT 1 from clrhash).
          (fb::load-image-cached app (fifth entries) :allow-external nil)
          (let ((tbl (fb::thumb-cache app)))
            (check "File Browser thumb-cache performs bounded LRU eviction without wholesale clrhash"
              (and (= (hash-table-count tbl) 4)
                   (nth-value 1 (gethash (sb-ext:native-namestring (fb:entry-path (first entries))) tbl))
                   (not (nth-value 1 (gethash (sb-ext:native-namestring (fb:entry-path (second entries))) tbl)))
                   (nth-value 1 (gethash (sb-ext:native-namestring (fb:entry-path (fifth entries))) tbl)))))))

      ;; 1c. entry-tile-badge caches .git probes per directory navigation.
      (fb:navigate-directory app fb-dir)
      (let* ((git-entry (fb:intern-fs-entry git-sub))
             (plain-entry (fb:intern-fs-entry plain-sub))
             (b1 (fb::entry-tile-badge git-entry app))
             (b2 (fb::entry-tile-badge plain-entry app))
             (cache-key (sb-ext:native-namestring (fb:entry-path git-entry))))
        ;; Override cache value to prove subsequent calls hit the cache without re-probing.
        (setf (gethash cache-key (fb::git-badge-cache app)) "CACHED-GIT")
        (let ((cached-hit (fb::entry-tile-badge git-entry app)))
          (fb:navigate-directory app fb-dir :from-history t)
          (let ((after-nav (fb::entry-tile-badge git-entry app)))
            (check "File Browser caches .git directory badge probes and clears cache on navigate-directory"
              (and (string= b1 "GIT")
                   (string= b2 "")
                   (string= cached-hit "CACHED-GIT")
                   (string= after-nav "GIT")))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Workbench: doc-splices Cap, Documents LRU, Non-Interning Log Filter, Notes Cache
;;; ---------------------------------------------------------------------------

(defun test-workbench-log-tail (app)
  (let* ((state (wb::%get-logs-state app))
         (root (ui-app-root app))
         (table (wb::logs-state-table state))
         (badge (wb::logs-state-status-badge state))
         (records (loop for seq from 1 to 3
                        collect (wb::plist->logd-record
                                 (list :seq seq :level :info :message "Ready"))))
         (tail '(:ok nil (:total-entries 3) t)))
    (wb::%apply-logs-result state (list :ok records '(:total-entries 3) nil))
    (setf (generix.ui::root-layout-dirty-p root) nil)
    (wb::%apply-logs-result state tail)
    (check "An unchanged Logs tail retains the records and skips layout"
      (and (eq records (wb::logs-state-records state))
           (not (generix.ui::root-layout-dirty-p root))))
    (wb::%apply-logs-result state '(:err "disconnected"))
    (wb::%apply-logs-result state tail)
    (check "An empty tail reconnects after a logd error"
      (and (wb::logs-state-connected-p state)
           (null (wb::logs-state-error-message state))
           (eq :ok (ui-badge-color-role badge))))
    (let ((wb::*logs-max-rows* 2))
      (wb::%apply-logs-result state tail)
      (check "An empty tail applies a reduced retention limit to records and visible rows"
        (and (equal (rest records) (wb::logs-state-records state))
             (equal (reverse (rest records)) (mapcar #'car (ui-rows table))))))
    (wb::%apply-logs-result state '(:ok nil (:total-entries 4) t))
    (check "A filtered tail still updates the badge when the total changes"
      (search "4 total" (ui-label-text badge)))
    (wb::%apply-logs-result state '(:ok nil (:total-entries 4) nil))
    (check "An empty full query clears previous records and rows"
      (and (null (wb::logs-state-records state)) (null (ui-rows table))))))

(defun test-workbench (dir)
  (let ((wb:*workbench-pins-path* (merge-pathnames "wb-pins.sexp" dir))
        (wb:*workbench-state-path* (merge-pathnames "wb-state.sexp" dir))
        (wb:*notes-dir* (merge-pathnames "wb-notes/" dir))
        (wb:*notes-outbox-dir* (merge-pathnames "wb-outbox/" dir))
        (wb::*notes-cache-dir* (merge-pathnames "wb-notes-cache/" dir)))
    (ensure-directories-exist wb:*notes-dir*)
    (let ((app (make-instance 'wb:workbench-app)))
      (unwind-protect
           (progn
             ;; 2a. doc-splices cap + *live-results* eviction
             (let ((wb::*doc-splices-limit* 8)
                   (first-id nil))
               (dotimes (i 15)
                 (wb::splice-doc-object app (list :doc-obj i))
                 (when (= i 0) (setf first-id (first (wb::doc-splices app)))))
               (let ((ids (wb::doc-splices app)))
                 (check "Workbench doc-splices caps retained entries and evicts old IDs from *live-results*"
                   (and (= (length ids) 8)
                        (not (nth-value 1 (gethash first-id wb::*live-results*)))
                        (nth-value 1 (gethash (first ids) wb::*live-results*))))))

             ;; 2b. documents + file-versions LRU eviction preserves modified/active/pinned buffers
             (let* ((wb::*documents-lru-limit* 4)
                    (dirty-buf (ed:make-editor-buffer :name "dirty.lisp" :text "(+ 1 2)"))
                    (pin-path (merge-pathnames "pinned-file.lisp" dir)))
               (with-open-file (out pin-path :direction :output :if-exists :supersede)
                 (write-string "(defun pinned () t)" out))
               (setf (ed:buffer-modified-p dirty-buf) t)
               (wb:pin-workbench-item :file (namestring (truename pin-path)))
               (let ((pinned-buf (wb::read-document app (truename pin-path))))
                 (wb::register-buffer app dirty-buf)
                 (wb::register-buffer app pinned-buf)
                 (let ((clean-bufs
                         (loop for i below 10
                               for b = (ed:make-editor-buffer :name (format nil "clean-~D.lisp" i) :text "()")
                               do (setf (gethash b (wb::file-versions app)) (list i))
                                  (wb::register-buffer app b)
                               collect b)))
                   (check "Workbench documents LRU evicts oldest clean buffers and file-versions while keeping dirty & pinned"
                     (and (member dirty-buf (wb::documents app) :test #'eq)
                          (member pinned-buf (wb::documents app) :test #'eq)
                          (not (member (first clean-bufs) (wb::documents app) :test #'eq))
                          (not (nth-value 1 (gethash (first clean-bufs) (wb::file-versions app))))
                          (member (car (last clean-bufs)) (wb::documents app) :test #'eq))))))

             ;; 2c. %parse-subsystem-filter does not intern arbitrary user strings into :KEYWORD
             (let* ((unique-name (format nil "NONEXISTENT-LOG-SUBSYS-~D" (get-internal-real-time)))
                    (res-unknown (wb::%parse-subsystem-filter unique-name))
                    (res-known (wb::%parse-subsystem-filter "  :generix  ")))
               (check "Workbench log subsystem filter uses find-symbol without interning arbitrary keywords"
                 (and (stringp res-unknown)
                      (string= res-unknown unique-name)
                      (null (find-symbol unique-name :keyword))
                      (eq res-known :generix))))

             (test-workbench-log-tail app)

             ;; 2d. Notes content cache trims clean unopened remote entries beyond *notes-content-cache-limit*
             (let* ((wb::*notes-content-cache-limit* 4)
                    (state (make-instance 'wb::notes-state)))
               (dotimes (i 10)
                 (let ((e (make-instance 'wb::note-entry
                            :page (wb::make-page :kind :switchyard :id (format nil "n~D" i)
                                                 :title (format nil "Note ~D" i) :revision "r1")
                            :content (format nil "body ~D" i)
                            :revision "r1")))
                   (wb::touch-note-entry state e)
                   (push e (wb::note-entries state))))
               (wb::trim-note-content-cache state)
               (let ((retained (count-if #'wb::entry-content (wb::note-entries state))))
                 (check "Workbench Notes trims in-memory entry-content on clean unopened entries to cap"
                   (= retained 4)))))
        (generix.windows:app-window-closing app nil)))))

;;; ---------------------------------------------------------------------------
;;; 3. Agentic: Pending Cap, Heavy RGBA Scrubbing, Single-Pass Side2 Sync
;;; ---------------------------------------------------------------------------

(defun test-agentic ()
  (ag:reset-agentic-state)
  (unwind-protect
       (progn
         ;; 3a. Pending attention cap evicts oldest low-priority/completed items first
         (let ((ag::*pending-limit* 6))
           (let ((blocked (ag:enqueue-attention-item
                           :agent-id :a1 :agent-name "A1" :harness :local
                           :kind :blocked :title "Urgent block" :notify nil)))
             (dotimes (i 10)
               (ag:enqueue-attention-item
                :agent-id :a1 :agent-name "A1" :harness :local
                :kind :completed :title (format nil "Done ~D" i) :notify nil))
             (let ((pending (ag:list-pending-attention)))
               (check "Agentic caps pending attention at *pending-limit* and preserves higher-priority blocked items"
                 (and (= (length pending) 6)
                      (= (ag:pending-attention-count) 6)
                      (member blocked pending :test #'eq))))))

         ;; 3b. Heavy RGBA buffers scrubbed from aged dispatch records beyond *dispatch-heavy-payload-limit*
         (ag:reset-agentic-state)
         (let ((ag::*dispatch-heavy-payload-limit* 2)
               (ag::*heavy-rgba-threshold-bytes* 1024))
           (ag:register-agent-target :sink :name "Sink" :harness :local
                                     :transport-fn (lambda (tgt rec) (declare (ignore tgt rec)) t))
           (let ((records
                   (loop for i below 5
                         for im = (make-solid-image 32 32 i 50 100 255) ; 4096 B > 1024 B threshold
                         collect (ag:present-to-agent im :target :sink :notify nil))))
             (check "Agentic keeps raw RGBA on newest dispatches and scrubs heavy buffers on aged records"
               (and (typep (ag:dispatch-object (fifth records)) 'img:generix-image)
                    (typep (ag:dispatch-object (fourth records)) 'img:generix-image)
                    (not (typep (ag:dispatch-object (first records)) 'img:generix-image))
                    (typep (ag:dispatch-object (first records)) 'ag:agent-context-packet)))))

         ;; 3c. Single-pass sync-side2-agents mirrors agents & prompts and resolves answered prompts
         (ag:reset-agentic-state)
         (let* ((daemon (make-instance 's2::side2-daemon :id 99 :endpoint nil))
                (agents (loop for i from 1 to 10
                              for a = (make-instance 's2::side2-agent :daemon daemon :id i)
                              do (setf (s2::side2-agent-state a) :working
                                       (s2::side2-agent-harness a) "claude"
                                       (s2::side2-agent-detail a) "working")
                              collect a))
                (prompts (loop for i from 1 to 10
                               for p = (make-instance 's2::side2-prompt :daemon daemon :id (+ 100 i) :epoch 1)
                               do (setf (s2::side2-prompt-session-id p) i
                                        (s2::side2-prompt-question p) (format nil "Question ~D?" i)
                                        (s2::side2-prompt-options p) '("Yes" "No"))
                               collect p)))
           (ag:sync-side2-agents agents prompts)
           (let ((count-1 (length (ag:list-pending-attention))))
             ;; Second sync with half the prompts removed resolves the answered ones cleanly
             (ag:sync-side2-agents agents (subseq prompts 0 5))
             (let ((count-2 (length (ag:list-pending-attention))))
               (check "Single-pass sync-side2-agents mirrors prompts and resolves answered ones accurately"
                 (and (= count-1 10) (= count-2 5)))))))
    (ag:reset-agentic-state)))

;;; ---------------------------------------------------------------------------
;;; 4. Image Viewer Hover Swatch Reuse & Screenshot Studio Captures Cap
;;; ---------------------------------------------------------------------------

(defun test-image-studio ()
  ;; 4a. Image Viewer hover reuses single color-swatch instance in place (0 new swatch objects)
  (let* ((vapp (make-instance 'is:image-viewer-app))
         (sw0 (is::viewer-hover-swatch vapp))
         (sw1 (is::viewer-update-hover-swatch vapp 10 20 11 22 33 255))
         (sw2 (is::viewer-update-hover-swatch vapp 11 21 44 55 66 255)))
    (check "Image Viewer hover reuses single mutable color-swatch instance in place"
      (and (eq sw0 sw1) (eq sw1 sw2)
           (eq sw0 (is::display-swatch (is::viewer-swatch-box vapp)))
           (= (is:swatch-r sw0) 44) (= (is:swatch-g sw0) 55) (= (is:swatch-b sw0) 66)
           (= (is:swatch-x sw0) 11) (= (is:swatch-y sw0) 21))))

  ;; 4b. Screenshot Studio caps studio-captures by count AND byte budget
  (let ((sapp (make-instance 'is:screenshot-studio-app))
        (is::*studio-captures-max* 8)
        (is::*studio-captures-max-bytes* (* 64 1024 1024)))
    (dotimes (i 12)
      (let ((shot (make-instance 'is:generix-screenshot
                    :width 16 :height 16
                    :rgba (make-array (* 4 16 16) :element-type '(unsigned-byte 8) :initial-element i)
                    :mode :output :source-title "Test" :name (format nil "s~D" i))))
        (is::studio-install-capture sapp shot)))
    (check "Screenshot Studio caps retained captures at <= *studio-captures-max* (8)"
      (<= (length (is::studio-captures sapp)) 8))))

;;; ---------------------------------------------------------------------------
;;; 5. Process Inspector: In-Place Thermal Updates & Lazy Tree Rebuild
;;; ---------------------------------------------------------------------------

(defun test-process-inspector ()
  (let ((app (make-instance 'am:process-inspector-app)))
    (unwind-protect
         (progn
           ;; 5a. Lazy process tree rebuild: when tree-mode-p is NIL, tree rows stay empty until toggled on
           (setf (ui-rows (am::process-tree-widget app)) nil)
           (am::display-processes app)
           (let ((empty-when-flat (null (ui-rows (am::process-tree-widget app)))))
             (am::toggle-tree-mode app)
             (let ((filled-when-tree (plusp (length (ui-rows (am::process-tree-widget app))))))
               (am::toggle-tree-mode app)
               (check "Process Inspector skips process-tree rebuild in flat mode and builds lazily on tree toggle"
                 (and empty-when-flat filled-when-tree))))

           ;; 5b. Thermal sensors update existing ui-bar-meter widgets in place when sensor names are unchanged
           (let ((tel (am::app-telemetry app)))
             (setf (am:telemetry-thermals tel) '(("CPU Package" . 55) ("NVMe" . 40)))
             (am::update-telemetry-widgets app :tab 2)
             (let ((meters-before (copy-list (am::hw-thermal-meters app)))
                   (children-before (copy-list (ui-children (am::hw-thermals-box app)))))
               (setf (am:telemetry-thermals tel) '(("CPU Package" . 62) ("NVMe" . 43)))
               (am::update-telemetry-widgets app :tab 2)
               (check "Process Inspector updates thermal sensor widgets in place without rebuilding children"
                 (and (= (length meters-before) 2)
                      (every #'eq meters-before (am::hw-thermal-meters app))
                      (every #'eq children-before (ui-children (am::hw-thermals-box app)))
                      (= (ui-value (first meters-before)) 62)
                      (= (ui-value (second meters-before)) 43))))))
      (generix.windows:app-window-closing app nil))))

;;; ---------------------------------------------------------------------------
;;; 6. CHROMA Studio: save-slots Cap, Idempotent MCP Restart, Step Clamp, Cached Picker
;;; ---------------------------------------------------------------------------

(defun test-gbc-studio (dir)
  ;; 6a. save-slots LRU cap preserves S0..S3 and caps total slots
  (let ((m (gbc:make-mock-gbc-machine :title "SLOTS"))
        (gbc::*gbc-max-save-slots* 8))
    (dolist (k '("S0" "S1" "S2" "S3"))
      (gbc:gbc-save-state m k))
    (dotimes (i 12)
      (gbc:gbc-save-state m (format nil "auto-~D" i)))
    (let ((names (mapcar #'gbc:slot-name (gbc:gbc-list-save-slots m))))
      (check "GBC machine caps save-slots at *gbc-max-save-slots* while preserving S0..S3"
        (and (= (length names) 8)
             (every (lambda (k) (member k names :test #'string=)) '("S0" "S1" "S2" "S3"))
             (not (member "auto-0" names :test #'string=))
             (member "auto-11" names :test #'string=)))))

  ;; 6b. start-gbc-mcp-server stops any previously running server (idempotent restart)
  (let* ((m (gbc:make-mock-gbc-machine :title "MCP-RESTART"))
         (sock1 (namestring (merge-pathnames "gbc-mcp-1.sock" dir)))
         (sock2 (namestring (merge-pathnames "gbc-mcp-2.sock" dir)))
         (srv1 (gbc:start-gbc-mcp-server :machine m :socket-path sock1))
         (srv2 nil))
    (unwind-protect
         (progn
           (setf srv2 (gbc:start-gbc-mcp-server :machine m :socket-path sock2))
           (check "start-gbc-mcp-server stops prior server before binding a new one"
             (and (not (gbc:mcp-server-running-p srv1))
                  (gbc:mcp-server-running-p srv2)
                  (eq gbc:*gbc-mcp-server* srv2)))
           ;; 6c. %tool-gbc-step clamps excessive frame counts
           (let* ((gbc::*gbc-mcp-max-frame-steps* 10)
                  (resp-str (gbc:handle-mcp-json-line
                             srv2
                             "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"gbc_step\",\"arguments\":{\"mode\":\"frame\",\"count\":5000}}}"))
                  (resp (generix.json:parse-json resp-str))
                  (sc (gethash "structuredContent" (gethash "result" resp))))
             (check "gbc_step clamps runaway frame counts to *gbc-mcp-max-frame-steps*"
               (and (= (gethash "count" sc) 10)
                    (eq (gethash "clamped" sc) t)
                    (= (gethash "frame_count" sc) 10)))))
      (gbc:stop-gbc-mcp-server srv2)
      (gbc:stop-gbc-mcp-server srv1)))

  ;; 6d. ROM picker caches directory scan during live filtering
  (let* ((rom-dir (merge-pathnames "gbc-roms/" dir))
         (m (gbc:make-mock-gbc-machine :title "PICKER")))
    (ensure-directories-exist rom-dir)
    (dolist (fname '("alpha.gbc" "beta.gb" "gamma.gbc"))
      (with-open-file (out (merge-pathnames fname rom-dir)
                           :direction :output :if-exists :supersede
                           :element-type '(unsigned-byte 8))
        (write-sequence (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) out)))
    (let ((app (make-instance 'gbc:gbc-studio-app :machine m :owns-machine-p nil)))
      (unwind-protect
           (progn
             (gbc:gbc-studio-open-rom-picker app :directory rom-dir)
             (let ((cached-list (gbc::%studio-picker-scan-cache app))
                   (flt (gbc::%studio-widget app :picker-filter-input)))
               (setf (ui-value flt) "gamma")
               (check "GBC ROM picker filters cached scan in memory without re-scanning directory"
                 (and (eq cached-list (gbc::%studio-picker-scan-cache app))
                      (find "gamma.gbc" (gbc:gbc-studio-picker-entries app)
                            :key (lambda (e) (getf e :name)) :test #'string=)
                      (not (find "alpha.gbc" (gbc:gbc-studio-picker-entries app)
                                 :key (lambda (e) (getf e :name)) :test #'string=)))))
             (gbc:gbc-studio-close-rom-picker app))
        (generix.windows:app-window-closing app nil)))))

;;; ---------------------------------------------------------------------------
;;; 7. CHROMA: O(N) IR & Asset Accumulation + Single-Snapshot Profiler
;;; ---------------------------------------------------------------------------

(defclass counting-mock-machine (gbc::mock-gbc-machine)
  ((snapshot-count :initform 0 :accessor counting-snapshot-count)))

(defmethod gbc:gbc-snapshot-cpu :before ((m counting-mock-machine))
  (incf (counting-snapshot-count m)))

(defun test-chroma ()
  ;; 7a. O(N) tail-tracked section & asset accumulation preserves exact insertion order
  (let ((prog (ch:with-chroma-program (p "PERF_TEST")
                (dotimes (i 120)
                  (ch:in-section (format nil "SEC_~3,'0D" i) :kind :romx :bank :auto))
                (dotimes (i 40)
                  (ch:defpalette (format nil "PAL_~2,'0D" i) :bg (mod i 8)
                    '("#000000" "#555555" "#AAAAAA" "#FFFFFF") :bank :romx)
                  (ch:deftile (format nil "TILE_~2,'0D" i)
                    (make-array 16 :element-type '(unsigned-byte 8) :initial-element i) :bank :romx)
                  (ch:defmetasprite (format nil "MS_~2,'0D" i) '((0 0 0)) :bank :romx)
                  (ch:defblob (format nil "BLOB_~2,'0D" i) #(1 2 3 4) :bank :auto)))))
    (check "CHROMA tail-tracked IR and asset lists preserve exact insertion order in O(N)"
      (and (= (length (ch:program-palettes prog)) 40)
           (string= (ch:palette-asset-name (first (ch:program-palettes prog))) "PAL_00")
           (string= (ch:palette-asset-name (car (last (ch:program-palettes prog)))) "PAL_39")
           (= (length (ch:program-tiles prog)) 40)
           (= (length (ch:program-metasprites prog)) 40)
           (= (length (ch:program-blobs prog)) 40)
           (eq (ch:find-section "SEC_000" prog) (first (ch:program-sections prog)))
           (not (null (ch:find-section "SEC_119" prog))))))

  ;; 7b. chroma-profile-procs calls gbc-snapshot-cpu once per step (+1 initial), not twice
  (let* ((m (make-instance 'counting-mock-machine))
         (prof (ch:chroma-profile-procs m nil :frames 5 :max-steps 50)))
    (check "chroma-profile-procs performs 1 CPU snapshot per step (+1 initial) instead of 2"
      (and (= (getf prof :total-steps) 50)
           (= (counting-snapshot-count m) 51)))))

;;; ---------------------------------------------------------------------------
;;; 8. Side2: wrapped-label Memoization & Stale Check Pruning
;;; ---------------------------------------------------------------------------

(defun test-side2 ()
  ;; 8a. SIDE2 uses the shared widget for wrapped text.
  (let ((label (make-instance 'ui-wrapped-label
                 :text "Should the agent proceed with refactoring the compositor and running the verification suite?")))
    (flet ((lines (width)
             (ui-measure label width 400)
             (generix.ui::wrapped-cached-lines label)))
      (let ((wide (lines 220)))
        (check "The SIDE2 label reuses measured lines and wraps again after a resize"
          (and wide (eq wide (lines 220)) (> (length (lines 120)) (length wide)))))))

  ;; 8b. prune-stale-checks removes closed hunks from (checks app)
  (let ((s2ui::*side2-auto-connect* nil))
    (let ((app (make-instance 's2ui::mission-control-app :embedded t)))
      (unwind-protect
           (let* ((daemon (make-instance 's2::side2-daemon :id 1 :endpoint nil))
                  (buf (make-instance 's2::side2-buffer :daemon daemon :id 1))
                  (prop (make-instance 's2::side2-proposal :daemon daemon :id 1 :buffer buf))
                  (open-hunk (make-instance 's2::side2-hunk :daemon daemon :id '(1 . 0) :proposal prop :index 0))
                  (gone-hunk (make-instance 's2::side2-hunk :daemon daemon :id '(1 . 1) :proposal prop :index 1)))
             (setf (s2::side2-hunk-status open-hunk) :open
                   (s2::side2-hunk-status gone-hunk) :gone
                   (gethash open-hunk (s2ui::checks app)) :check-open
                   (gethash gone-hunk (s2ui::checks app)) :check-gone)
             (s2ui::prune-stale-checks app)
             (check "Side2 prune-stale-checks removes gone hunks while preserving open hunks"
               (and (= (hash-table-count (s2ui::checks app)) 1)
                    (eq (gethash open-hunk (s2ui::checks app)) :check-open)
                    (null (gethash gone-hunk (s2ui::checks app))))))
        (generix.windows:app-window-closing app nil)))))

;;; ---------------------------------------------------------------------------
;;; 9. Nyxt Bridge Timeout & Reload-Safe Restart + AI Quota / Switchyard Guards
;;; ---------------------------------------------------------------------------

(defun test-bridges-and-pollers (dir)
  ;; 9a. Nyxt event listener restart & bounded read timeout on stalled peer
  (let ((sock-path (namestring (merge-pathnames "nyxt-events-test.sock" dir))))
    (unwind-protect
         (progn
           (let ((p1 (nyxt:nyxt-start-event-listener :path sock-path))
                 (th1 nyxt::*event-listener-thread*))
             (let ((p2 (nyxt:nyxt-start-event-listener :path sock-path :restart-p t))
                   (th2 nyxt::*event-listener-thread*))
               (check "Nyxt event listener supports clean restart without leaking previous thread"
                 (and (string= p1 sock-path)
                      (string= p2 sock-path)
                      (nyxt:nyxt-event-listener-running-p)
                      (not (eq th1 th2))))))
           ;; Bounded timeout on a stalled client that never sends newline
           (let ((nyxt::*nyxt-event-read-timeout* 0.15d0)
                 (srv-sock (make-instance 'sb-bsd-sockets:local-socket :type :stream))
                 (cli-sock (make-instance 'sb-bsd-sockets:local-socket :type :stream))
                 (tpath (namestring (merge-pathnames "nyxt-timeout.sock" dir))))
             (unwind-protect
                  (progn
                    (ignore-errors (sb-posix:unlink tpath))
                    (sb-bsd-sockets:socket-bind srv-sock tpath)
                    (sb-bsd-sockets:socket-listen srv-sock 2)
                    (sb-bsd-sockets:socket-connect cli-sock tpath)
                    (let ((peer (sb-bsd-sockets:socket-accept srv-sock)))
                      (unwind-protect
                           (let ((timed-out
                                   (handler-case (progn (nyxt::receive-line peer :timeout 0.1d0) nil)
                                     (error () t))))
                             (check "Nyxt receive-line enforces bounded timeout on stalled peers"
                               timed-out))
                        (ignore-errors (sb-bsd-sockets:socket-close peer)))))
               (ignore-errors (sb-bsd-sockets:socket-close cli-sock))
               (ignore-errors (sb-bsd-sockets:socket-close srv-sock))
               (ignore-errors (sb-posix:unlink tpath)))))
      (nyxt:nyxt-stop-event-listener)))

  ;; 9b. Switchyard poll-switchyard does not spawn CLI subprocess in headless mode with no open desks
  (let* ((prev-wlr (sb-posix:getenv "WLR_BACKENDS"))
         (sy::*desk-windows* nil)
         (sy::*job* nil)
         (sy::*next-poll* 0)
         (sy:*switchyard-source* 'sy::cli-source)
         (generix.settings:*auto-save-config-p* t)
         (fp-state (fp:make-front-panel-state)))
    (unwind-protect
         (progn
           (clrhash sy::*embedded-desks*)
           (sb-posix:setenv "WLR_BACKENDS" "headless" 1)
           (sy::poll-switchyard fp-state (get-internal-real-time))
           (check "Switchyard poll-switchyard skips spawning CLI thread in headless mode with no open desks"
             (null sy::*job*)))
      (if prev-wlr
          (sb-posix:setenv "WLR_BACKENDS" prev-wlr 1)
          (sb-posix:unsetenv "WLR_BACKENDS"))))

  ;; 9c. Force the actual five-second quota poll, including its file check.
  ;; These are regular polls, even if a prior read found no collector.
  (let* ((q::*quota-windows* nil) (q::*snapshot-stamp* nil)
         (q::*next-check* 0) (q:*ai-quota-state-dir* dir)
         (fp-state (fp:make-front-panel-state))
         (path (merge-pathnames "status.json" dir)))
    (flet ((poll-bytes ()
             (q::poll-quota fp-state q::*next-check*)
             (let ((before (settled-heap-bytes)))
               (dotimes (i 128) (q::poll-quota fp-state q::*next-check*))
               (- (settled-heap-bytes) before))))
      (let ((bytes (poll-bytes)))
        (check (format nil "128 missing quota file polls allocate ~D B" bytes)
          (and (equal q::*snapshot-message* "Awaiting status.json") (zerop bytes))))
      (with-open-file (out path :direction :output :if-exists :error)
        ;; Leave most of a minute until the next visible clock change.
        (format out "{\"schema_version\":1,\"providers\":[{\"id\":\"claude\",\"items\":[
          {\"key\":\"lamp\",\"label\":\"Lamp\",\"kind\":\"percent\",\"available\":true,
           \"remaining_pct\":42,\"resets_at\":~D}]}]}" (+ (q::unix-now) 3655)))
      (q::poll-quota fp-state q::*next-check*)
      (check "AI Quota notices a late collector even with its window closed"
        (and (equal q::*snapshot-message* "Collector snapshot")
             (= 42 (q:remaining-percent (first (q:quota-providers))))))
      (let ((bytes (poll-bytes)))
        (check (format nil "128 unchanged quota file polls allocate ~D B" bytes)
          (zerop bytes)))
      (delete-file path)
      (q::poll-quota fp-state q::*next-check*)
      (check "AI Quota notices collector removal"
        (equal q::*snapshot-message* "Awaiting status.json")))))

;;; ---------------------------------------------------------------------------
;;; Runner
;;; ---------------------------------------------------------------------------

(ensure-directories-exist "build/")
(with-checks ("Wave 3A Perf Apps")
  ;; Unix socket names include the parent path. Keep the fixture independent of checkout depth.
  (with-temp-dir (dir "perf-apps-")
    (test-file-browser dir)
    (test-workbench dir)
    (test-agentic)
    (test-image-studio)
    (test-process-inspector)
    (test-gbc-studio dir)
    (test-chroma)
    (test-side2)
    (test-bridges-and-pollers dir)))
(format t "~&Wave 3A Perf Apps checks passed.~%")
