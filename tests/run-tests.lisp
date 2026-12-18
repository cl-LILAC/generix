(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.tests
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal #:generix.tier1))

(in-package #:generix.tests)

(defvar *passed* 0)
(defvar *failed* 0)

(defmacro check (label form)
  `(handler-case
       (if ,form
           (progn
             (incf *passed*)
             (format t "  [PASS] ~A~%" ,label))
           (progn
             (incf *failed*)
             (format t "  [FAIL] ~A (returned NIL)~%" ,label)))
     (error (c)
       (incf *failed*)
       (format t "  [FAIL] ~A (error: ~A)~%" ,label c))))

;;; Sample presentation subtype & commands for discovery testing
(define-presentation-type terminal-window (desktop-window)
  "A foreign or native terminal emulator window.")

(define-command focus-window ((win desktop-window))
    (:keybinding "Super-f")
  "Focus the given desktop window."
  (list :focused win))

(define-command inspect-anything ((obj presentation-object))
    (:keybinding "Super-?")
  "Open the live inspector on any desktop presentation object."
  (list :inspected obj))

(defun run-all-tests ()
  (format t "~%=== 1. Protocol, Presentation & Command Discovery ===~%")
  (multiple-value-bind (ok missing)
      (protocol-compliance-report 'display-backend 'c-hal-backend)
    (check "display-backend protocol registered" (not (null (find-protocol 'display-backend))))
    (check "c-hal-backend is 100% protocol-compliant" (and ok (null missing))))
  (check "presentation subtype inheritance works"
         (and (presentation-subtypep 'terminal-window 'desktop-window)
              (presentation-subtypep 'terminal-window 'presentation-object)
              (not (presentation-subtypep 'desktop-output 'desktop-window))))
  (let* ((cmds (find-commands-for-type 'terminal-window))
         (names (mapcar #'command-name cmds)))
    (check "context discovery finds supertype commands for terminal-window"
           (and (member 'focus-window names)
                (member 'inspect-anything names))))
  (check "invoke-command executes typed command"
         (equal (invoke-command 'focus-window :win-1) '(:focused :win-1)))

  (format t "~%=== 2. C11 HAL ABI, Event Ring & String Arena ===~%")
  (load-hal-library "build/libhal_mock.so")
  (let ((layout (verify-hal-abi)))
    (check "C11 HAL ABI version & struct sizes verified"
           (and (= (generix.hal::hal-layout-abi-version layout) 1)
                (= (generix.hal::hal-layout-event-size layout) 64)
                (= (generix.hal::hal-layout-op-size layout) 64))))

  (let* ((backend (make-c-hal-backend :headless-p t :width 1920 :height 1080 :refresh-hz 200))
         (engine (make-tier1-engine backend)))
    (unwind-protect
         (progn
           (backend-set-emergency-chord backend #x05 111) ;; Ctrl+Alt+Del-like chord
           (backend-start backend)
           (backend-wait-events backend 200)
           (engine-tick engine)
           (check "initial EV-OUTPUT-ADDED decoded (1920x1080)"
                  (and (/= (engine-output-id engine) +hal-handle-null+)
                       (= (engine-output-width engine) 1920)
                       (= (engine-output-height engine) 1080)))

           (let ((sample (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(1 0 255))))
             (check "Mock clipboard keeps the accepted source through failed writes"
                    (and (copy-clipboard-text backend "first")
                         (minusp (backend-clipboard-set-data backend "" sample))
                         (equal "first" (backend-clipboard-get backend))
                         (= 3 (backend-clipboard-set-data backend "image/png" sample))
                         (null (backend-clipboard-get backend))
                         (not (copy-clipboard-text backend (make-string 65536 :initial-element #\x)))
                         (equalp sample (backend-clipboard-get-data backend "image/png"))
                         (copy-clipboard-text backend "next")
                         (null (backend-clipboard-get-data backend "image/png"))))
             (replace sample '(65 255 66))
             (sb-sys:with-pinned-objects (sample)
               (generix.hal::%hal-clipboard-set-text (generix.hal::c-hal-backend-ctx backend)
                                                     (sb-sys:vector-sap sample) (length sample)))
             (check "Foreign text with a malformed byte stays visible on paste"
                    (equal (format nil "A~CB" (code-char #xfffd)) (backend-clipboard-get backend))))

           ;; Inject two mock Wayland surfaces using C ring-backed string arena
           (let ((s1 (hal-mock-inject-surface-map backend "foot" "Terminal — SBCL" 800 600))
                 (s2 (hal-mock-inject-surface-map backend "firefox" "Symbolics Genera Docs" 1280 900)))
             (engine-tick engine)
             (check "two foreign surfaces mapped with UTF-8 string arena decode"
                    (and (= (engine-surface-count engine) 2)
                         (= (surface-entry-id (engine-surface-at engine 0)) s1)
                         (string= (surface-entry-app-id (engine-surface-at engine 0)) "foot")
                         (string= (surface-entry-title (engine-surface-at engine 0)) "Terminal — SBCL")
                         (= (surface-entry-id (engine-surface-at engine 1)) s2)
                         (string= (surface-entry-app-id (engine-surface-at engine 1)) "firefox")
                         (string= (surface-entry-title (engine-surface-at engine 1)) "Symbolics Genera Docs")))
             ;; 1 clear + 2 * (1 frame rect + 1 foreign surface) = 5 draw ops
             (check "double-buffered frame packet received by C Tier 0 (5 ops)"
                    (= (hal-mock-get-last-op-count backend) 5)))

           (format t "~%=== 3. Tier 1 Zero-GC-Consing & SBCL Arena Proof ===~%")
           ;; Warm up caches/ICs
           (dotimes (i 5) (engine-tick engine))
           (let ((max-gc-bytes 0)
                 (total-gc-bytes 0)
                 (min-arena-bytes most-positive-fixnum))
             (dotimes (i 100)
               (let ((gc-b (engine-tick engine))
                     (ar-b (engine-last-arena-bytes engine)))
                 (incf total-gc-bytes gc-b)
                 (when (> gc-b max-gc-bytes) (setf max-gc-bytes gc-b))
                 (when (< ar-b min-arena-bytes) (setf min-arena-bytes ar-b))))
             (format t "  [INFO] 100 frames: total GC bytes=~D, max/frame=~D, arena bytes/frame=~D~%"
                     total-gc-bytes max-gc-bytes min-arena-bytes)
             (check "per-frame scratch actually allocates in SBCL arena (> 0 bytes)"
                    (> min-arena-bytes 0))
             (check "ZERO GC-heap bytes consed across 100 steady-state frames"
                    (= total-gc-bytes 0))
             (check "SBCL arena rewinds cleanly to 0 bytes"
                    (= (sb-vm:arena-bytes-used (engine-arena engine)) 0))
             (check "zero leaked pointers from GC heap into arena"
                    (null (sb-vm:c-find-heap->arena (engine-arena engine)))))

           (format t "~%=== 4. Tier 0 Scanout GC-Immunity Proof ===~%")
           (let ((scan0 (hal-mock-get-scanout-count backend)))
             (dotimes (i 5)
               (sb-ext:gc :full t)
               (sleep 0.015))
             (let ((scan1 (hal-mock-get-scanout-count backend)))
               (format t "  [INFO] Tier 0 scanouts during 5 full GCs: ~D -> ~D (+~D)~%"
                       scan0 scan1 (- scan1 scan0))
               (check "Tier 0 non-Lisp scanout thread kept ticking across full SBCL GCs"
                      (>= (- scan1 scan0) 5))))

           (format t "~%=== 5. Guarded Hook Circuit Breaker & Emergency Reset ===~%")
           (let* ((hook (engine-layout-hook engine))
                  (observed-fault nil)
                  (*fault-observer* (lambda (h c) (setf observed-fault (cons (guarded-hook-name h) c)))))
             ;; Live-redefine layout hook with a buggy function
             (update-guarded-hook hook
                                  (lambda (eng fbuf)
                                    (declare (ignore eng fbuf))
                                    (error "Simulated typo in live-redefined layout")))
             (engine-tick engine)
             (check "circuit breaker tripped & captured condition without crashing frame"
                    (and (guarded-hook-tripped-p hook)
                         (= (guarded-hook-fault-count hook) 1)
                         (typep (guarded-hook-last-condition hook) 'error)
                         (search "Simulated typo" (guarded-hook-last-condition-message hook))
                         (eq (car observed-fault) :layout-frame)))
             (check "zero arena leaks even after mid-arena hook crash"
                    (null (sb-vm:c-find-heap->arena (engine-arena engine))))
             (check "automatic rollback to last-good layout still emitted all 5 draw ops"
                    (= (hal-mock-get-last-op-count backend) 5))
             ;; Verify Tier 0 hardware emergency chord intercepts and resets hook
             (hal-mock-inject-key backend 111 #xFFFF #x05 +hal-key-pressed+)
             (engine-tick engine)
             (check "Tier 0 emergency chord triggered reset & cleared tripped state"
                    (and (engine-emergency-triggered-p engine)
                         (not (guarded-hook-tripped-p hook))))))
      (destroy-tier1-engine engine)
      (destroy-c-hal-backend backend)))

  (format t "~%=== Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-all-tests)
