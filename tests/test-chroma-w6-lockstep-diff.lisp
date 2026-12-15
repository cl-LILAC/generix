;;;; Standalone test suite for Wave 6 Track 4:
;;;;   - CHROMA-DIFF-ROM-VS-SOURCE (isolated compilation + lockstep diff + temp cleanup)
;;;;   - UI-CHROMA-LOCKSTEP-VIEW (30F/60F/120F/240F presets, SNAP BASE, RUN DIFF,
;;;;     DIFF LIFTED, color-coded verdict banner, CPU/WRAM diff tables, 0-B idle gate)
;;;;   - MCP tools `chroma_patch_rom` & `chroma_verify_lift` (40 total MCP tools)
;;;;
;;;;   HOME=/tmp/generix-test-chroma-w6-lockstep sbcl --noinform --non-interactive \
;;;;     --load tests/test-chroma-w6-lockstep-diff.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w6-lockstep")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w6-ls-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w6-ls-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w6-ls-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w6-ls-test-root*))
(asdf:load-system :generix/chroma)

;; Standalone compatibility before generix.asd wires lockstep-view.lisp
(let ((sym (find-symbol "CHROMA-DIFF-ROM-VS-SOURCE" :generix.chroma)))
  (unless (and sym (fboundp sym))
    (load (merge-pathnames "apps/chroma/lockstep-view.lisp" cl-user::*chroma-w6-ls-test-root*))))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w6-lockstep-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc  #:generix.gbc-studio)
                    (#:ui   #:generix.ui)
                    (#:cvs  #:generix.canvas)
                    (#:th   #:generix.theme)
                    (#:json #:generix.json)))
(in-package #:generix.chroma-w6-lockstep-tests)

(setf *failure-limit* nil)

(defmacro check (label form)
  `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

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

(defun %click-node-local (node lx ly)
  (ui:ui-handle-pointer node :press
                        (+ (ui:ui-x node) lx)
                        (+ (ui:ui-y node) ly)
                        272 0))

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

(defun %mutate-first-bg-palette-byte (src)
  "Flip one hex byte inside the BgPalettes defdata section of lifted CHROMA source SRC."
  (let* ((ppos (or (search "BgPalettes" src) (search "(defdata " src)))
         (dbpos (and ppos (search "(db #x" src :start2 ppos))))
    (unless dbpos
      (error "Could not find (db #x..) in lifted source to mutate."))
    (let* ((hex-start (+ dbpos 6))
           (orig-hex (subseq src hex-start (+ hex-start 2)))
           (orig-val (parse-integer orig-hex :radix 16))
           (mut-val (logxor orig-val #x1F))
           (mut-hex (format nil "~2,'0X" mut-val)))
      (concatenate 'string
                   (subseq src 0 hex-start)
                   mut-hex
                   (subseq src (+ hex-start 2))))))

;;; ---------------------------------------------------------------------------
;;; Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w6-lockstep-diff")
  ;; -------------------------------------------------------------------------
  ;; 1. Exports
  ;; -------------------------------------------------------------------------
  (check "All Wave 6 Track 4 symbols are exported and defined"
         (and (fboundp 'chroma-diff-rom-vs-source)
              (find-class 'ui-chroma-lockstep-view nil)
              (fboundp 'register-chroma-hack-mcp-tools)
              (fboundp 'unregister-chroma-hack-mcp-tools)))

  ;; -------------------------------------------------------------------------
  ;; 2. CHROMA-DIFF-ROM-VS-SOURCE (identical + mutated + state isolation)
  ;; -------------------------------------------------------------------------
  (let* ((demo-prog (chroma-demo))
         (demo-rom (program-rom-octets demo-prog))
         (demo-sym (program-symbol-table demo-prog))
         (sentinel-prog demo-prog)
         (*active-chroma-program* sentinel-prog)
         (m (gbc:make-gbc-machine :model :cgb-e :backend :auto)))
    (unwind-protect
         (progn
           (gbc:gbc-load-rom-octets m demo-rom :title "CHROMADEMO")
           (setf (gbc:gbc-symbol-table m) demo-sym)
           (let* ((zero-cdl (make-array (length demo-rom) :element-type '(unsigned-byte 8) :initial-element 0))
                  (lifted-src (gbc:lift-rom-to-chroma demo-rom zero-cdl
                                                      :program-name "diff-lifted-demo"
                                                      :symbol-table demo-sym
                                                      :stage 2))
                  (mutated-src (%mutate-first-bg-palette-byte lifted-src))
                  (diff-eq (chroma-diff-rom-vs-source m lifted-src :frames 95))
                  (diff-mut (chroma-diff-rom-vs-source m mutated-src :frames 95)))
             (check "chroma-diff-rom-vs-source preserves *active-chroma-program* without clobbering"
                    (eq *active-chroma-program* sentinel-prog))

             (check "chroma-diff-rom-vs-source reports IDENTICAL (0 diffs) for lifted CHROMA source"
                    (and (getf diff-eq :equal-p)
                         (getf diff-eq :framebuffer-equal-p)
                         (null (getf diff-eq :first-diff-frame))
                         (null (getf diff-eq :cpu-diffs))
                         (zerop (getf diff-eq :wram-diff-count))
                         (zerop (getf diff-eq :rom-diff-count))))

             (check "chroma-diff-rom-vs-source detects intentionally mutated CHROMA source"
                    (and (>= (getf diff-mut :rom-diff-count) 1)
                         (if (eq (getf diff-mut :backend) :sameboy)
                             (and (not (getf diff-mut :equal-p))
                                  (not (getf diff-mut :framebuffer-equal-p))
                                  (not (null (getf diff-mut :first-diff-frame))))
                             t)))))
      (ignore-errors (gbc:gbc-close m)))

    ;; -----------------------------------------------------------------------
    ;; 3. UI-CHROMA-LOCKSTEP-VIEW: presets, SNAP BASE, RUN DIFF, DIFF LIFTED & 0-B idle
    ;; -----------------------------------------------------------------------
    (let* ((mock (gbc:make-mock-gbc-machine))
           (root (make-instance 'ui:ui-root))
           (view (make-instance 'ui-chroma-lockstep-view
                                :app nil
                                :machine mock
                                :frames 60))
           (canvas (cvs:make-rgba-canvas 540 300))
           (theme (th:active-theme)))
      (unwind-protect
           (progn
             (gbc:gbc-load-rom-octets mock demo-rom :title "CHROMADEMO")
             (setf (gbc:gbc-symbol-table mock) demo-sym)
             (ui:ui-attach root view)
             (ui:ui-layout root 0 0 540 300)
             (ui:ui-render root canvas theme root)

             (check "ui-chroma-lockstep-view lays out cleanly with real ui-root and renders Motif pixels"
                    (and (typep view 'ui:ui-node)
                         (= (ui:ui-w view) 540)
                         (= (ui:ui-h view) 300)
                         (eq (generix.chroma::lockstep-view-verdict view) :idle)
                         (%canvas-non-uniform-p canvas)))

             ;; Click frame presets: 30F (idx 0) and 120F (idx 2)
             (multiple-value-bind (px py pw ph) (generix.chroma::%lockstep-preset-rect view 0)
               (%click-node-local view (+ px (floor pw 2)) (+ py (floor ph 2))))
             (let ((f30 (generix.chroma::lockstep-view-frames view)))
               (multiple-value-bind (px py pw ph) (generix.chroma::%lockstep-preset-rect view 2)
                 (%click-node-local view (+ px (floor pw 2)) (+ py (floor ph 2))))
               (let ((f120 (generix.chroma::lockstep-view-frames view)))
                 ;; Keep 120F horizon so SameBoy clears the CGB boot ROM and executes $0150
                 (check "Clicking 30F/120F frame preset buttons updates lockstep horizon"
                        (and (= f30 30) (= f120 120)
                             (= (generix.chroma::lockstep-view-frames view) 120)))))

             ;; Click SNAP BASE (action idx 0) -> patch 1 ROM byte -> Click RUN DIFF (action idx 1)
             (multiple-value-bind (bx by bw bh) (generix.chroma::%lockstep-action-rect view 0)
               (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
             (check "SNAP BASE captures baseline ROM snapshot"
                    (and (generix.chroma::lockstep-view-baseline-rom view)
                         (= (length (generix.chroma::lockstep-view-baseline-rom view))
                            (length demo-rom))))

             ;; Patch $0150 (Start: DI) -> $C9 (RET) so execution diverges immediately on SameBoy (1 B diff)
             (let* ((orig-b (aref (gbc:gbc-read-region mock :rom #x0150 1) 0))
                    (mut-buf (make-array 1 :element-type '(unsigned-byte 8)
                                           :initial-element (if (= orig-b #xC9) #x76 #xC9))))
               (gbc:gbc-write-region mock :rom #x0150 mut-buf)
               (multiple-value-bind (bx by bw bh) (generix.chroma::%lockstep-action-rect view 1)
                 (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
               (ui:ui-render root canvas theme root)
               (check "SNAP BASE -> patch -> RUN DIFF detects divergence and shows DIVERGED verdict"
                      (and (eq (generix.chroma::lockstep-view-verdict view) :diverged)
                           (search "DIVERGED" (generix.chroma::%ls-cached-verdict-str view))
                           (= (getf (generix.chroma::lockstep-view-last-diff view) :rom-diff-count) 1)))

               ;; Restore original byte so DIFF LIFTED verifies IDENTICAL
               (setf (aref mut-buf 0) orig-b)
               (gbc:gbc-write-region mock :rom #x0150 mut-buf))

             ;; Click DIFF LIFTED (action idx 2) -> proves IDENTICAL
             (multiple-value-bind (bx by bw bh) (generix.chroma::%lockstep-action-rect view 2)
               (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
             (ui:ui-render root canvas theme root)
             (check "DIFF LIFTED lifts at Stage 2, re-assembles, and proves IDENTICAL"
                    (and (eq (generix.chroma::lockstep-view-verdict view) :identical)
                         (search "IDENTICAL" (generix.chroma::%ls-cached-verdict-str view))
                         (getf (generix.chroma::lockstep-view-last-diff view) :equal-p)
                         (zerop (getf (generix.chroma::lockstep-view-last-diff view) :rom-diff-count))))

             ;; Strictly 0-B Idle Allocation Gate
             (let* ((spkg (find-package :generix.session))
                    (pollers-sym (and spkg (find-symbol "*SESSION-STEP-POLLERS*" spkg)))
                    (pollers (and pollers-sym (boundp pollers-sym) (symbol-value pollers-sym)))
                    (has-ls-poller (find-if (lambda (p)
                                              (search "LOCKSTEP" (string-upcase (princ-to-string (car p)))))
                                            pollers))
                    (paints0 (ui:ui-paint-count root))
                    (layouts0 (ui:ui-layout-count root)))
               (sb-ext:gc :full t)
               (let ((b0 (sb-ext:get-bytes-consed)))
                 ;; Idle widget has no pollers and requires zero work between user events
                 (dotimes (i 4096)
                   (declare (ignore i))
                   (generix.chroma::lockstep-view-verdict view)
                   (generix.chroma::%ls-cached-verdict-str view))
                 (let ((idle-bytes (- (sb-ext:get-bytes-consed) b0)))
                   (check (format nil "ui-chroma-lockstep-view 0-B idle gate (4096 checks = ~D B, 0 pollers)" idle-bytes)
                          (and (null has-ls-poller)
                               (zerop idle-bytes)
                               (= paints0 (ui:ui-paint-count root))
                               (= layouts0 (ui:ui-layout-count root))))))))
        (ignore-errors (cvs:destroy-rgba-canvas canvas))
        (ignore-errors (gbc:gbc-close mock))))

    ;; -----------------------------------------------------------------------
    ;; 4. MCP Tools: chroma_patch_rom & chroma_verify_lift (40 total tools!)
    ;; -----------------------------------------------------------------------
    (register-chroma-hack-mcp-tools)
    (let* ((defs (gbc:gbc-mcp-tool-definitions))
           (total-before (length defs))
           (names (map 'list (lambda (d) (gethash "name" d)) defs)))
      (check (format nil "register-chroma-hack-mcp-tools exposes chroma_patch_rom & chroma_verify_lift (total = ~D)" total-before)
             (and (>= total-before 40)
                  (not (null (member "chroma_patch_rom" names :test #'string=)))
                  (not (null (member "chroma_verify_lift" names :test #'string=)))))

    (with-temp-dir (tmp "chroma-w6-mcp-")
      (let* ((ips-path (namestring (merge-pathnames "hack.ips" tmp)))
             (m (gbc:make-mock-gbc-machine)))
        (unwind-protect
             (progn
               (gbc:gbc-load-rom-octets m demo-rom :title "CHROMADEMO")
               (setf (gbc:gbc-symbol-table m) demo-sym)
               (let* ((srv (make-instance 'gbc:gbc-mcp-server :machine m))
                      (orig-bytes (gbc:gbc-read-region m :rom #x0150 2))
                      ;; 1. chroma_verify_lift (Stage 2 + 30F lockstep + include_source)
                      (r-ver (%mcp-call-tool srv 1 "chroma_verify_lift"
                                             "stage" 2
                                             "lockstep_frames" 30
                                             "include_source" t))
                      (res-ver (gethash "result" r-ver))
                      (sc-ver (and res-ver (gethash "structuredContent" res-ver)))
                      ;; 2. chroma_patch_rom (SM83 Lisp + IPS export)
                      (r-pat (%mcp-call-tool srv 2 "chroma_patch_rom"
                                             "address" "$0150"
                                             "patch" "(nop) (nop)"
                                             "label" "nop-start"
                                             "export_ips_path" ips-path))
                      (res-pat (gethash "result" r-pat))
                      (sc-pat (and res-pat (gethash "structuredContent" res-pat)))
                      (patched-now (gbc:gbc-read-region m :rom #x0150 2))
                      ;; 3. chroma_patch_rom (revert_all)
                      (r-rev (%mcp-call-tool srv 3 "chroma_patch_rom"
                                             "revert_all" t))
                      (res-rev (gethash "result" r-rev))
                      (sc-rev (and res-rev (gethash "structuredContent" res-rev)))
                      (reverted-now (gbc:gbc-read-region m :rom #x0150 2)))
                 (check "MCP chroma_verify_lift proves Stage-2 1:1 round-trip & lockstep equality"
                        (and res-ver
                             (eq (gethash "isError" res-ver) :false)
                             sc-ver
                             (eq (gethash "equal" sc-ver) t)
                             (= (gethash "diff_count" sc-ver) 0)
                             (= (gethash "stage" sc-ver) 2)
                             (eq (gethash "lockstep_equal" sc-ver) t)
                             (stringp (gethash "source" sc-ver))
                             (search "Stage-2" (gethash "source" sc-ver))))
                 (check "MCP chroma_patch_rom applies live SM83 patch & exports standard IPS file"
                        (and res-pat
                             (eq (gethash "isError" res-pat) :false)
                             sc-pat
                             (eq (gethash "patched" sc-pat) t)
                             (= (gethash "byte_count" sc-pat) 2)
                             (= (aref patched-now 0) #x00)
                             (= (aref patched-now 1) #x00)
                             (probe-file ips-path)))
                 (check "MCP chroma_patch_rom revert_all restores original ROM bytes cleanly"
                        (and res-rev
                             (eq (gethash "isError" res-rev) :false)
                             sc-rev
                             (eq (gethash "reverted" sc-rev) t)
                             (equalp reverted-now orig-bytes)))))
          (ignore-errors (gbc:gbc-close m)))))

    (unregister-chroma-hack-mcp-tools)
    (let* ((defs (gbc:gbc-mcp-tool-definitions))
           (names (map 'list (lambda (d) (gethash "name" d)) defs)))
      (check "unregister-chroma-hack-mcp-tools removes both Wave 6 MCP tools cleanly"
             (and (= (length defs) (- total-before 2))
                  (null (member "chroma_patch_rom" names :test #'string=))
                  (null (member "chroma_verify_lift" names :test #'string=)))))
    (register-chroma-hack-mcp-tools))))
