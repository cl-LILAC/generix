;;;; Standalone test suite for Wave 3 Track 3:
;;;;   - Code/Data Logger (CDL) SameBoy FFI & mock fallback
;;;;   - Stage-1 Deterministic CDL-Guided ROM -> CHROMA Layer 1 Disassembler
;;;;   - Bit-for-bit identical re-assembly verification (EQUALP)
;;;;   - Differential Lockstep Verifier (GBC-LOCKSTEP-DIFF)
;;;;   - MCP tools `gbc_cdl_export_chroma` & `gbc_lockstep_diff`
;;;;
;;;;   HOME=/tmp/generix-test-gbc-cdl sbcl --noinform --non-interactive \
;;;;     --load tests/test-gbc-cdl.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller)) caller "/tmp/generix-test-gbc-cdl")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*gbc-cdl-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*gbc-cdl-test-root*)
(setf *default-pathname-defaults* cl-user::*gbc-cdl-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*gbc-cdl-test-root*))
(asdf:load-system :generix/chroma)

;; Standalone compatibility before generix.asd wires cdl-lifter.lisp
(unless (fboundp 'generix.gbc-studio:lift-rom-to-chroma)
  (load (merge-pathnames "apps/gbc-studio/cdl-lifter.lisp" cl-user::*gbc-cdl-test-root*)))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.gbc-cdl-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:chroma #:generix.chroma)
                    (#:json #:generix.json)))
(in-package #:generix.gbc-cdl-tests)

(setf *failure-limit* nil)

(defmacro check (label form)
  `(run-check ,label ,form))

(defun %find-chroma-sym-address (prog name)
  (let ((syms (chroma:program-symbols prog)))
    (let ((entry (or (gethash name syms)
                     (loop for k being the hash-keys of syms using (hash-value v)
                           when (string-equal k name) return v))))
      (and entry (chroma:csym-address entry)))))

(defun %eval-lifted-chroma-file (path builder-symbol-name)
  "Load a lifted CHROMA Lisp source file PATH and invoke BUILDER-SYMBOL-NAME in #:generix.chroma."
  (let ((*package* (find-package :generix.chroma)))
    (load path :verbose nil :print nil)
    (let ((sym (find-symbol (string-upcase builder-symbol-name) :generix.chroma)))
      (unless (and sym (fboundp sym))
        (error "Lifted builder ~A was not defined in #:generix.chroma" builder-symbol-name))
      (funcall sym))))

(defun %write-octets-file (path octets)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out))
  path)

(defun %build-synthetic-cdl-for-demo (rom)
  "Fallback synthetic CDL flags covering EntryPoint ($0100..$0103), VBlank ($0040..$0042),
and Start ($0150..$0170) when SameBoy CDL shared library is not available."
  (let ((flags (make-array (length rom) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for a from #x0040 to #x0042
          do (setf (aref flags a) (logior gbc:+cdl-flag-code+
                                          (if (= a #x0040) gbc:+cdl-flag-entry+ 0))))
    (loop for a from #x0100 to #x0103
          do (setf (aref flags a) (logior gbc:+cdl-flag-code+
                                          (if (= a #x0100) gbc:+cdl-flag-entry+ 0))))
    (loop for a from #x0150 below #x0170
          do (setf (aref flags a) (logior gbc:+cdl-flag-code+
                                          (if (= a #x0150) gbc:+cdl-flag-target+ 0))))
    flags))

(defun %mcp-call (server id method &optional params)
  (let* ((req (make-hash-table :test #'equal)))
    (setf (gethash "jsonrpc" req) "2.0"
          (gethash "id" req) id
          (gethash "method" req) method)
    (when params
      (setf (gethash "params" req) params))
    (let* ((line (gbc::%json-encode req))
           (resp-line (gbc:handle-mcp-json-line server line)))
      (and resp-line (json:parse-json resp-line)))))

(defun %mcp-call-tool (server id tool-name &rest arg-kvs)
  (let ((args (make-hash-table :test #'equal))
        (params (make-hash-table :test #'equal)))
    (loop for (k v) on arg-kvs by #'cddr
          do (setf (gethash k args) v))
    (setf (gethash "name" params) tool-name
          (gethash "arguments" params) args)
    (%mcp-call server id "tools/call" params)))

(with-checks ("gbc-cdl")
  ;; -------------------------------------------------------------------------
  ;; 1. Exported constants & symbols
  ;; -------------------------------------------------------------------------
  (check "CDL flag constants match Wave 3 contract bitmasks"
         (and (= gbc:+cdl-flag-code+        #x01)
              (= gbc:+cdl-flag-data+        #x02)
              (= gbc:+cdl-flag-target+      #x04)
              (= gbc:+cdl-flag-entry+       #x08)
              (= gbc:+cdl-flag-bank-switch+ #x10)))

  (check "All Wave 3 Track 3 functions are fboundp"
         (every #'fboundp
                '(gbc:gbc-cdl-start
                  gbc:gbc-cdl-stop
                  gbc:gbc-cdl-reset
                  gbc:gbc-cdl-active-p
                  gbc:gbc-cdl-snapshot
                  gbc:gbc-cdl-stats
                  gbc:lift-rom-to-chroma
                  gbc:write-lifted-chroma-file
                  gbc:gbc-lockstep-diff
                  gbc:register-gbc-cdl-mcp-tools
                  gbc:unregister-gbc-cdl-mcp-tools)))

  ;; -------------------------------------------------------------------------
  ;; 2. Mock GBC machine CDL lifecycle
  ;; -------------------------------------------------------------------------
  (let ((mock (gbc:make-mock-gbc-machine)))
    (unwind-protect
         (progn
           (check "mock CDL starts inactive"
                  (not (gbc:gbc-cdl-active-p mock)))
           (check "mock gbc-cdl-start activates CDL"
                  (and (gbc:gbc-cdl-start mock)
                       (gbc:gbc-cdl-active-p mock)))
           (gbc:gbc-step-instruction mock)
           (gbc:gbc-step-frame mock)
           (let* ((snap (gbc:gbc-cdl-snapshot mock))
                  (stats (gbc:gbc-cdl-stats mock)))
             (check "mock CDL snapshot records executed code bytes"
                    (and (typep snap '(simple-array (unsigned-byte 8) (*)))
                         (plusp (length snap))
                         (plusp (getf stats :code-bytes))
                         (plusp (getf stats :entry-bytes)))))
           (gbc:gbc-cdl-reset mock)
           (check "mock gbc-cdl-reset zeroes collected flags"
                  (zerop (getf (gbc:gbc-cdl-stats mock) :code-bytes)))
           (gbc:gbc-cdl-stop mock)
           (check "mock gbc-cdl-stop deactivates CDL"
                  (not (gbc:gbc-cdl-active-p mock))))
      (gbc:gbc-close mock)))

  ;; -------------------------------------------------------------------------
  ;; 3. Live SameBoy CDL recording + Stage-1 lifting + bit-for-bit EQUALP
  ;; -------------------------------------------------------------------------
  (let* ((demo-prog (chroma:chroma-demo))
         (orig-rom (chroma:program-rom-octets demo-prog))
         (orig-sym (chroma:program-symbol-table demo-prog))
         (live-cdl nil)
         (sameboy-cdl-p (and (gbc:sameboy-available-p)
                             (gbc::%cdl-foreign-available-p))))
    (check "chroma-demo compiles cleanly to >= 32 KiB ROM"
           (and (typep orig-rom '(simple-array (unsigned-byte 8) (*)))
                (>= (length orig-rom) 32768)))

    (if sameboy-cdl-p
        (let ((m (gbc:make-gbc-machine :model :cgb-e :backend :sameboy)))
          (unwind-protect
               (progn
                 (gbc:gbc-load-rom-octets m orig-rom :title "CHROMADEMO")
                 (check "SameBoy CDL initially inactive"
                        (not (gbc:gbc-cdl-active-p m)))
                 (check "SameBoy gbc-cdl-start enables CDL"
                        (and (gbc:gbc-cdl-start m)
                             (gbc:gbc-cdl-active-p m)))
                 ;; Step >= 95 frames so CGB boot ROM finishes (~30 frames) and game loop executes
                 (gbc:gbc-step-frames m 85)
                 (setf (gbc:gbc-key-mask m) (logior gbc:+gbc-key-right+ gbc:+gbc-key-a+))
                 (gbc:gbc-step-frames m 15)
                 (setf (gbc:gbc-key-mask m) 0)
                 (gbc:gbc-step-frames m 5)
                 (setf live-cdl (gbc:gbc-cdl-snapshot m))
                 (let ((stats (gbc:gbc-cdl-stats live-cdl)))
                   (check "SameBoy CDL snapshot matches ROM size and records CODE + DATA + ENTRY + TARGET"
                          (and (= (length live-cdl) (length orig-rom))
                               (= (getf stats :rom-bytes) (length orig-rom))
                               (> (getf stats :code-bytes) 20)
                               (> (getf stats :data-bytes) 0)
                               (> (getf stats :entry-bytes) 0)
                               (> (getf stats :target-bytes) 0)
                               (> (getf stats :coverage-pct) 0.0d0))))
                 (gbc:gbc-cdl-stop m)
                 (check "SameBoy gbc-cdl-stop disables CDL and preserves snapshot"
                        (and (not (gbc:gbc-cdl-active-p m))
                             (= (length (gbc:gbc-cdl-snapshot m)) (length orig-rom))))
                 (gbc:gbc-cdl-reset m)
                 (check "SameBoy gbc-cdl-reset clears CDL flags to 0"
                        (zerop (getf (gbc:gbc-cdl-stats m) :code-bytes))))
            (gbc:gbc-close m)))
        (format t "~&[INFO] SameBoy CDL foreign symbol unavailable; using synthetic CDL for lifting test.~%"))

    (let ((cdl-for-lift (or live-cdl (%build-synthetic-cdl-for-demo orig-rom))))
      (with-temp-dir (tmp "gbc-cdl-")
        (let* ((lifted-path (merge-pathnames "lifted-chromademo.lisp" tmp))
               (lifted-src (gbc:lift-rom-to-chroma orig-rom cdl-for-lift
                                                   :program-name "lifted-chromademo-test"
                                                   :symbol-table orig-sym)))
          (check "lift-rom-to-chroma emits defchroma-program with defproc/defdata & SM83 forms"
                 (and (stringp lifted-src)
                      (search "(defchroma-program lifted-chromademo-test" lifted-src)
                      (search "(defproc " lifted-src)
                      (search "(defdata " lifted-src)
                      (search "(nop)" lifted-src)
                      (search "(jp " lifted-src)))

          (multiple-value-bind (written-path written-src)
              (gbc:write-lifted-chroma-file lifted-path orig-rom cdl-for-lift
                                            :program-name "lifted-chromademo-test"
                                            :symbol-table orig-sym)
            (check "write-lifted-chroma-file writes exact lifted source to disk"
                   (and (probe-file written-path)
                        (string= written-src lifted-src))))

          (let* ((reassembled-prog (%eval-lifted-chroma-file lifted-path "lifted-chromademo-test"))
                 (reassembled-rom (chroma:program-rom-octets reassembled-prog)))
            (check "Re-assembled lifted CHROMA ROM is BIT-FOR-BIT EQUALP to original ROM"
                   (and (= (length reassembled-rom) (length orig-rom))
                        (equalp reassembled-rom orig-rom)))

            ;; Multi-bank 64 KiB round-trip preservation check (including empty tail bank 3)
            (let* ((rom64 (make-array 65536 :element-type '(unsigned-byte 8) :initial-element #xFF))
                   (cdl64 (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)))
              (replace rom64 orig-rom :end1 (length orig-rom) :end2 (length orig-rom))
              (replace cdl64 cdl-for-lift :end1 (length cdl-for-lift) :end2 (length cdl-for-lift))
              ;; Patch ROM size code ($0148) to 1 (64 KiB) and recompute header/global checksums
              (setf (aref rom64 #x0148) #x01
                    (aref rom64 #x014D) (chroma:compute-header-checksum rom64))
              (let ((gsum (chroma:compute-global-checksum rom64)))
                (setf (aref rom64 #x014E) (ldb (byte 8 8) gsum)
                      (aref rom64 #x014F) (ldb (byte 8 0) gsum)))
              (let* ((p64 (merge-pathnames "lifted-64k.lisp" tmp)))
                (gbc:write-lifted-chroma-file p64 rom64 cdl64 :program-name "lifted-64k-test")
                (let* ((re64-prog (%eval-lifted-chroma-file p64 "lifted-64k-test"))
                       (re64-rom (chroma:program-rom-octets re64-prog)))
                  (check "64 KiB multi-bank ROM with empty tail bank lifts and re-assembles BIT-FOR-BIT EQUALP"
                         (and (= (length re64-rom) 65536)
                              (equalp re64-rom rom64))))))

            ;; -----------------------------------------------------------------
            ;; 4. Lockstep Differential Verifier (GBC-LOCKSTEP-DIFF)
            ;; -----------------------------------------------------------------
            (let ((diff-eq (gbc:gbc-lockstep-diff
                            orig-rom reassembled-rom
                            :frames 95
                            :input-schedule '((45 . (:right)) (65 . (:down :a))))))
              (check "gbc-lockstep-diff reports 0 diffs on identical original vs lifted ROM"
                     (and (getf diff-eq :equal-p)
                          (getf diff-eq :framebuffer-equal-p)
                          (null (getf diff-eq :first-diff-frame))
                          (null (getf diff-eq :cpu-diffs))
                          (zerop (getf diff-eq :wram-diff-count))
                          (zerop (getf diff-eq :rom-diff-count)))))

            ;; Deliberate 1-byte mutation in BgPalettes (outside header $0104..$014F so CGB boots!)
            (let* ((mut-rom (copy-seq orig-rom))
                   (pal-addr (or (%find-chroma-sym-address demo-prog "BgPalettes") #x0200)))
              (setf (aref mut-rom pal-addr) (logxor (aref mut-rom pal-addr) #x1F))
              (let ((diff-mut (gbc:gbc-lockstep-diff orig-rom mut-rom :frames 95)))
                (check "gbc-lockstep-diff detects deliberate 1-byte mutation"
                       (and (= (getf diff-mut :rom-diff-count) 1)
                            (if (eq (getf diff-mut :backend) :sameboy)
                                (and (not (getf diff-mut :equal-p))
                                     (not (getf diff-mut :framebuffer-equal-p))
                                     (not (null (getf diff-mut :first-diff-frame))))
                                t)))))

            ;; -----------------------------------------------------------------
            ;; 5. MCP Tools: gbc_cdl_export_chroma & gbc_lockstep_diff
            ;; -----------------------------------------------------------------
            (gbc:register-gbc-cdl-mcp-tools)
            (let* ((defs (gbc:gbc-mcp-tool-definitions))
                   (names (loop for d across defs collect (gethash "name" d))))
              (check "register-gbc-cdl-mcp-tools exposes gbc_cdl_export_chroma and gbc_lockstep_diff"
                     (and (member "gbc_cdl_export_chroma" names :test #'string=)
                          (member "gbc_lockstep_diff" names :test #'string=))))

            (let* ((rom-a-path (namestring (%write-octets-file (merge-pathnames "a.gbc" tmp) orig-rom)))
                   (rom-b-path (namestring (%write-octets-file (merge-pathnames "b.gbc" tmp) reassembled-rom)))
                   (mut-rom (copy-seq orig-rom))
                   (pal-addr (or (%find-chroma-sym-address demo-prog "BgPalettes") #x0200))
                   (rom-c-path (progn
                                 (setf (aref mut-rom pal-addr) (logxor (aref mut-rom pal-addr) #x1F))
                                 (namestring (%write-octets-file (merge-pathnames "c.gbc" tmp) mut-rom))))
                   (mcp-out-lisp (namestring (merge-pathnames "mcp-exported.lisp" tmp)))
                   (m (gbc:make-gbc-machine :model :cgb-e :backend :auto)))
              (unwind-protect
                   (progn
                     (gbc:gbc-load-rom-octets m orig-rom :title "CHROMADEMO")
                     (setf (gbc:gbc-symbol-table m) orig-sym)
                     (when (or (not (typep m 'gbc:sameboy-machine))
                               (gbc::%cdl-foreign-available-p))
                       (gbc:gbc-cdl-start m)
                       (gbc:gbc-step-frames m 5))
                     (let* ((srv (make-instance 'gbc:gbc-mcp-server :machine m))
                            (r-exp (%mcp-call-tool srv 1 "gbc_cdl_export_chroma"
                                                   "output_path" mcp-out-lisp
                                                   "program_name" "mcp-lifted-demo"))
                            (res-exp (gethash "result" r-exp))
                            (sc-exp (and res-exp (gethash "structuredContent" res-exp)))
                            (r-eq (%mcp-call-tool srv 2 "gbc_lockstep_diff"
                                                  "rom_a_path" rom-a-path
                                                  "rom_b_path" rom-b-path
                                                  "frames" 50))
                            (res-eq (gethash "result" r-eq))
                            (sc-eq (and res-eq (gethash "structuredContent" res-eq)))
                            (r-mut (%mcp-call-tool srv 3 "gbc_lockstep_diff"
                                                   "rom_a_path" rom-a-path
                                                   "rom_b_path" rom-c-path
                                                   "frames" 95))
                            (res-mut (gethash "result" r-mut))
                            (sc-mut (and res-mut (gethash "structuredContent" res-mut))))
                       (check "MCP gbc_cdl_export_chroma writes valid lifted CHROMA Lisp source"
                              (and res-exp
                                   (eq (gethash "isError" res-exp) :false)
                                   sc-exp
                                   (probe-file mcp-out-lisp)
                                   (stringp (gethash "source" sc-exp))
                                   (search "(defchroma-program mcp-lifted-demo" (gethash "source" sc-exp))))
                       (check "MCP gbc_lockstep_diff reports equal=true for identical ROM files"
                              (and res-eq
                                   (eq (gethash "isError" res-eq) :false)
                                   sc-eq
                                   (eq (gethash "equal" sc-eq) t)
                                   (= (gethash "rom_diff_count" sc-eq) 0)))
                       (check "MCP gbc_lockstep_diff catches 1-byte mutation over JSON-RPC"
                              (and res-mut
                                   (eq (gethash "isError" res-mut) :false)
                                   sc-mut
                                   (= (gethash "rom_diff_count" sc-mut) 1)
                                   (if (string= (gethash "backend" sc-mut) "sameboy")
                                       (eq (gethash "equal" sc-mut) :false)
                                       t)))))
                (gbc:gbc-close m)))

            (gbc:unregister-gbc-cdl-mcp-tools)
            (let* ((defs (gbc:gbc-mcp-tool-definitions))
                   (names (loop for d across defs collect (gethash "name" d))))
              (check "unregister-gbc-cdl-mcp-tools removes both CDL tools cleanly"
                     (and (not (member "gbc_cdl_export_chroma" names :test #'string=))
                          (not (member "gbc_lockstep_diff" names :test #'string=)))))
            (gbc:register-gbc-cdl-mcp-tools)))))))
