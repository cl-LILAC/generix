;;;; Signed registry transport. All filesystem and subprocess work runs on workers.
(in-package #:generix.epoch)

(defun enabled-registries (rows file)
  ;; lilac-ctl resolves --registry by exact name and rejects duplicates.
  (let ((names (make-hash-table :test #'equal)))
    (dolist (row rows)
      (let ((name (getf row :name)))
        (unless (and (stringp name) (plusp (length name))
                     (not (search ".." name))
                     (every (lambda (c) (or (alphanumericp c) (find c "._-"))) name))
          (error "Invalid registry name in registries.sexp"))
        (when (gethash name names)
          (error "Duplicate registry name ~S. Fix registries.sexp and refresh." name))
        (setf (gethash name names) t))))
  (or (loop for r in rows
            when (and (getf r :enabled t) (getf r :trusted-keys)
                      (member (getf r :kind) '(:herbarium :http :local-dir)))
              ;; The CLI's default search omits XDG_CONFIG_HOME. Keep the
              ;; resolved file with each choice for all subsequent CLI calls.
              collect (list* :epoch-config (sb-ext:native-namestring file) r))
      (error "No enabled registries with pinned signing keys")))

(defun registry-config-file (explicit xdg home &optional (probe #'probe-file))
  (if explicit
      (or (funcall probe (sb-ext:parse-native-namestring explicit))
          (error "Cannot find LILAC_REGISTRIES_CONFIG file ~A" explicit))
      (or (when xdg
            (funcall probe (merge-pathnames "lilac/registries.sexp"
                                            (uiop:ensure-directory-pathname xdg))))
          (funcall probe (merge-pathnames ".config/lilac/registries.sexp" home))
          (funcall probe #p"/etc/lilac/registries.sexp")
          (error "No registries configured. Set LILAC_REGISTRIES_CONFIG."))))

(defun herb-registries ()
  (let* ((file (registry-config-file (uiop:getenvp "LILAC_REGISTRIES_CONFIG")
                                     (uiop:getenvp "XDG_CONFIG_HOME") (user-homedir-pathname)))
         (spec (sm::%safe-read-cl-init-sexp (uiop:read-file-string file))))
    (enabled-registries (getf spec :registries) file)))

(defun registry-options (reg &optional (flag "--registry"))
  (let ((path (getf reg :epoch-config)))
    (unless (and (stringp path) (plusp (length path)))
      (error "Missing registry configuration path. Refresh Herbarium."))
    (list flag (getf reg :name) "--registries-config" path)))

(defun herb-command (argv &optional (timeout 20))
  (multiple-value-bind (out err code truncated)
      (async:run-bounded-command argv :timeout timeout)
    (when truncated (error "Registry response too large"))
    (unless (eql code 0)
      (let ((detail (format nil "~A ~A" out err)))
        (if (search "auth-required" detail :test #'char-equal)
            (error "Authorization required. Authenticate with LILAC and retry.")
            (error "~A failed (~A) ~A" (first argv) code detail))))
    out))

(defun %herb-expand-path (path)
  "Expand a leading ~/ in PATH against USER-HOMEDIR-PATHNAME."
  (cond
    ((not (stringp path)) path)
    ((and (>= (length path) 2) (string= path "~/" :end1 2))
     (namestring (merge-pathnames (subseq path 2) (user-homedir-pathname))))
    (t path)))

(defun herb-fetch (registry path)
  (let* ((raw-url (string-right-trim "/" (getf registry :url)))
         (base (if (and (eq :local-dir (getf registry :kind))
                        (uiop:string-prefix-p "file://" raw-url))
                   (subseq raw-url 7)
                   raw-url))
         (url (concatenate 'string base "/" path)))
    (if (eq :local-dir (getf registry :kind))
        (uiop:read-file-string (%herb-expand-path url))
        (herb-command (append '("curl" "-q" "-fsS" "--max-time" "10")
                              (when (getf registry :ca-cert)
                                (list "--cacert" (%herb-expand-path (getf registry :ca-cert))))
                              (list "--" url))))))

(defun herb-standalone (registry channel)
  "Verify the exact index before reading it. No host ABI or lifecycle required."
  (let ((index (herb-fetch registry "index.sexp"))
        (signature (herb-fetch registry "index.sexp.sig")))
    (uiop:with-temporary-file (:stream keys :pathname key-path)
      (dolist (key (getf registry :trusted-keys))
        (when (uiop:string-prefix-p "ssh-ed25519 " key)
          (format keys "herbarium ~A~%" key)))
      (finish-output keys)
      (uiop:with-temporary-file (:stream sig :pathname sig-path)
        (write-string signature sig)
        (finish-output sig)
        (multiple-value-bind (out err code)
            (async:run-bounded-command
             (list "ssh-keygen" "-Y" "verify" "-f" (namestring key-path)
                   "-I" "herbarium" "-n" "lilac-generation-registry" "-s" (namestring sig-path))
             :input index :timeout 10)
          (unless (and (eql code 0) (search "ED25519" out))
            (error "Signature verification failed ~A" err)))))
    (let* ((data (sm::%safe-read-cl-init-sexp index))
           (ch (find channel (getf data :channels) :key (lambda (c) (getf c :name))
                     :test #'equal)))
      (unless (and (eql 1 (getf data :version)) ch (eq :desktop (getf ch :slot)))
        (error "Missing channel or unsupported registry version"))
      (loop for e in (getf ch :entries)
            collect (list* :latest-p (equal (getf e :id) (getf ch :latest))
                           :abi-compatible-p (null (getf e :abi-requires))
                           :abi-reasons (when (getf e :abi-requires)
                                          (list "Host ABI unknown" (getf e :abi-requires)))
                           e)))))

(defun herb-list (registry channel ctl)
  (let* ((arch (and (uiop:string-prefix-p "desktop/" channel) (subseq channel 8)))
         (common (append (registry-options registry)
                         (list "--channel" channel) (when arch (list "--arch" arch))))
         (rows (if ctl
                   (handler-case
                       (world-ctl (cons "remote-list" common))
                     (error ()
                       (gen-ctl (append '("remote-list" "desktop") common))))
                   (herb-standalone registry channel))))
    (dolist (row rows)
      (unless (and (world::check-id (getf row :id)) (checked-digest-p (getf row :sha256))
                   (typep (getf row :description) '(or null string))
                   (typep (getf row :size-bytes) '(integer 0 *))
                   (typep (getf row :created-at) '(integer 0 *))
                   (or (not ctl)
                       (and (equal channel (getf row :channel))
                            (eq :desktop (getf row :slot))
                            (equal (getf registry :name) (getf row :registry)))))
        (error "Unexpected registry response")))
    rows))

(defun herb-abi (row)
  (if (eq t (getf row :abi-compatible-p)) "Compatible"
      (format nil "ABI · ~A" (or (getf row :abi-reasons) "unknown"))))

(defun herb-pull (registry channel row progress &optional (ctl #'gen-ctl)
                                                  (world-ctl #'world-ctl))
  (unless (eq t (getf row :abi-compatible-p)) (error "ABI check failed"))
  (unless (checked-digest-p (getf row :sha256)) (error "Invalid archive digest"))
  (let ((args (append '("pull" "desktop") (registry-options registry)
                      (list "--channel" channel "--id" (world::check-id (getf row :id))))))
    (funcall progress "Checking installation plan…")
    (let ((plan (funcall ctl (append args '("--plan")))))
      (unless (and (eq t (getf (getf plan :signature) :verified))
                   (eq t (getf plan :abi-compatible-p))
                   (eq :desktop (getf plan :slot))
                   (equal (getf registry :name) (getf plan :registry))
                   (equal channel (getf plan :channel))
                   (equal (getf row :id) (getf plan :id))
                   (stringp (getf row :sha256))
                   (equal (getf row :sha256) (getf plan :sha256)))
        (error "Unverified, incompatible or changed plan. Refresh the registry.")))
    (funcall progress "Verifying and installing for your account…")
    ;; Bind the bytes shown on the card to this pull, even if the channel
    ;; changed between the final confirmation and the second index fetch.
    (let ((installed (funcall world-ctl
                              (append '("pull") (registry-options registry)
                                      (list "--channel" channel "--id" (getf row :id)
                                            "--sha256" (getf row :sha256))) 1800)))
      (unless (and (getf installed :installed) (equal (getf installed :id) (getf row :id))
                   (equal (getf installed :sha256) (getf row :sha256)))
        (error "Could not verify the installed world"))
      (let ((check (funcall world-ctl (list "verify" (getf row :id)) 180)))
        (unless (and (equal (getf check :id) (getf row :id)) (eq (getf check :integrity) :intact))
          (error "Installed files failed verification. Keep your current selection.")))
      installed)))


(defun safe-channel (channel)
  (unless (and (stringp channel) (<= 1 (length channel) 128)
               (every (lambda (part) (ignore-errors (world::check-id part)))
                      (uiop:split-string channel :separator '(#\/))))
    (error "Choose a channel such as desktop/x86_64 or local/laptop."))
  channel)

(defun registry-order (choices name)
  "Rotate fresh configuration so NAME remains selected and cycling follows file order."
  (if name
      (let ((tail (member name choices :key (lambda (row) (getf row :name)) :test #'equal)))
        (unless tail
          (error "Registry ~S unavailable. Check registries.sexp or use Find registries." name))
        (append tail (ldiff choices tail)))
      choices))

(defun read-channel (choices channel)
  (let* ((reg (car choices))
         (live (sm::%command-in-path-p world::*ctl-program*))
         (health (cond ((eq :local-dir (getf reg :kind)) "Local")
                       ((ignore-errors (herb-fetch reg "v1/health")) "Online")
                       (t "Health unavailable"))))
    (list choices (herb-list reg (safe-channel channel) live) health)))

(defun verify-publication (reg channel id expected)
  (let* ((entries (herb-list reg channel (sm::%command-in-path-p world::*ctl-program*)))
         (entry (by-id id entries)))
    (unless (and (checked-digest-p expected) (equal expected (getf entry :sha256)))
      (error "The signed channel did not confirm the published digest. Inspect it before retrying."))
    entries))

(defun send-desktop (reg channel id digest &optional checkout)
  ;; No secret-bearing arguments and no shell. The receiving user decides
  ;; whether to install this exact digest and, separately, whether to try it.
  (safe-channel channel)
  (world::check-id id)
  (let* ((name (world::check-id (getf reg :name)))
         (result
           (if checkout
               (getf (sm::%safe-read-cl-init-sexp
                      (epoch-command *builder*
                                     (append (list "desktop" "--generix-dir" (first checkout)
                                                   "--lilac-os-dir" (second checkout)
                                                   "--id" id)
                                             (registry-options reg "--push")
                                             (list "--channel" channel "--no-latest" "--sexp")
                                             (when (third checkout) (list "--side2-bin" (third checkout))))
                                     1800)) :published)
               (world-ctl (append (list "publish" id) (registry-options reg)
                                  (list "--channel" channel "--no-latest")) 1800)))
         (sha (getf result :sha256)))
    (unless (and (equal id (getf result :id)) (equal name (getf result :registry))
                 (equal channel (getf result :channel))
                 (if checkout (getf result :signed-p) (and digest (equal digest sha))))
      (error "Unexpected publication result. Check the registry before retrying."))
    (list :digest sha :rows (verify-publication reg channel id sha))))

;;; ---------------------------------------------------------------------------
;;; Tier 2 Live Packages Transport (`lilac-ctl pkg` + Herbarium /v1/packages/*)
;;; ---------------------------------------------------------------------------

(defun pkg-id-from-channel (channel)
  (when (and (stringp channel) (uiop:string-prefix-p "pkg/" channel))
    (let* ((rest (subseq channel 4))
           (slash (position #\/ rest)))
      (if slash (subseq rest 0 slash) rest))))

(defun pkg-version-from-entry (pkg-id entry-id)
  (let ((prefix (and pkg-id (concatenate 'string pkg-id "-"))))
    (if (and prefix (stringp entry-id) (> (length entry-id) (length prefix))
             (uiop:string-prefix-p prefix entry-id))
        (subseq entry-id (length prefix))
        entry-id)))

(defun pkg-ctl (args &optional (timeout 30))
  "Run `lilac-ctl pkg <args...> --sexp` and parse the pure-data response."
  (sm::%safe-read-cl-init-sexp
   (epoch-command world::*ctl-program* (append '("pkg") args '("--sexp")) timeout)))

(defun herb-packages-standalone (registry)
  "Fetch and Ed25519-verify `/v1/packages/index.sexp` + `.sig` directly without requiring lilac-ctl pkg."
  (let* ((local-p (eq :local-dir (getf registry :kind)))
         (idx-path (if local-p "packages-index.sexp" "v1/packages/index.sexp"))
         (sig-path (if local-p "packages-index.sexp.sig" "v1/packages/index.sexp.sig"))
         (index (herb-fetch registry idx-path))
         (signature (herb-fetch registry sig-path)))
    (uiop:with-temporary-file (:stream keys :pathname key-path)
      (dolist (key (getf registry :trusted-keys))
        (when (uiop:string-prefix-p "ssh-ed25519 " key)
          (format keys "herbarium ~A~%" key)))
      (finish-output keys)
      (uiop:with-temporary-file (:stream sig :pathname sig-path-tmp)
        (write-string signature sig)
        (finish-output sig)
        (multiple-value-bind (out err code)
            (async:run-bounded-command
             (list "ssh-keygen" "-Y" "verify" "-f" (namestring key-path)
                   "-I" "herbarium" "-n" "lilac-generation-registry" "-s" (namestring sig-path-tmp))
             :input index :timeout 10)
          (unless (and (eql code 0) (search "ED25519" out))
            (error "Package index signature verification failed ~A" err)))))
    (let ((data (sm::%safe-read-cl-init-sexp index))
          (rows nil))
      (unless (eql 1 (getf data :version))
        (error "Unsupported packages index version"))
      (dolist (ch (getf data :channels))
        (when (eq :pkg (getf ch :slot))
          (dolist (e (getf ch :entries))
            (push (list* :registry (getf registry :name)
                         :channel (getf ch :name)
                         :slot :pkg
                         :arch (getf ch :arch)
                         :latest-p (equal (getf e :id) (getf ch :latest))
                         :abi-compatible-p t
                         e)
                  rows))))
      (nreverse rows))))

(defun read-local-packages-safe ()
  "Read per-account installed live packages via `lilac-ctl pkg status`, falling back cleanly
to reading `state.sexp` directly on standalone/older hosts."
  (let ((have-ctl (sm::%command-in-path-p world::*ctl-program*)))
    (if have-ctl
        (handler-case
            (let ((st (pkg-ctl '("status") 10)))
              (if (and (listp st) (eql 1 (getf st :format)))
                  (values (getf st :packages) (getf st :storage) t nil)
                  (let ((ledger (ignore-errors (pkgs:read-package-ledger))))
                    (values (and ledger (getf ledger :packages)) nil nil
                            "Host tools returned unexpected `lilac-ctl pkg` output."))))
          (error (c)
            (let ((msg (princ-to-string c))
                  (ledger (ignore-errors (pkgs:read-package-ledger))))
              (values (and ledger (getf ledger :packages)) nil nil
                      (if (search "Unknown command" msg :test #'char-equal)
                          "Host tools do not support `lilac-ctl pkg` yet (browsing signed catalog only)."
                          (format nil "Local package store unavailable (~A)." msg))))))
        (let ((ledger (ignore-errors (pkgs:read-package-ledger))))
          (values (and ledger (getf ledger :packages)) nil nil nil)))))

(defun read-packages-snapshot (choices)
  "Fetch local per-account live packages plus signed Herbarium `pkg/*` catalog.
Degrades gracefully when offline or when host lacks `lilac-ctl pkg`."
  (multiple-value-bind (local-pkgs storage ctl-ok local-note)
      (read-local-packages-safe)
    (let* ((reg (car choices))
           (remote-pkgs nil)
           (status (or local-note "Local packages")))
      (when reg
        (handler-case
            (let ((rows (if ctl-ok
                            (getf (pkg-ctl (append '("remote-list") (registry-options reg)) 15) :packages)
                            (herb-packages-standalone reg))))
              (setf remote-pkgs rows
                    status (format nil "Signed packages  ·  ~A (~D)" (getf reg :name) (length rows))))
          (error (c)
            (setf status (format nil "Local packages  ·  ~A unavailable (~A)"
                                 (getf reg :name) (princ-to-string c))))))
      (list choices local-pkgs remote-pkgs status storage))))

(defun pkg-pull-and-seal (registry pkg-id version channel progress)
  "Pull, verify Ed25519 + SHA-256, and seal PKG-ID VERSION into the per-account Btrfs store."
  (funcall progress (format nil "Pulling & verifying ~A ~A from ~A…" pkg-id version (getf registry :name)))
  (let* ((args (append (list "pull" pkg-id)
                       (when version (list "--version" version))
                       (when channel (list "--channel" channel))
                       (registry-options registry)))
         (rec (pkg-ctl args 180))
         (entry (find version (getf rec :installed)
                      :key (lambda (v) (getf v :version)) :test #'equal)))
    (unless (and entry (stringp (getf entry :path)))
      (error "Sealed package path not returned for ~A ~A" pkg-id version))
    entry))
