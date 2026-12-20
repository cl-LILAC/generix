(in-package #:generix.palette)

(defvar generix.session:*active-session*)

;; lisp/package.lisp lists the Command Palette and Run Launcher exports. The
;; names that Meta-Run adds are exported here.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(meta-run meta-run-app meta-run-query meta-run-results meta-run-selected-index
            meta-run-category meta-run-categories meta-run-set-category meta-run-cycle-category
            meta-run-parse-query meta-run-refresh-candidates meta-run-execute-selected
            meta-run-window meta-run-window-p meta-run-close-if-open open-meta-run meta-run-open-with-prefix
            meta-run-lit-target-count meta-run-target-ptype
            meta-run-context-object meta-run-context-ptype
            meta-run-update-target-lighting meta-run-clear-target-lighting
            open-command-palette open-run-launcher
            *meta-run-categories* *meta-run-result-limit* *palette-result-limit*
            *project-files-cache-ttl-sec* invalidate-project-files-cache
            candidate-badge readline-edit list-home-files refresh-home-files
            *meta-run-providers* meta-run-provider meta-run-provider-id meta-run-provider-category
            meta-run-provider-category-label meta-run-provider-prefix meta-run-provider-badge
            meta-run-provider-priority meta-run-provider-collector meta-run-provider-documentation
            meta-run-provider-source-location meta-run-provider-last-error
            register-meta-run-provider define-meta-run-provider remove-meta-run-provider
            find-meta-run-provider list-meta-run-providers
            palette-item-provider-id palette-item-category palette-item-badge)))

;;; ---------------------------------------------------------------------------
;;; 1. Palette Candidate Model & Fuzzy Matcher
;;; ---------------------------------------------------------------------------

(defclass palette-item ()
  ((kind            :initarg :kind            :initform :cmd :accessor palette-item-kind)
   (label           :initarg :label           :initform ""   :accessor palette-item-label)
   (detail          :initarg :detail          :initform ""   :accessor palette-item-detail)
   (object          :initarg :object          :initform nil  :accessor palette-item-object)
   ;; Snapshot IDs because the engine reuses inactive SURFACE-ENTRY objects.
   (window-sid      :initarg :window-sid      :initform nil  :reader candidate-window-sid)
   (action-fn       :initarg :action-fn       :initform nil  :accessor palette-item-action-fn)
   (shift-action-fn :initarg :shift-action-fn :initform nil  :accessor palette-item-shift-action-fn)
   (ctrl-action-fn  :initarg :ctrl-action-fn  :initform nil  :accessor palette-item-ctrl-action-fn)
   (provider-id     :initarg :provider-id     :initform nil  :accessor palette-item-provider-id)
   (category        :initarg :category        :initform nil  :accessor palette-item-category)
   (badge           :initarg :badge           :initform nil  :accessor palette-item-badge))
  (:documentation "CLOS palette/launcher candidate item (live-migratable across reloads)."))

(dolist (pair '((palette-item-shift-action-fn . "Optional zero-arg thunk invoked on Shift+Enter for a PALETTE-ITEM.")
                (palette-item-ctrl-action-fn  . "Optional zero-arg thunk invoked on Ctrl+Enter for a PALETTE-ITEM.")
                (palette-item-provider-id     . "Optional ID of the META-RUN-PROVIDER that produced this PALETTE-ITEM.")
                (palette-item-category        . "Optional Meta-Run category keyword associated with this PALETTE-ITEM.")
                (palette-item-badge           . "Optional explicit bracketed badge string overriding CANDIDATE-BADGE for this PALETTE-ITEM.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun make-palette-item (&rest initargs)
  (apply #'make-instance 'palette-item initargs))

(defclass desktop-app-entry ()
  ((name       :initarg :name       :initform ""  :accessor desktop-app-name)
   (exec       :initarg :exec       :initform ""  :accessor desktop-app-exec)
   (comment    :initarg :comment    :initform ""  :accessor desktop-app-comment)
   (terminal-p :initarg :terminal-p :initform nil :accessor desktop-app-terminal-p)
   (path       :initarg :path       :initform ""  :accessor desktop-app-path))
  (:documentation "CLOS XDG .desktop application entry (live-migratable across reloads)."))

(defun make-desktop-app-entry (&rest initargs)
  (apply #'make-instance 'desktop-app-entry initargs))

(defvar *desktop-app-cache* nil)
(defvar *desktop-app-scanned-p* nil)

(defun %strip-desktop-field-codes (exec-str)
  "Strip XDG Desktop Entry %f/%F/%u/%U/%i/%c/%k field codes from EXEC-STR."
  (let ((out (make-string-output-stream))
        (len (length exec-str))
        (i 0))
    (loop while (< i len) do
      (let ((ch (char exec-str i)))
        (if (and (char= ch #\%) (< (1+ i) len))
            (let ((nx (char exec-str (1+ i))))
              (if (char= nx #\%)
                  (progn (write-char #\% out) (incf i 2))
                  (incf i 2)))
            (progn (write-char ch out) (incf i)))))
    (string-trim '(#\Space #\Tab) (get-output-stream-string out))))

(defun %parse-desktop-file (path)
  "Parse a freedesktop .desktop file into a DESKTOP-APP-ENTRY, or NIL if hidden/non-app."
  (ignore-errors
    (with-open-file (in path :direction :input :external-format :utf-8)
      (let ((in-entry nil)
            (type-ok nil)
            (hidden nil)
            (name nil)
            (exec nil)
            (comment "")
            (term nil))
        (loop for line = (read-line in nil nil) while line do
          (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
            (cond
              ((or (zerop (length trimmed)) (char= (char trimmed 0) #\#)) nil)
              ((char= (char trimmed 0) #\[)
               (if (string= trimmed "[Desktop Entry]")
                   (setf in-entry t)
                   (when in-entry (return))))
              (in-entry
               (let ((eq-pos (position #\= trimmed)))
                 (when eq-pos
                   (let ((k (subseq trimmed 0 eq-pos))
                         (v (subseq trimmed (1+ eq-pos))))
                     (cond
                       ((string= k "Type") (setf type-ok (string= v "Application")))
                       ((or (string= k "NoDisplay") (string= k "Hidden"))
                        (when (string-equal v "true") (setf hidden t)))
                       ((and (string= k "Name") (null name)) (setf name v))
                       ((and (string= k "Exec") (null exec)) (setf exec (%strip-desktop-field-codes v)))
                       ((and (string= k "Comment") (zerop (length comment))) (setf comment v))
                       ((string= k "Terminal") (setf term (string-equal v "true")))))))))))
        (when (and type-ok (not hidden) name exec (> (length name) 0) (> (length exec) 0))
          (make-desktop-app-entry :name name :exec exec :comment comment
                                  :terminal-p term :path (namestring path)))))))

(defun %xdg-application-dirs ()
  "Return deduplicated XDG application directories (user, system, and Flatpak exports)."
  (let* ((home (user-homedir-pathname))
         (data-home (let ((v (sb-ext:posix-getenv "XDG_DATA_HOME")))
                      (if (and v (> (length v) 0))
                          (pathname (if (char= (char v (1- (length v))) #\/)
                                        v
                                        (concatenate 'string v "/")))
                          (merge-pathnames ".local/share/" home))))
         (data-dirs-raw (or (sb-ext:posix-getenv "XDG_DATA_DIRS")
                            "/usr/local/share:/usr/share"))
         (raw-dirs (list (merge-pathnames "applications/" data-home)
                         (merge-pathnames ".local/share/flatpak/exports/share/applications/" home)
                         #P"/var/lib/flatpak/exports/share/applications/"))
         (seen (make-hash-table :test #'equal))
         (result '()))
    ;; Split XDG_DATA_DIRS on ':'
    (let ((start 0)
          (len (length data-dirs-raw)))
      (loop for i from 0 to len do
        (when (or (= i len) (char= (char data-dirs-raw i) #\:))
          (let ((seg (subseq data-dirs-raw start i)))
            (when (> (length seg) 0)
              (let ((dir (if (char= (char seg (1- (length seg))) #\/)
                             (concatenate 'string seg "applications/")
                             (concatenate 'string seg "/applications/"))))
                (setf raw-dirs (append raw-dirs (list (pathname dir)))))))
          (setf start (1+ i)))))
    (dolist (d raw-dirs)
      (let ((k (namestring d)))
        (unless (gethash k seen)
          (setf (gethash k seen) t)
          (push d result))))
    (nreverse result)))

(defun refresh-desktop-apps ()
  "Scan system, user, and Flatpak XDG application directories for launchable .desktop apps."
  (let ((dirs (%xdg-application-dirs))
        (seen (make-hash-table :test #'equalp))
        (entries '()))
    (dolist (dir dirs)
      (dolist (p (ignore-errors (directory (merge-pathnames "*.desktop" dir))))
        (let ((ent (%parse-desktop-file p)))
          (when (and ent (not (gethash (desktop-app-name ent) seen)))
            (setf (gethash (desktop-app-name ent) seen) t)
            (push ent entries)))))
    (setf *desktop-app-cache* (sort entries #'string-lessp :key #'desktop-app-name)
          *desktop-app-scanned-p* t)
    *desktop-app-cache*))

(defun list-desktop-apps ()
  (unless *desktop-app-scanned-p*
    (refresh-desktop-apps))
  *desktop-app-cache*)

(defvar *xwayland-scale-env* nil
  "When non-NIL (a scale string such as \"1.5\"), exported as GENERIX_NYXT_SCALE for launched apps.")

(defun build-desktop-env-args (display-name xdisplay-name exec-argv &key (unset-display-p nil))
  "Construct /usr/bin/env argument list for launching desktop apps, commands, or terminals."
  (let ((has-scale (and (stringp *xwayland-scale-env*) (> (length *xwayland-scale-env*) 0))))
    (append (when unset-display-p (list "-u" "DISPLAY"))
            (unless has-scale (list "-u" "GENERIX_NYXT_SCALE"))
            (when (and (stringp display-name) (> (length display-name) 0))
              (list (format nil "WAYLAND_DISPLAY=~A" display-name)))
            (when (and (not unset-display-p)
                       (stringp xdisplay-name) (> (length xdisplay-name) 0))
              (list (format nil "DISPLAY=~A" xdisplay-name)))
            (when has-scale
              (list (format nil "GENERIX_NYXT_SCALE=~A" *xwayland-scale-env*)))
            (list "XDG_SESSION_TYPE=wayland"
                  "XDG_CURRENT_DESKTOP=generix"
                  "MOZ_ENABLE_WAYLAND=1"
                  "QT_QPA_PLATFORM=wayland"
                  "WINIT_UNIX_BACKEND=wayland")
            exec-argv)))

(defun launch-desktop-app (entry &optional display-name xdisplay-name)
  "Launch a DESKTOP-APP-ENTRY asynchronously with Generix's Wayland + XWayland environment."
  (let* ((cmd (desktop-app-exec entry))
         (exec-argv (if (desktop-app-terminal-p entry)
                        (or (terminal-command-argv cmd)
                            (list "/bin/sh" "-c" cmd))
                        (list "/bin/sh" "-c" cmd)))
         (env-args (build-desktop-env-args display-name xdisplay-name exec-argv)))
    (ignore-errors
      (sb-ext:run-program "/usr/bin/env" env-args :wait nil :output nil :error nil))
    entry))

(defun %search-ci (needle text &optional (nlen (length needle)) (tlen (length text)))
  "The position of NEEDLE in TEXT, ignoring case, or NIL. It allocates nothing."
  (loop for start from 0 to (- tlen nlen)
        when (loop for i below nlen
                   always (char-equal (char needle i) (char text (+ start i))))
          return start))

(defun %fuzzy-score (query text)
  "Return an integer score if QUERY matches TEXT (prefix > substring > subsequence), or NIL."
  (let ((qlen (length query))
        (tlen (length text)))
    (cond
      ((zerop qlen) 100)
      ((> qlen tlen) nil)
      (t
       (let ((pos (%search-ci query text qlen tlen)))
         (cond
           ((and pos (zerop pos)) (if (= qlen tlen) 1000 800))
           (pos (- 600 pos))
           (t
            ;; Ordered subsequence match
            (let ((qi 0) (score 200) (last-hit -1))
              (loop for ti from 0 below tlen
                    while (< qi qlen) do
                      (when (char-equal (char text ti) (char query qi))
                        (when (= ti (1+ last-hit)) (incf score 15))
                        (setf last-hit ti)
                        (incf qi)))
              (when (= qi qlen) score)))))))))

;;; One ranking for the Command Palette, the Run Launcher and Meta-Run.

(defun %kind-bonus (kind mode)
  "Points that rank one kind of candidate above another of equal match quality."
  (ecase mode
    (:launcher (case kind ((:app :cmd) 80) (:desk 40) (t 0)))
    (:blend (case kind
              (:app 80) (:win 70) (:cmd 60) (:buf 50) (:vault 45) (:desk 40)
              (:firefox-tab 38) (:nyxt-tab 35)
              ((:firefox-bookmark :nyxt-bookmark) 30) (:firefox-history 24) (:file 20)
              ((:doc :proto :setting :keymap) 10) (t 0)))))

(defun %command-target-ptype (cmd-desc)
  "Return the presentation type symbol accepted by CMD-DESC's first argument,
or NIL if CMD-DESC takes no real presentation target (no args or IGNORED).
Zero-allocation: inspects existing descriptor symbols only."
  (let ((cd (cond ((typep cmd-desc 'command-descriptor) cmd-desc)
                  ((symbolp cmd-desc) (find-command cmd-desc))
                  (t nil))))
    (when cd
      (let ((first-arg (first (command-arg-specs cd))))
        (when first-arg
          (let ((var (getf first-arg :var))
                (ptype (getf first-arg :type)))
            (when (and ptype
                       (symbolp ptype)
                       (not (eq ptype t))
                       (not (and (symbolp var)
                                 (or (string-equal (symbol-name var) "IGNORED")
                                     (string-equal (symbol-name var) "_")
                                     (string-equal (symbol-name var) "UNUSED")))))
              ptype)))))))

(defun %candidate-target-ptype (cand)
  "Return the presentation target type symbol for palette candidate CAND, or NIL (0 B GC).
Accepts a PALETTE-ITEM (for :CMD items), a COMMAND-DESCRIPTOR, or a command symbol."
  (cond
    ((null cand) nil)
    ((typep cand 'command-descriptor) (%command-target-ptype cand))
    ((symbolp cand) (%command-target-ptype cand))
    ((and (typep cand 'palette-item) (eq (palette-item-kind cand) :cmd))
     (%command-target-ptype (palette-item-object cand)))
    (t nil)))

(defun %object-presentation-type (obj &optional engine)
  "Return the presentation type symbol of OBJ via PRESENT-OBJECT, or NIL."
  (cond
    ((null obj) nil)
    ((typep obj 'presentation-box) (presentation-box-ptype obj))
    ((typep obj 'surface-entry) 'desktop-window)
    ((typep obj 'activity-descriptor) 'desktop-activity)
    ((and (keywordp obj) engine (engine-find-activity engine obj)) 'desktop-activity)
    (t (multiple-value-bind (ptype label) (present-object obj)
         (declare (ignore label))
         ptype))))

(defun %context-command-boost (item context-ptype category)
  "Return a score bonus when ITEM is a command whose target presentation type
accepts CONTEXT-PTYPE (0 B GC). Boosts context-relevant commands in :ALL and :CMDS
without overriding native apps on an empty :ALL query."
  (when (and context-ptype
             (eq (palette-item-kind item) :cmd)
             (member category '(:all :cmds)))
    (let ((target-ptype (%command-target-ptype (palette-item-object item))))
      (when (and target-ptype (presentation-subtypep context-ptype target-ptype))
        (let ((specific-p (not (eq target-ptype 'presentation-object))))
          (if (eq category :cmds)
              (if specific-p 35 10)
              (if specific-p 18 5)))))))

(defun parked-window-candidate-p (item)
  (and item (eq :win (palette-item-kind item))
       (let ((entry (palette-item-object item)))
         (and (typep entry 'surface-entry) (surface-parked-p entry)
              (eql (candidate-window-sid item) (surface-entry-id entry))))))

(defun %rank-candidates (items term &key kinds bonus limit strict-detail reverse-ties
                                    context-ptype category filter-category-p)
  "Return the ITEMS that match TERM, the best first.
KINDS, when given, admits only those kinds (plus items explicitly stamped with
CATEGORY when FILTER-CATEGORY-P is true). When KINDS is NIL and FILTER-CATEGORY-P
is true with a custom CATEGORY (not :ALL), only items stamped with CATEGORY are
admitted. A PATH executable is matched on the first word of TERM, so that a command
line with arguments still finds its program. BONUS is NIL, :LAUNCHER or :BLEND (see
%KIND-BONUS); with either, a native or desktop application whose title holds the
whole multiword TERM comes first. STRICT-DETAIL admits a detail text only when it
holds TERM, not as a scattered subsequence. REVERSE-TIES keeps the order in which
the Command Palette and the Run Launcher have always listed equal scores.
CONTEXT-PTYPE and CATEGORY boost commands matching an active hovered/focused
presentation object."
  (let* ((term (string-trim '(#\Space #\Tab) term))
         (space (position #\Space term))
         (program (if space (subseq term 0 space) term))
         (scored '()))
    (dolist (item items)
      (let ((kind (palette-item-kind item))
            (item-cat (palette-item-category item)))
        (when (cond
                (kinds (or (member kind kinds)
                           (and filter-category-p category (eq item-cat category))))
                ((and filter-category-p category (not (eq category :all)))
                 (eq item-cat category))
                (t t))
          (let* ((needle (if (eq kind :bin) program term))
                 (detail (palette-item-detail item))
                 ;; Prefer the live parked client to its .desktop launcher, even
                 ;; when the title only names a document.
                 (s1 (if (and (plusp (length needle)) (parked-window-candidate-p item)
                              (string-equal needle (surface-entry-app-id (palette-item-object item))))
                         1100
                         (%fuzzy-score needle (palette-item-label item))))
                 (s2 (cond ((eq kind :bin) nil)
                           ((not strict-detail) (%fuzzy-score needle detail))
                           ((zerop (length needle)) 100)
                           (t (let ((pos (%search-ci needle detail)))
                                (and pos (- 600 pos))))))
                 (best (cond ((and s1 s2) (max s1 (truncate s2 2)))
                             (s1 s1)
                             (s2 (truncate s2 2)))))
            (when best
              (let ((ctx-boost (or (%context-command-boost item context-ptype category) 0)))
                (push (cons (+ ctx-boost
                               (cond ((null bonus) best)
                                     ((and space (member kind '(:app :cmd :desk))
                                           (%search-ci term (palette-item-label item)))
                                      (+ best 1100))
                                     (t (+ best (%kind-bonus kind bonus)))))
                            item)
                      scored)))))))
    (unless reverse-ties (setf scored (nreverse scored)))
    (setf scored (stable-sort scored #'> :key #'car))
    (mapcar #'cdr (if (and limit (> (length scored) limit)) (subseq scored 0 limit) scored))))

(defvar *project-files-cache* nil
  "Cached list of (REL-PATH . PATHNAME) pairs for :generix repository files.")
(defvar *project-files-cache-ts* 0
  "Internal real time when *PROJECT-FILES-CACHE* was last populated.")
(defparameter *project-files-cache-ttl-sec* 30
  "Seconds to reuse *PROJECT-FILES-CACHE* before re-globbing repository directories.")

(defun invalidate-project-files-cache ()
  "Invalidate cached project file entries so the next palette refresh re-scans the repo."
  (setf *project-files-cache* nil
        *project-files-cache-ts* 0))

(defun %collect-project-files (&key force)
  "Collect source files under the :generix repository root for instant fuzzy file opening.
Results are cached for *PROJECT-FILES-CACHE-TTL-SEC* seconds unless FORCE is true."
  (let* ((now (get-internal-real-time))
         (ttl (* *project-files-cache-ttl-sec* internal-time-units-per-second)))
    (when (and (not force)
               *project-files-cache*
               (plusp *project-files-cache-ts*)
               (< (- now *project-files-cache-ts*) ttl))
      (return-from %collect-project-files *project-files-cache*))
    (let ((root (ignore-errors (asdf:system-source-directory :generix)))
          (files '()))
      (when root
        (dolist (pat '("lisp/*.lisp" "apps/*/*.lisp" "c/*.c" "c/*.cpp" "c/*.h" "tests/*.lisp" "docs/*.md" "scripts/*"
                       "Makefile" "README.md" "generix.asd"))
          (dolist (p (ignore-errors (directory (merge-pathnames pat root))))
            (unless (uiop:directory-pathname-p p)
              (let* ((full (namestring p))
                     (rstr (namestring root))
                     (rel (if (and (>= (length full) (length rstr))
                                   (string= rstr (subseq full 0 (length rstr))))
                              (subseq full (length rstr))
                              (file-namestring p))))
                (push (cons rel p) files))))))
      (setf *project-files-cache* (sort files #'string< :key #'car)
            *project-files-cache-ts* now)
      *project-files-cache*)))

;;; ---------------------------------------------------------------------------
;;; 2. Floating Command / File / Symbol / Buffer Palette Application
;;; ---------------------------------------------------------------------------

(eval-when (:load-toplevel :execute)
  ;; ASDF replaces methods with matching specializers. The old concrete methods
  ;; would otherwise shadow the shared chooser and UI-WINDOW-APP after a live upgrade.
  (dolist (name '(command-palette-app run-launcher-app))
    (let ((class (find-class name nil)))
      (when (and class (not (subtypep name 'ui-window-app)))
        (dolist (spec '((app-render t) (app-handle-key t t t t t t)
                        (app-handle-click t t t) (app-handle-scroll t t t t t)))
          (let* ((gf (fdefinition (first spec)))
                 (method (find-method gf nil (cons class (mapcar #'find-class (rest spec))) nil)))
            (when method (remove-method gf method))))))))

(defclass candidate-chooser (ui-window-app)
  ((field :initform (make-instance 'ui-text-input :weight 1) :reader chooser-field)
   (hint-label :initform nil :accessor chooser-hint-label)
   (count-label :initform (make-instance 'ui-label) :reader chooser-count-label)
   (rows :initform (make-instance 'ui-vstack :padding 0 :gap 0) :reader chooser-rows)
   (view :initform nil :accessor chooser-view)
   (engine :initform nil :accessor chooser-engine)))

(defclass command-palette-app (candidate-chooser)
  ((query          :initform ""  :accessor palette-query :reader chooser-query)
   (all-items      :initform nil :accessor %palette-all-items)
   (results        :initform nil :accessor palette-results :reader chooser-results)
   (selected-index :initform 0   :accessor palette-selected-index :reader chooser-index)
   (on-close       :initarg :on-close :initform nil :accessor %palette-on-close))
  (:documentation "Floating fuzzy Command, File, Window, Buffer, and Discovery Palette (Super+p / M-x)."))

(defmethod app-title ((app command-palette-app))
  (declare (ignore app))
  "Command Palette")

(defparameter *palette-prefix-kinds*
  '((#\> :cmd :app) (#\! :desk) (#\@ :file) (#\# :win :buf :nyxt-tab :firefox-tab)
    (#\% :nyxt-tab :nyxt-bookmark :firefox-tab :firefox-bookmark :firefox-history)
    (#\? :proto :setting :keymap))
  "The Command Palette's prefix characters and the candidate kinds each admits.")

(defparameter *palette-result-limit* 120
  "Maximum number of ranked candidates materialized in the Command Palette.")

(defun %refilter-palette (app)
  (let* ((raw (string-trim '(#\Space) (palette-query app)))
         (kinds (and (plusp (length raw)) (cdr (assoc (char raw 0) *palette-prefix-kinds*))))
         (term (if kinds (subseq raw 1) raw)))
    (setf (palette-results app) (%rank-candidates (%palette-all-items app) term
                                                  :kinds kinds
                                                  :limit *palette-result-limit*
                                                  :reverse-ties t)
          (palette-selected-index app) 0)))

(defun native-launch-item (descriptor engine &key command-palette-p)
  ;; Prefer the app's opening command: it knows about singleton windows,
  ;; workspace membership, and app-specific initialization.
  (let* ((name (application-name descriptor))
         ;; The two CHROMA apps keep historical registry keys for callers.
         ;; Show their public names in both launchers, including multiword queries.
         (use-title (member (symbol-name name) '("GBC-STUDIO" "CHROMA-VISUAL-STUDIO") :test #'string=))
         (opener (or (cdr (assoc (symbol-name name)
                                 '(("LISP-WORKBENCH" . "OPEN-WORKBENCH") ("WM-SETTINGS" . "OPEN-SETTINGS")
                                   ("DOCUMENT-EXAMINER" . "LAUNCH-DOCS-WINDOW") ("LISP-EDITOR" . "OPEN-EDITOR")
                                   ("LISP-SHELL" . "OPEN-SHELL") ("PRESENTATION-LISTENER" . "OPEN-LISTENER")
                                   ("OBJECT-INSPECTOR" . "OPEN-INSPECTOR") ("RUN-LAUNCHER" . "OPEN-LAUNCHER")
                                   ("COMMAND-PALETTE" . "OPEN-PALETTE") ("SWITCHYARD-DESK" . "OPEN-SWITCHYARD")
                                   ("META-RUN" . "OPEN-META-RUN"))
                                 :test #'string=))
                     (format nil "OPEN-~A" name)))
         (cmd (find opener (list-commands) :key (lambda (c) (symbol-name (command-name c))) :test #'string=)))
    (make-palette-item
     :kind :app
     :label (cond ((not command-palette-p) (application-title descriptor))
                  (use-title (format nil "launch ~A" (application-title descriptor)))
                  (t (format nil "launch ~(~A~)" name)))
     :detail (cond (use-title (application-documentation descriptor))
                   (command-palette-p (application-title descriptor))
                   (t (format nil "Generix  ~A  ~A" name opener)))
     :object descriptor
     :action-fn (lambda ()
                  (if cmd (invoke-command (command-name cmd) nil)
                      (let ((win (launch-application name engine)))
                        (push win (generix.session:session-native-windows generix.session:*active-session*))
                        (generix.session:reveal-window win)
                        win))))))

;;; Candidate sources. Each returns new items in the order they are listed.

(defun %command-items (&optional engine)
  ;; The chooser itself holds focus until dismissal. Snapshot a handle so
  ;; parking or closing cannot accidentally target the first remaining tile.
  (let ((sid (and engine (engine-focused-surface-id engine))))
    (loop for cd in (list-commands)
          collect (let ((cname (command-name cd)))
                    (make-palette-item
                     :kind :cmd
                     :label (string-downcase (symbol-name cname))
                     :detail (format nil "~@[ (~A)~] ~A"
                                     (command-keybinding-hint cd)
                                     (command-documentation cd))
                     :object cd
                     :action-fn (if (and sid (member cname '(park-in-shadow-realm close-window
                                                              close-window-without-parking)))
                                    (lambda ()
                                      (let ((entry (generix.tier1::%find-surface-entry engine sid)))
                                        (when entry (invoke-command cname entry))))
                                    (lambda () (invoke-command cname nil))))))))

(defun %menu-command-items ()
  "Commands that the Run Launcher lists under the names of a desktop menu."
  (loop for (label name) in '(("Theme Switcher" "SWITCH-THEME") ("Docs" "LAUNCH-DOCS-WINDOW")
                              ("Files" "OPEN-FILE-BROWSER") ("Processes" "OPEN-PROCESS-INSPECTOR")
                              ("Inspection Mode" "TOGGLE-INSPECTION-MODE"))
        for cmd = (find name (list-commands)
                        :key (lambda (c) (symbol-name (command-name c))) :test #'string=)
        when cmd
          collect (let ((cmd cmd))
                    (make-palette-item :kind :cmd :label label :detail (command-documentation cmd)
                                       :object cmd
                                       :action-fn (lambda () (invoke-command (command-name cmd) nil))))))

(defun %desktop-app-items (disp xdisp)
  "Installed Linux XDG .desktop applications."
  (loop for dapp in (list-desktop-apps)
        collect (let ((da dapp))
                  (make-palette-item
                   :kind :desk
                   :label (desktop-app-name da)
                   :detail (if (> (length (desktop-app-comment da)) 0)
                               (desktop-app-comment da)
                               (desktop-app-exec da))
                   :object da
                   :action-fn (lambda () (launch-desktop-app da disp xdisp))))))

(defun %path-items (disp xdisp desktop-items)
  "Every executable on $PATH that no desktop application already names (dmenu_run parity)."
  (let ((seen (make-hash-table :test #'equalp)))
    (dolist (item desktop-items) (setf (gethash (palette-item-label item) seen) t))
    (loop for bin in (list-path-executables)
          unless (gethash bin seen)
            collect (let ((b bin))
                      (make-palette-item
                       :kind :bin
                       :label b
                       :detail "Executable on $PATH"
                       :object b
                       :action-fn (lambda () (%spawn-raw-command b disp xdisp)))))))

(defparameter *chooser-app-ids* '("command-palette" "run-launcher" "meta-run")
  "The chooser dialogs themselves, which Meta-Run does not list among the windows.")

(defmethod initialize-instance :after ((item palette-item) &key)
  ;; Snapshot presentation rows provided by extensions too. Reused entries
  ;; cannot tell us which window the user originally selected.
  (when (and (member (palette-item-kind item) '(:win :buf))
             (null (candidate-window-sid item))
             (typep (palette-item-object item) 'surface-entry))
    (setf (slot-value item 'window-sid) (surface-entry-id (palette-item-object item)))))

(defun window-candidate-p (item)
  (and item (or (eq :win (palette-item-kind item))
                (and (eq :buf (palette-item-kind item)) (candidate-window-sid item)))))

(defun candidate-window-entry (engine item)
  (let ((id (and (window-candidate-p item) (candidate-window-sid item))))
    (when id (generix.tier1::%find-surface-entry engine id))))

(defun activate-window-item (item &optional bring-to output-id)
  ;; Resolve the saved ID after dismissal. Only a live target may run a
  ;; row-specific action, such as selecting a particular editor buffer.
  (when (generix.session:reveal-window (candidate-window-sid item) :bring-to bring-to :output-id output-id)
    (when (palette-item-action-fn item) (funcall (palette-item-action-fn item)))
    item))

(defun %window-items (engine &optional (excluded-app-ids '("command-palette")))
  "Live windows across all Activities and the Shadow Realm."
  (when engine
    (loop for surf in (engine-list-all-active-surfaces engine :include-parked t)
          unless (member (surface-entry-app-id surf) excluded-app-ids :test #'string=)
            collect (make-palette-item
                     :kind :win :object surf :label (surface-entry-title surf)
                     :detail (if (surface-parked-p surf)
                                 (format nil "Shadow Realm  ~A" (surface-entry-app-id surf))
                                 (format nil "[~S] ~A~A"
                                         (surface-entry-activity surf)
                                         (surface-entry-kind surf)
                                         (if (surface-entry-floating-p surf) " FLOAT" "")))))))

(defun %buffer-items (editor-app &optional plain window)
  "Open editor buffers. With PLAIN the label is the bare name and the detail says
what it names, so that the word \"buffer\" does not match every buffer equally."
  (when editor-app
    (loop for buf in (editor-buffers editor-app)
          collect (let ((b buf))
                    (make-palette-item
                     :kind :buf :window-sid (and window (surface-entry-id window))
                     :label (format nil "~:[buffer ~;~]~A" plain (buffer-name b))
                     :detail (format nil "~:[~;buffer ~]~A (~S)" plain
                                     (buffer-package-name b) (buffer-sandbox-mode b))
                     :object b
                     :action-fn (lambda ()
                                  (unless window (invoke-command 'open-editor nil))
                                  (setf (editor-current-buffer editor-app) b)))))))

(defun %nyxt-items ()
  "Nyxt tabs and bookmarks, from the bridge's cache alone.
The bridge is asked only while it reports a live connection, and never opens a
socket, schedules a request or starts a browser. The Browser Desk keeps the cache
fresh. Returns NIL when generix/nyxt-bridge is not loaded or not connected."
  (let* ((pkg (find-package :generix.nyxt-bridge))
         (connected-p (and pkg (find-symbol "NYXT-CONNECTED-P" pkg)))
         (candidates (and pkg (find-symbol "NYXT-PALETTE-CANDIDATES" pkg)))
         (deadline (and pkg (find-symbol "*NEXT-PALETTE-REFRESH*" pkg))))
    (when (and connected-p candidates (fboundp connected-p) (fboundp candidates)
               (ignore-errors (funcall connected-p)))
      (let ((items (ignore-errors
                    (if (and deadline (boundp deadline))
                        (progv (list deadline) (list most-positive-fixnum)
                          (funcall candidates))
                        (funcall candidates)))))
        (dolist (item items items)
          (setf (palette-item-kind item)
                (if (eq (palette-item-kind item) :bookmark) :nyxt-bookmark :nyxt-tab)))))))

(defun %firefox-items ()
  "Firefox tabs and bookmarks, from the firefox-bridge cache alone.
Zero network I/O; returns NIL when generix/firefox-bridge is not loaded or not connected."
  (let* ((pkg (find-package :generix.firefox-bridge))
         (connected-p (and pkg (find-symbol "FIREFOX-CONNECTED-P" pkg)))
         (candidates (and pkg (find-symbol "FIREFOX-PALETTE-CANDIDATES" pkg))))
    (when (and connected-p candidates (fboundp connected-p) (fboundp candidates)
               (ignore-errors (funcall connected-p)))
      (ignore-errors (funcall candidates)))))

(defun %vault-items ()
  "Unlocked Passwords vault quick-copy candidates from the metadata cache alone.
Zero subprocess I/O and zero secret values; returns NIL when locked or unloaded."
  (let* ((pkg (find-package :generix.passwords))
         (candidates (and pkg (find-symbol "VAULT-PALETTE-CANDIDATES" pkg))))
    (when (and candidates (fboundp candidates))
      (ignore-errors (funcall candidates)))))

(defun %vault-meta-run-items ()
  "Unlocked Passwords vault entries for Meta-Run (one row per entry: Enter copies
password, Shift+Enter copies username, Ctrl+Enter copies TOTP). Zero subprocess I/O."
  (let* ((pkg (find-package :generix.passwords))
         (candidates (and pkg (find-symbol "VAULT-META-RUN-CANDIDATES" pkg))))
    (when (and candidates (fboundp candidates))
      (ignore-errors (funcall candidates)))))

(defun vault-candidate-p (item)
  "Return T when ITEM is a read-only Passwords vault candidate."
  (and item (eq (palette-item-kind item) :vault)))

(defparameter *vault-hint*
  "Enter  Copy Password   Shift+Enter  Copy Username   Esc  Close"
  "Pre-allocated Meta-Run hint text for vault entries without TOTP.")

(defparameter *vault-totp-hint*
  "Enter  Copy Password   Shift+Enter  Copy Username   Ctrl+Enter  Copy TOTP   Esc  Close"
  "Pre-allocated Meta-Run hint text for vault entries with TOTP.")

(defun %file-item (label path detail &optional (kind :file))
  (make-palette-item :kind kind :label label :detail detail :object path
                     :action-fn (lambda () (invoke-command 'edit-source path))))

(defun %project-file-items (&key (docs t))
  "Source files of the :generix repository. Without DOCS, docs/ is left to %DOC-ITEMS."
  (loop for (rel . path) in (%collect-project-files)
        when (or docs (not (eql 0 (search "docs/" rel))))
          collect (%file-item rel path "Open in Lisp Editor")))

(defun %doc-items ()
  "The Markdown documents under docs/ of the :generix repository."
  (loop for (rel . path) in (%collect-project-files)
        when (eql 0 (search "docs/" rel))
          collect (%file-item (pathname-name path) path rel :doc)))

(defun %discovery-items (&optional plain)
  "Protocols, settings and keymaps. PLAIN is as for %BUFFER-ITEMS."
  (append
   (loop for p in (list-protocols)
         collect (let ((pr p))
                   (make-palette-item
                    :kind :proto
                    :label (format nil "~:[protocol ~;~]~A" plain
                                   (string-downcase (symbol-name (protocol-name pr))))
                    :detail (format nil "~:[~;protocol, ~]~D generics" plain
                                    (length (protocol-operations pr)))
                    :object pr
                    :action-fn (lambda () (invoke-command 'inspect-anything pr)))))
   (loop for s in (list-settings)
         collect (let ((sd s))
                   (make-palette-item
                    :kind :setting
                    :label (format nil "~:[setting ~;~]~S" plain (setting-name sd))
                    :detail (format nil "~:[~;setting ~]= ~S" plain (setting-display-value sd))
                    :object sd
                    :action-fn (lambda () (invoke-command 'inspect-anything sd)))))
   (loop for km in (list-keymaps)
         collect (let ((k km))
                   (make-palette-item
                    :kind :keymap
                    :label (format nil "~:[keymap ~;~]~S" plain (keymap-name k))
                    :detail (format nil "~:[~;keymap, ~]~D bindings" plain
                                    (hash-table-count (keymap-bindings k)))
                    :object k
                    :action-fn (lambda () (invoke-command 'inspect-anything k)))))))

(defun %engine-displays (engine)
  "The Wayland and XWayland display names that launched programs must be given."
  (values (ignore-errors (backend-display-name (engine-backend engine)))
          (ignore-errors (backend-xwayland-display (engine-backend engine)))))

(defun palette-refresh-candidates (app engine &optional editor-app)
  "Populate live candidates across commands, apps, windows, buffers, files, and registries."
  (multiple-value-bind (disp xdisp) (%engine-displays engine)
    (setf (%palette-all-items app)
          (append (%command-items engine)
                  (loop for ad in (list-applications)
                        unless (eq (application-name ad) 'command-palette)
                          collect (native-launch-item ad engine :command-palette-p t))
                  (%desktop-app-items disp xdisp)
                  (%window-items engine)
                  (%buffer-items editor-app)
                  (%firefox-items)
                  (%nyxt-items)
                  (%vault-items)
                  (%project-file-items)
                  (%discovery-items))
          (palette-query app) ""
          (palette-selected-index app) 0))
  (%refilter-palette app)
  (length (palette-results app)))

(defun palette-execute-selected (app win eng)
  "Execute the currently highlighted palette candidate and close the floating palette."
  (declare (ignore eng))
  (let* ((res (palette-results app))
         (idx (palette-selected-index app))
         (chosen (and res (< idx (length res)) (nth idx res))))
    ;; Close palette first so focus/layout changes apply cleanly to target
    (invoke-command 'close-window (window-entry win))
    (cond ((window-candidate-p chosen) (activate-window-item chosen))
          ((and chosen (functionp (palette-item-action-fn chosen)))
           (funcall (palette-item-action-fn chosen))))
    chosen))

(define-application command-palette
    (:title "Command Palette" :default-activity :dev)
  "Floating fuzzy launcher for commands, apps, files, windows, buffers, and live desktop registries."
  (make-instance 'command-palette-app))

;;; ---------------------------------------------------------------------------
;;; 3. Dedicated dmenu-Style Run Launcher (Super+Space / Super+r)
;;; ---------------------------------------------------------------------------

(defvar *path-bin-cache* nil)
(defvar *path-bin-scanned-p* nil)

(defun %split-colon-path (str)
  (let ((res '()) (start 0) (len (length str)))
    (loop for i from 0 to len do
      (when (or (= i len) (char= (char str i) #\:))
        (when (> i start)
          (push (subseq str start i) res))
        (setf start (1+ i))))
    (nreverse res)))

(defun refresh-path-executables ()
  "Scan $PATH directories once and cache sorted unique executable command names (dmenu_run style)."
  (let ((path-str (or (sb-ext:posix-getenv "PATH") "/usr/local/bin:/usr/bin:/bin"))
        (seen (make-hash-table :test #'equal))
        (bins '()))
    (dolist (dir (%split-colon-path path-str))
      (let ((dp (ignore-errors (uiop:ensure-directory-pathname dir))))
        (when dp
          (dolist (p (ignore-errors (directory (merge-pathnames (make-pathname :name :wild :type :wild) dp))))
            (unless (uiop:directory-pathname-p p)
              (let ((name (file-namestring p)))
                (when (and name (> (length name) 0) (not (gethash name seen)))
                  (setf (gethash name seen) t)
                  (push name bins))))))))
    (setf *path-bin-cache* (sort bins #'string<)
          *path-bin-scanned-p* t)
    *path-bin-cache*))

(defun list-path-executables ()
  (unless *path-bin-scanned-p*
    (refresh-path-executables))
  *path-bin-cache*)

(defun %spawn-raw-command (cmd-str display-name xdisplay-name)
  "Launch an arbitrary shell command line asynchronously with Generix's Wayland/XWayland env."
  (let ((env-args (build-desktop-env-args display-name xdisplay-name
                                          (list "/bin/sh" "-c" cmd-str))))
    (ignore-errors
      (sb-ext:run-program "/usr/bin/env" env-args :wait nil :output nil :error nil))
    cmd-str))

(defclass run-launcher-app (candidate-chooser)
  ((query          :initform ""  :accessor launcher-query :reader chooser-query)
   (all-items      :initform nil :accessor %launcher-all-items)
   (results        :initform nil :accessor launcher-results :reader chooser-results)
   (selected-index :initform 0   :accessor launcher-selected-index :reader chooser-index)
   (display-name   :initform ""  :accessor %launcher-display-name)
   (xdisplay-name  :initform ""  :accessor %launcher-xdisplay-name))
  (:documentation "Fast dmenu-style application & $PATH executable launcher (Super+Space / Super+r)."))

(defmethod app-title ((app run-launcher-app))
  (declare (ignore app))
  "Run Launcher (dmenu)")

(defun %refilter-launcher (app)
  ;; An actual multiword application name outranks a binary that matched only
  ;; the first word. Raw commands with arguments are preserved.
  (setf (launcher-results app) (%rank-candidates (%launcher-all-items app) (launcher-query app)
                                                 :bonus :launcher :limit 60 :reverse-ties t)
        (launcher-selected-index app) 0))

(defun launcher-refresh-candidates (app engine)
  "Collect native applications, workspace commands, XDG desktop entries and PATH executables."
  (multiple-value-bind (disp xdisp) (%engine-displays engine)
    (let ((desktop (%desktop-app-items disp xdisp)))
      (setf (%launcher-display-name app) (or disp "")
            (%launcher-xdisplay-name app) (or xdisp "")
            (%launcher-all-items app)
            (append (loop for ad in (list-applications) collect (native-launch-item ad engine))
                    (%menu-command-items)
                    desktop
                    (%path-items disp xdisp desktop))
            (launcher-query app) ""
            (launcher-selected-index app) 0)))
  (%refilter-launcher app)
  (length (launcher-results app)))

(defun launcher-execute-selected (app win eng &key force-raw-p)
  "Launch highlighted app/binary (or raw typed command if FORCE-RAW-P or arguments present)."
  (let* ((raw (string-trim '(#\Space #\Tab) (launcher-query app)))
         (res (launcher-results app))
         (idx (launcher-selected-index app))
         (chosen (and (not force-raw-p)
                      res (< idx (length res))
                      (or (null (position #\Space raw))
                          (and (member (palette-item-kind (nth idx res)) '(:app :cmd :desk))
                               (search raw (palette-item-label (nth idx res)) :test #'char-equal)))
                      (nth idx res))))
    (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
    (invoke-command 'close-window (window-entry win))
    (cond
      (chosen
       (when (functionp (palette-item-action-fn chosen))
         (funcall (palette-item-action-fn chosen)))
       chosen)
      ((> (length raw) 0)
       (%spawn-raw-command raw (%launcher-display-name app) (%launcher-xdisplay-name app))
       raw)
      (t nil))))

(defclass candidate-viewport (ui-chooser-viewport) ())

(defclass empty-results-label (ui-label) ())
(defmethod ui-render ((label empty-results-label) canvas theme root)
  (canvas-draw-text canvas (ui-label-text label) (+ 6 (ui-draw-x label root))
                    (+ 4 (ui-draw-y label root)) (theme-well-fg theme) :font :ui))

(defclass candidate-row (ui-chooser-row)
  ((app :initarg :app :reader row-app)
   (index :initarg :index :reader row-index))
  (:documentation "One ranked palette/launcher/Meta-Run candidate row backed by UI-CHOOSER-ROW."))

(defparameter *candidate-height* 25)

(defun candidate-badge (kind)
  "The bracketed category badge shown before a candidate of KIND."
  (case kind
    ((:app :desk :bin) "[APP]") (:cmd "[CMD]") ((:win :buf) "[WIN]") (:file "[FILE]")
    ((:firefox-tab :firefox-bookmark :firefox-history) "[FF]")
    ((:nyxt-tab :nyxt-bookmark :bookmark) "[NYXT]") (:vault "[VAULT]") (:setting "[SET]")
    ((:doc :proto :keymap) "[DOC]") (otherwise "[ITEM]")))

(defun candidate-badge-color (kind theme)
  "One colour per badge, taken from the theme so that it follows light and dark wells."
  (case kind
    ((:app :desk :bin) (theme-syn-str theme)) (:cmd (theme-syn-kw theme))
    ((:win :buf) (theme-syn-def theme)) (:file (theme-syn-num theme))
    ((:firefox-tab :firefox-bookmark :firefox-history :nyxt-tab :nyxt-bookmark :bookmark)
     (theme-err-fg theme))
    (:vault (theme-ok-fg theme))
    (:setting (theme-well-fg theme))
    (otherwise (theme-muted-fg theme))))

(defun candidate-chip-accent-color (kind theme)
  "Surface-aware accent underline colour for a Meta-Run filter chip on chrome."
  (case kind
    ((:app :desk :bin) (theme-chrome-ok-fg theme))
    (:cmd (theme-chrome-accent-fg theme))
    ((:win :buf) (theme-semantic-fg theme :def :surface :chrome))
    (:file (theme-chrome-warn-fg theme))
    ((:firefox-tab :firefox-bookmark :firefox-history :nyxt-tab :nyxt-bookmark :bookmark)
     (theme-chrome-err-fg theme))
    (:vault (theme-chrome-ok-fg theme))
    (:setting (bevel-ramp-fg (theme-chrome-ramp theme)))
    (otherwise (theme-chrome-muted-fg theme))))

(defmethod chooser-row-selected-p ((row candidate-row))
  (= (row-index row) (chooser-index (row-app row))))

(defmethod chooser-row-badge-color ((row candidate-row))
  (case (palette-item-kind (ui-object row))
    ((:app :desk :bin) #'theme-syn-str)
    (:cmd #'theme-syn-kw)
    ((:win :buf) #'theme-syn-def)
    (:file #'theme-syn-num)
    ((:firefox-tab :firefox-bookmark :firefox-history :nyxt-tab :nyxt-bookmark :bookmark)
     #'theme-err-fg)
    (:vault #'theme-ok-fg)
    (:setting #'theme-well-fg)
    (otherwise #'theme-muted-fg)))

(defmethod select-candidate ((app command-palette-app) index)
  (setf (palette-selected-index app) index))
(defmethod select-candidate ((app run-launcher-app) index)
  (setf (launcher-selected-index app) index))

(defmethod execute-candidate ((app command-palette-app) win engine raw-p)
  (declare (ignore raw-p))
  (palette-execute-selected app win engine))
(defmethod execute-candidate ((app run-launcher-app) win engine raw-p)
  (launcher-execute-selected app win engine :force-raw-p raw-p))

(defun activate-candidate (row)
  (let ((app (row-app row)))
    (select-candidate app (row-index row))
    (execute-candidate app (generix.ui::root-window (ui-app-root app)) (chooser-engine app) nil)))

(defun refresh-candidate-rows (app)
  (let* ((results (chooser-results app)) (count (length results)))
    (setf (ui-label-text (chooser-count-label app)) (format nil "~D ~A" count (if (= count 1) "match" "matches"))
          (ui-scroll-y (chooser-view app)) 0)
    (ui-rebuild-children
     (chooser-rows app)
     (if results
         (loop for item in results for index from 0
               collect (make-instance 'candidate-row :app app :index index
                                      :object item :ptype 'presentation-object
                                      :label (palette-item-label item)
                                      :badge (or (palette-item-badge item)
                                                 (candidate-badge (palette-item-kind item)))
                                      :detail (palette-item-detail item)
                                      :action #'activate-candidate))
         (list (make-instance 'empty-results-label :text (chooser-empty-text app)))))))

(defgeneric chooser-prompt (app)
  (:documentation "The label before the query field.")
  (:method ((app candidate-chooser)) "Search")
  (:method ((app run-launcher-app)) "Run"))

(defgeneric chooser-hint (app)
  (:documentation "The line of key and prefix hints below the candidates.")
  (:method ((app candidate-chooser))
    "> Commands     ! Apps     @ Files     # Windows & buffers     % Nyxt     ? Discover")
  (:method ((app run-launcher-app))
    "Tab / arrows   Select     Enter   Launch     Shift+Enter   Run exact     Esc   Close"))

(defgeneric chooser-empty-text (app)
  (:documentation "What the candidate list says when nothing matches.")
  (:method ((app candidate-chooser)) "No matching candidates")
  (:method ((app run-launcher-app)) "Enter runs the typed command"))

(defgeneric chooser-header-nodes (app)
  (:documentation "Widgets placed above the query row.")
  (:method ((app candidate-chooser)) nil))

(defgeneric chooser-panel-class (app)
  (:documentation "The class of the stack that holds the whole dialog.")
  (:method ((app candidate-chooser)) 'ui-vstack))

(defmethod (setf palette-results) :after (items (app command-palette-app))
  (refresh-candidate-rows app))
(defmethod (setf launcher-results) :after (items (app run-launcher-app))
  (refresh-candidate-rows app))

(defun reveal-selection (app index)
  (let* ((view (chooser-view app)) (offset (ui-scroll-y view))
         (row-h (max *candidate-height* (1+ (ui-control-height))))
         (height (max row-h (generix.ui::viewport-height view)))
         (y (* index row-h)))
    (setf (ui-scroll-y view) (max 0 (min y (max offset (- (+ y row-h) height)))))))

(defmethod (setf palette-selected-index) :after (index (app command-palette-app))
  (reveal-selection app index))
(defmethod (setf launcher-selected-index) :after (index (app run-launcher-app))
  (reveal-selection app index))

(defun sync-query-field (app text)
  (let ((field (chooser-field app)))
    (unless (eq text (ui-value field))
      (setf (ui-value field) text)
      (ui-text-set-caret field (length text) nil))))

(defmethod (setf palette-query) :after (text (app command-palette-app))
  (sync-query-field app text))
(defmethod (setf launcher-query) :after (text (app run-launcher-app))
  (sync-query-field app text))

(defmethod edit-query ((app command-palette-app) text)
  (setf (palette-query app) text)
  (%refilter-palette app))
(defmethod edit-query ((app run-launcher-app) text)
  (setf (launcher-query app) text)
  (%refilter-launcher app))

(defgeneric chooser-input-row (app field)
  (:documentation "The horizontal strip holding the prompt, query field, optional badges, and match count.")
  (:method ((app candidate-chooser) field)
    (make-instance 'ui-hstack :padding 0 :children
      (list (make-instance 'ui-label :text (chooser-prompt app))
            field (chooser-count-label app)))))

(defgeneric chooser-make-hint-label (app)
  (:documentation "Construct the footer hint label widget for APP.")
  (:method ((app candidate-chooser))
    (make-instance 'ui-label :text (chooser-hint app))))

(defun initialize-chooser-view (app)
  (let* ((field (chooser-field app))
         (view (make-instance 'candidate-viewport :weight 1 :children (list (chooser-rows app)))))
    (setf (chooser-view app) view)
    (ui-attach (ui-app-root app)
      (make-instance (chooser-panel-class app) :padding 8 :gap 5 :children
        (append (chooser-header-nodes app)
                (list (chooser-input-row app field)
                      view
                      (setf (chooser-hint-label app) (chooser-make-hint-label app))))))
    (sync-query-field app (chooser-query app))
    (refresh-candidate-rows app)
    (reveal-selection app (chooser-index app))
    (ui-focus (ui-app-root app) field)))

(defmethod shared-initialize :after ((app candidate-chooser) slots &key)
  (when (or (eq slots t) (member 'field slots))
    (initialize-chooser-view app)))

(defmethod app-pointer-button :before ((app candidate-chooser) win eng x y button state mods)
  (setf (chooser-engine app) eng))

(defmethod app-handle-scroll ((app candidate-chooser) win eng dx dy discrete)
  (let ((delta (normalize-scroll-steps dy discrete)) (count (length (chooser-results app))))
    (when (and (plusp count) (not (zerop delta)))
      (select-candidate app (max 0 (min (1- count) (+ (chooser-index app) delta))))
      t)))

(defmethod app-handle-click ((app candidate-chooser) win eng box)
  (let ((index (position (presentation-box-object box) (chooser-results app))))
    (when index
      (select-candidate app index)
      (execute-candidate app win eng nil))))

(defmethod app-handle-key ((app candidate-chooser) win eng kc ks mods state)
  (when (= state +hal-key-pressed+)
    (let* ((ctrl (logbitp 2 mods)) (count (length (chooser-results app)))
           (delta (cond ((or (= ks #xff54) (and ctrl (member ks '(#x6e #x6a)))
                             (and (= ks #xff09) (typep app 'run-launcher-app))) 1)
                        ((or (= ks #xff52) (and ctrl (member ks '(#x70 #x6b)))) -1))))
      (cond ((= ks #xff1b)
             (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
             (invoke-command 'close-window (window-entry win)) t)
            ((= ks #xff0d) (execute-candidate app win eng (logbitp 0 mods)) t)
            (delta
             (when (plusp count) (select-candidate app (mod (+ (chooser-index app) delta) count)))
             t)
            (t
             (let* ((field (chooser-field app)) (old (ui-value field))
                    (generix.ui::*input-engine* eng)
                    (handled (ui-handle-key field kc ks mods state)))
               (when handled
                 (ui-focus (ui-app-root app) field)
                 (unless (eq old (ui-value field)) (edit-query app (ui-value field))))
               handled))))))

(defmethod app-repeatable-key-p ((app candidate-chooser) ks mods)
  (or (and (zerop mods) (member ks '(#xff52 #xff54))) (call-next-method)))

(define-application run-launcher
    (:title "Run Launcher (dmenu)" :default-activity :dev)
  "Launch native apps, workspace commands, installed desktop entries and PATH executables."
  (make-instance 'run-launcher-app))

;;; ---------------------------------------------------------------------------
;;; 4. Meta-Run: one dialog for applications, commands, windows, files, Nyxt
;;;    and documentation (see docs/UI_GLOSSARY.md)
;;; ---------------------------------------------------------------------------

(defparameter *meta-run-categories*
  '((:all   "All"   nil nil)
    (:apps  "Apps"  #\! (:app :desk :bin))
    (:cmds  "Cmds"  #\> (:cmd))
    (:wins  "Wins"  #\# (:win :buf))
    (:files "Files" #\@ (:file))
    (:nyxt  "Web"   #\% (:nyxt-tab :nyxt-bookmark :firefox-tab :firefox-bookmark :firefox-history))
    (:docs  "Docs"  #\? (:doc :proto :setting :keymap)))
  "Meta-Run's filters in chip order: key, chip label, prefix character and the
candidate kinds it admits. :ALL has no prefix and admits every kind.")

(defparameter *meta-run-result-limit* 80
  "The most candidates Meta-Run lists for one query.")

(defvar *meta-run-categories-cache* nil)
(defvar *meta-run-categories-cache-gen* -1)
(defvar *meta-run-categories-cache-base* nil)

(defun meta-run-categories ()
  "Return the effective list of Meta-Run categories in chip order: the built-in
*META-RUN-CATEGORIES* followed by any custom categories registered via
DEFINE-META-RUN-PROVIDER. Cached per provider-registry generation (0 B when unchanged)."
  (let ((gen generix.protocol::*meta-run-providers-generation*))
    (when (and *meta-run-categories-cache*
               (= gen *meta-run-categories-cache-gen*)
               (eq *meta-run-categories-cache-base* *meta-run-categories*))
      (return-from meta-run-categories *meta-run-categories-cache*))
    (let ((cats (copy-list *meta-run-categories*))
          (custom '()))
      (dolist (p (list-meta-run-providers))
        (let ((cat (meta-run-provider-category p)))
          (when (and cat (not (eq cat :all)) (not (assoc cat cats)))
            (let ((existing (assoc cat custom)))
              (if existing
                  (progn
                    (when (and (null (second existing)) (meta-run-provider-category-label p))
                      (setf (second existing) (meta-run-provider-category-label p)))
                    (when (and (null (third existing)) (meta-run-provider-prefix p))
                      (setf (third existing) (meta-run-provider-prefix p))))
                  (push (list cat
                              (meta-run-provider-category-label p)
                              (meta-run-provider-prefix p)
                              nil)
                        custom))))))
      (dolist (entry custom)
        (unless (second entry)
          (setf (second entry) (string-capitalize (symbol-name (first entry))))))
      (setf *meta-run-categories-cache* (append cats (nreverse custom))
            *meta-run-categories-cache-gen* gen
            *meta-run-categories-cache-base* *meta-run-categories*)
      *meta-run-categories-cache*)))

(defun meta-run-parse-query (query)
  "Return the category that QUERY's prefix character names, and the search term.
Built-in prefixes take precedence; custom provider prefixes are resolved dynamically.
A query without a recognized prefix searches every category (:ALL)."
  (let* ((raw (string-left-trim '(#\Space #\Tab) query))
         (entry (and (plusp (length raw))
                     (find (char raw 0) (meta-run-categories) :key #'third))))
    (values (if entry (first entry) :all)
            (string-trim '(#\Space #\Tab) (if entry (subseq raw 1) raw)))))

;;; Home files. A bounded scan of the home directory and the directories directly
;;; in it, kept until REFRESH-HOME-FILES is called again.

(defvar *home-file-cache* nil)
(defvar *home-file-scanned-p* nil)
(defparameter *home-file-limit* 600 "The most home files Meta-Run offers.")
(defparameter *home-file-types*
  '("lisp" "asd" "sexp" "el" "scm" "md" "txt" "org" "log" "csv" "json" "toml" "yaml" "yml"
    "xml" "html" "css" "js" "ts" "py" "rs" "c" "h" "cpp" "hpp" "sh" "fish" "zsh" "lua"
    "nix" "mk" "conf" "cfg" "ini")
  "File types that open as text. A file without a type, such as a Makefile, also counts.")

(defun refresh-home-files ()
  "List text files in the home directory and in each directory directly inside it.
Hidden names are skipped. Returns a list of (label . pathname), the label
starting with ~/."
  (let* ((home (user-homedir-pathname)) (prefix (namestring home)) (files '()) (count 0))
    (labels ((hidden-p (name) (or (not (stringp name)) (zerop (length name)) (char= #\. (char name 0))))
             (text-p (path)
               (let ((type (pathname-type path)))
                 (or (null type) (member type *home-file-types* :test #'string-equal))))
             (label (path)
               (let ((full (namestring path)))
                 (if (eql 0 (search prefix full))
                     (concatenate 'string "~/" (subseq full (length prefix)))
                     full)))
             (scan (directory quota)
               (loop for path in (sort (copy-list (ignore-errors (uiop:directory-files directory)))
                                       #'string< :key #'namestring)
                     while (and (plusp quota) (< count *home-file-limit*))
                     do (when (and (not (hidden-p (file-namestring path))) (text-p path))
                          (push (cons (label path) path) files)
                          (incf count)
                          (decf quota)))))
      (scan home 200)
      (dolist (directory (sort (copy-list (ignore-errors (uiop:subdirectories home)))
                               #'string< :key #'namestring))
        (unless (hidden-p (car (last (pathname-directory directory))))
          (scan directory 60))))
    (setf *home-file-cache* (nreverse files)
          *home-file-scanned-p* t)
    *home-file-cache*))

(defun list-home-files ()
  (unless *home-file-scanned-p*
    (refresh-home-files))
  *home-file-cache*)

(defun %home-file-items ()
  (loop for (label . path) in (list-home-files)
        collect (%file-item label path "Home file")))

;;; libreadline editing delegates to GENERIX.UI:READLINE-EDIT-TEXT and UI-READLINE-INPUT.

(defun readline-edit (text cursor keysym mods &optional (kill ""))
  "Apply one libreadline chord to TEXT at CURSOR via GENERIX.UI:READLINE-EDIT-TEXT."
  (generix.ui:readline-edit-text text cursor keysym mods kill))

(defclass meta-run-field (ui-readline-input) ()
  (:default-initargs :always-caret-p t :reticle-p t)
  (:documentation "The Meta-Run query: a toolkit UI-READLINE-INPUT with solid cursor and reticle."))

;;; ---------------------------------------------------------------------------
;;; Chroma Lithograph Command Matrix Styling & Zero-Cons Target Lighting Bridge
;;; ---------------------------------------------------------------------------

(defconstant +target-light-max-rects+ 32)

(defvar *tier1-clear-target-lights-sym* nil)
(defvar *tier1-add-target-light-sym* nil)

(defun %tier1-clear-target-light-rects ()
  "Safely invoke GENERIX.TIER1:CLEAR-TARGET-LIGHT-RECTS when loaded (0 B when cached)."
  (let ((sym (or *tier1-clear-target-lights-sym*
                 (let ((s (find-symbol "CLEAR-TARGET-LIGHT-RECTS" :generix.tier1)))
                   (when (and s (fboundp s))
                     (setf *tier1-clear-target-lights-sym* s))))))
    (when (and sym (fboundp sym))
      (funcall sym)
      t)))

(defun %tier1-add-target-light-rect (x y w h rgba)
  "Safely invoke GENERIX.TIER1:ADD-TARGET-LIGHT-RECT when loaded (0 B when cached)."
  (let ((sym (or *tier1-add-target-light-sym*
                 (let ((s (find-symbol "ADD-TARGET-LIGHT-RECT" :generix.tier1)))
                   (when (and s (fboundp s))
                     (setf *tier1-add-target-light-sym* s))))))
    (when (and sym (fboundp sym))
      (funcall sym (float x 1.0f0) (float y 1.0f0) (float w 1.0f0) (float h 1.0f0) rgba)
      t)))

(defvar *slot-badge-label-cache* (make-hash-table :test #'eq)
  "Interned SLOT: <PTYPE> strings keyed by presentation-type symbol (0 B after warmup).")

(defvar *ctx-badge-label-cache* (make-hash-table :test #'eq)
  "Interned CTX: <PTYPE> strings keyed by presentation-type symbol (0 B after warmup).")

(defun %slot-badge-label (ptype)
  (when ptype
    (or (gethash ptype *slot-badge-label-cache*)
        (setf (gethash ptype *slot-badge-label-cache*)
              (format nil "SLOT: ~A" (symbol-name ptype))))))

(defun %ctx-badge-label (ptype)
  (when ptype
    (or (gethash ptype *ctx-badge-label-cache*)
        (setf (gethash ptype *ctx-badge-label-cache*)
              (let ((name (symbol-name ptype)))
                (cond
                  ((string-equal name "DESKTOP-WINDOW") "CTX: WINDOW")
                  ((string-equal name "DESKTOP-ACTIVITY") "CTX: ACTIVITY")
                  ((string-equal name "PRESENTATION-OBJECT") "CTX: OBJECT")
                  (t (format nil "CTX: ~A" (truncate-text name 14)))))))))

(defparameter *litho-default-hint*
  "Tab: category · Enter: execute · Shift+Enter: raw · Esc: close")

(defparameter *litho-window-unlit-hint*
  "Enter: jump to window · Shift+Enter: bring here · Esc: close")

(defparameter *litho-window-lit-hint*
  "1 LIVE TARGET LIT · Enter: jump to window · Shift+Enter: bring here · Esc: close")

(defparameter *litho-lit-hint-table*
  (let ((vec (make-array (1+ +target-light-max-rects+) :initial-element nil)))
    (setf (aref vec 0) *litho-default-hint*
          (aref vec 1) "1 LIVE TARGET LIT · Tab: category · Enter: execute · Esc: close")
    (loop for i from 2 to +target-light-max-rects+ do
      (setf (aref vec i)
            (format nil "~D LIVE TARGETS LIT · Tab: category · Enter: execute · Esc: close" i)))
    vec)
  "Pre-allocated footer hint strings for 0..32 lit presentation targets (0 B GC).")

(defun %draw-dashed-rect (canvas x y w h rgba &key (dash 4) (gap 3))
  "Draw a crisp 1px dashed rectangular border on CANVAS with 0 B allocation."
  (when (and (> w 1) (> h 1))
    (let ((step (+ dash gap))
          (x2 (+ x w))
          (y2 (+ y h)))
      (loop for cx = x then (+ cx step)
            while (< cx x2)
            for seg = (min dash (- x2 cx)) do
              (canvas-fill-rect canvas cx y seg 1 rgba)
              (canvas-fill-rect canvas cx (1- y2) seg 1 rgba))
      (loop for cy = y then (+ cy step)
            while (< cy y2)
            for seg = (min dash (- y2 cy)) do
              (canvas-fill-rect canvas x cy 1 seg rgba)
              (canvas-fill-rect canvas (1- x2) cy 1 seg rgba)))))

(defclass meta-run-prompt-label (ui-label) ()
  (:documentation "Command Matrix prompt: 'Run' in Motif themes, bold vermilion 'λ >' in Litho."))

(defmethod ui-measure ((n meta-run-prompt-label) w h)
  (declare (ignore w h))
  (if (litho-theme-p (active-theme))
      (values (+ 12 (measure-text "λ >" :font :mono-bold)) (ui-control-height))
      (call-next-method)))

(defmethod ui-render ((n meta-run-prompt-label) canvas theme root)
  (if (litho-theme-p theme)
      (let* ((x (ui-draw-x n root))
             (y (ui-draw-y n root))
             (h (ui-h n)))
        (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font :mono-bold)
          (declare (ignore _cw _asc))
          (canvas-draw-text canvas "λ >" (+ x 4) (+ y (max 1 (floor (- h ch) 2)))
                            (theme-signal-accent theme) :font :mono-bold)))
      (call-next-method)))

(defclass meta-run-slot-badge (ui-label)
  ((app :initarg :app :reader badge-app)
   (ptype :initarg :ptype :initform nil :accessor badge-ptype))
  (:default-initargs :font :mono-small :visible-p nil)
  (:documentation "Live dashed/framed SLOT: <PTYPE> presentation-type badge in the Litho Command Matrix."))

(defmethod ui-measure ((badge meta-run-slot-badge) w h)
  (declare (ignore w h))
  (let ((text (ui-label-text badge)))
    (values (if (plusp (length text))
                (+ 18 (measure-text text :font :mono-small))
                0)
            (ui-control-height))))

(defmethod ui-render ((badge meta-run-slot-badge) canvas theme root)
  (when (and (litho-theme-p theme) (plusp (length (ui-label-text badge))))
    (let* ((x (ui-draw-x badge root))
           (y (ui-draw-y badge root))
           (w (ui-w badge))
           (h (ui-h badge))
           (ptype (badge-ptype badge))
           (accent (theme-presentation-accent theme (or ptype 'presentation-object)))
           (fg (bevel-ramp-fg (theme-chrome-ramp theme))))
      (canvas-fill-rect canvas x y w h (theme-surface-2 theme))
      (%draw-dashed-rect canvas x y w h accent :dash 4 :gap 3)
      (when (and (> w 8) (> h 4))
        (canvas-fill-rect canvas (+ x 3) (+ y 3) 3 (- h 6) accent))
      (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font :mono-small)
        (declare (ignore _cw _asc))
        (with-widget-clip (canvas (+ x 8) y (max 0 (- w 12)) h)
          (canvas-draw-text canvas (ui-label-text badge)
                            (+ x 10) (+ y (max 1 (floor (- h ch) 2)))
                            fg :font :mono-small))))))

(defclass meta-run-context-badge (ui-label)
  ((app :initarg :app :reader badge-app)
   (ptype :initarg :ptype :initform nil :accessor badge-ptype))
  (:default-initargs :font :mono-small :visible-p nil)
  (:documentation "Subtle presentation context badge when Meta-Run opens over a hovered object or focused window."))

(defmethod ui-measure ((badge meta-run-context-badge) w h)
  (declare (ignore w h))
  (let ((text (ui-label-text badge)))
    (values (if (plusp (length text))
                (+ 18 (measure-text text :font :mono-small))
                0)
            (ui-control-height))))

(defmethod ui-render ((badge meta-run-context-badge) canvas theme root)
  (when (and (litho-theme-p theme) (plusp (length (ui-label-text badge))))
    (let* ((x (ui-draw-x badge root))
           (y (ui-draw-y badge root))
           (w (ui-w badge))
           (h (ui-h badge))
           (ptype (badge-ptype badge))
           (accent (theme-presentation-accent theme (or ptype 'presentation-object)))
           (fg (theme-muted-fg theme)))
      (canvas-fill-rect canvas x y w h (theme-surface-2 theme))
      (when (and (> w 1) (> h 1))
        (canvas-stroke-rect canvas x y w h 1 (theme-rule-muted theme)))
      (when (and (> w 10) (> h 6))
        (canvas-fill-rect canvas (+ x 4) (+ y (floor (- h 4) 2)) 4 4 accent))
      (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font :mono-small)
        (declare (ignore _cw _asc))
        (with-widget-clip (canvas (+ x 10) y (max 0 (- w 14)) h)
          (canvas-draw-text canvas (ui-label-text badge)
                            (+ x 11) (+ y (max 1 (floor (- h ch) 2)))
                            fg :font :mono-small))))))

(defclass meta-run-input-strip (ui-hstack) ()
  (:documentation "Meta-Run query strip: plain UI-HSTACK in Motif, surface-0 strip with 2px hairline rule in Litho."))

(defmethod ui-measure ((strip meta-run-input-strip) w h)
  (if (litho-theme-p (active-theme))
      (multiple-value-bind (cw ch) (call-next-method strip (max 0 (- w 12)) (max 0 (- h 10)))
        (values (+ cw 12) (+ ch 10)))
      (call-next-method)))

(defmethod ui-layout ((strip meta-run-input-strip) x y w h)
  (if (litho-theme-p (active-theme))
      (call-next-method strip (+ x 6) (+ y 4) (max 0 (- w 12)) (max 0 (- h 10)))
      (call-next-method)))

(defmethod ui-render ((strip meta-run-input-strip) canvas theme root)
  (when (litho-theme-p theme)
    (let ((x (ui-draw-x strip root))
          (y (ui-draw-y strip root))
          (w (ui-w strip))
          (h (ui-h strip)))
      (canvas-fill-rect canvas x y w h (theme-surface-0 theme))
      (when (and (> w 0) (>= h 2))
        (canvas-fill-rect canvas x (+ y h -2) w 2 (theme-hairline theme)))))
  (call-next-method))

(defclass meta-run-hint-label (ui-label)
  ((app :initarg :app :reader hint-label-app))
  (:documentation "Meta-Run footer hint bar: plain UI-LABEL in Motif, surface-0 bar with live target status in Litho."))

(defmethod ui-measure ((n meta-run-hint-label) w h)
  (declare (ignore w h))
  (if (litho-theme-p (active-theme))
      (values 0 (max 22 (+ (ui-control-height) 2)))
      (call-next-method)))

;;; The dialog

(defclass meta-run-app (candidate-chooser)
  ((field            :initform (make-instance 'meta-run-field :weight 1))
   (query            :initform ""  :accessor meta-run-query :reader chooser-query)
   (all-items        :initform nil :accessor %meta-run-all-items)
   (results          :initform nil :accessor meta-run-results :reader chooser-results)
   (selected-index   :initform 0   :accessor meta-run-selected-index :reader chooser-index)
   (category         :initform :all :reader meta-run-category)
   (explicit-category :initform nil :accessor %meta-run-explicit-category)
   (header           :initform nil :accessor %meta-run-header)
   (categories-gen   :initform -1  :accessor %meta-run-categories-gen)
   (chips            :initform nil :accessor %meta-run-chips)
   (display-name     :initform ""  :accessor %meta-run-display-name)
   (xdisplay-name    :initform ""  :accessor %meta-run-xdisplay-name)
   (lit-target-count :initform 0   :accessor meta-run-lit-target-count)
   (target-ptype     :initform nil :accessor meta-run-target-ptype)
   (context-object   :initform nil :reader meta-run-context-object)
   (context-ptype    :initform nil :reader meta-run-context-ptype)
   (context-badge    :initform nil :accessor %meta-run-context-badge)
   (slot-badge       :initform nil :accessor %meta-run-slot-badge)
   (litho-hint-text  :initform *litho-default-hint* :accessor %meta-run-litho-hint-text))
  (:documentation "Meta-Run: the unified fuzzy dialog for applications and PATH
executables, commands, open windows and buffers, files, Nyxt tabs and bookmarks,
and Lisp documentation. The query's prefix character selects the category; the
chips above the query show it and change it. Under Chroma Lithograph themes it
anchors above the bottom Instrument Plinth as the Command Matrix with live
presentation Target Lighting."))

(defmethod ui-render ((n meta-run-hint-label) canvas theme root)
  (if (litho-theme-p theme)
      (let* ((x (ui-draw-x n root))
             (y (ui-draw-y n root))
             (w (ui-w n))
             (h (ui-h n))
             (app (hint-label-app n))
             (lit (and app (meta-run-lit-target-count app)))
             (lit-p (and lit (plusp lit)))
             (text (ui-label-text n)))
        (canvas-fill-rect canvas x y w h (theme-surface-0 theme))
        (when (and (> w 0) (> h 0))
          (canvas-fill-rect canvas x y w 1 (theme-rule-muted theme)))
        (when (and lit-p (> w 14) (> h 6))
          (canvas-fill-rect canvas (+ x 6) (+ y (floor (- h 5) 2)) 5 5 (theme-signal-accent theme)))
        (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font :mono-small)
          (declare (ignore _cw _asc))
          (let ((tx (+ x (if lit-p 16 6))))
            (with-widget-clip (canvas tx (+ y 1) (max 0 (- (+ x w) tx 6)) (max 0 (- h 1)))
              (canvas-draw-text canvas text tx (+ y (max 2 (floor (- h ch) 2)))
                                (theme-muted-fg theme) :font :mono-small)))))
      (call-next-method)))

(defmethod app-title ((app meta-run-app))
  (declare (ignore app))
  "Meta-Run")

(defmethod chooser-prompt ((app meta-run-app)) "Run")

(defmethod chooser-input-row ((app meta-run-app) field)
  (let ((prompt (make-instance 'meta-run-prompt-label :text (chooser-prompt app)))
        (ctx-badge (make-instance 'meta-run-context-badge :app app :visible-p nil))
        (slot-badge (make-instance 'meta-run-slot-badge :app app :visible-p nil)))
    (setf (%meta-run-context-badge app) ctx-badge
          (%meta-run-slot-badge app) slot-badge)
    (make-instance 'meta-run-input-strip :padding 0 :children
      (list prompt field ctx-badge slot-badge (chooser-count-label app)))))

(defmethod chooser-make-hint-label ((app meta-run-app))
  (make-instance 'meta-run-hint-label :app app :text (chooser-hint app)))

(defmethod chooser-hint ((app meta-run-app))
  (let ((sel (nth (meta-run-selected-index app) (meta-run-results app))))
    (cond
      ((parked-window-candidate-p sel)
       "Enter  Recall here   Esc  Leave parked")
      ((litho-theme-p (active-theme))
       (%meta-run-litho-hint-text app))
      ((vault-candidate-p sel)
       (if (functionp (palette-item-ctrl-action-fn sel))
           *vault-totp-hint*
           *vault-hint*))
      ((window-candidate-p sel)
       "Enter  Jump to Window   Shift+Enter  Bring Here   Esc  Close")
      (t
       "! Apps   > Cmds   # Wins   @ Files   % Nyxt   ? Docs      Tab  Filter    Enter  Run    Shift+Enter  Run as typed    Esc  Close"))))

(defun sync-meta-run-hint (app)
  (let ((label (or (chooser-hint-label app)
                   ;; An already-open chooser can predate the hint slot on reload.
                   (let ((panel (first (ui-children (ui-app-root app)))))
                     (when panel (setf (chooser-hint-label app) (car (last (ui-children panel))))))))
        (text (chooser-hint app)))
    (when (and label (not (equal (ui-label-text label) text)))
      (setf (ui-label-text label) text))))

(defun %sync-meta-run-badges (app litho-p target-ptype)
  "Update the Litho SLOT: <PTYPE> and CTX: <PTYPE> badges without needless invalidation."
  (let ((slot-badge (%meta-run-slot-badge app)))
    (when slot-badge
      (let* ((show-p (and litho-p (not (null target-ptype))))
             (label (if show-p (or (%slot-badge-label target-ptype) "") "")))
        (unless (eq (badge-ptype slot-badge) target-ptype)
          (setf (badge-ptype slot-badge) target-ptype)
          (ui-invalidate slot-badge))
        (unless (equal (ui-label-text slot-badge) label)
          (setf (ui-label-text slot-badge) label))
        (unless (eq (ui-visible-p slot-badge) show-p)
          (setf (ui-visible-p slot-badge) show-p)))))
  (let ((ctx-badge (%meta-run-context-badge app)))
    (when ctx-badge
      (let* ((ctx-ptype (meta-run-context-ptype app))
             (show-p (and litho-p (not (null ctx-ptype))))
             (label (if show-p (or (%ctx-badge-label ctx-ptype) "") "")))
        (unless (eq (badge-ptype ctx-badge) ctx-ptype)
          (setf (badge-ptype ctx-badge) ctx-ptype)
          (ui-invalidate ctx-badge))
        (unless (equal (ui-label-text ctx-badge) label)
          (setf (ui-label-text ctx-badge) label))
        (unless (eq (ui-visible-p ctx-badge) show-p)
          (setf (ui-visible-p ctx-badge) show-p))))))

(defun meta-run-clear-target-lighting (app &optional engine)
  "Clear all live Tier-1 presentation target-lighting rects and reset APP's lit count."
  (%tier1-clear-target-light-rects)
  (let* ((old-count (if (typep app 'meta-run-app) (meta-run-lit-target-count app) 0))
         (eng (or engine (and (typep app 'candidate-chooser) (chooser-engine app))
                  (and generix.session:*active-session*
                       (generix.session:session-engine generix.session:*active-session*)))))
    (when (typep app 'meta-run-app)
      (setf (meta-run-lit-target-count app) 0
            (%meta-run-litho-hint-text app) *litho-default-hint*))
    (when (and eng (plusp old-count))
      (engine-mark-dirty eng))
    0))

(defun %emit-front-panel-box-lights (eng fp predicate accent count)
  "Emit target-light rects for Front Panel hit-boxes satisfying PREDICATE (up to cap).
Handles both screen-space hit-boxes (from PAINT-FRONT-PANEL) and panel-local coords."
  (when (and fp (< count +target-light-max-rects+))
    (let* ((fp-rect (and eng (engine-front-panel-rect eng)))
           (fp-x (if fp-rect (truncate (aref fp-rect 0)) 0))
           (fp-y (if fp-rect (truncate (aref fp-rect 1)) 0))
           (fp-h (if fp-rect (truncate (aref fp-rect 3)) 0)))
      (dolist (box (generix.front-panel:front-panel-hit-boxes fp))
        (when (>= count +target-light-max-rects+)
          (return))
        (when (funcall predicate box)
          (let* ((bx (presentation-box-x box))
                 (by (presentation-box-y box))
                 (bw (presentation-box-w box))
                 (bh (presentation-box-h box))
                 (local-p (and (plusp fp-h) (plusp fp-y) (>= by 0) (< by fp-h) (< by fp-y)))
                 (sx (if local-p (+ fp-x bx) bx))
                 (sy (if local-p (+ fp-y by) by)))
            (when (and (plusp bw) (plusp bh))
              (%tier1-add-target-light-rect sx sy bw bh accent)
              (incf count)))))))
  count)

(defun %emit-visible-window-lights (eng accent count)
  "Emit target-light rects for all visible non-chooser windows on the current Activity."
  (when (and eng (< count +target-light-max-rects+))
    (dolist (surf (engine-list-active-surfaces eng))
      (when (>= count +target-light-max-rects+)
        (return))
      (unless (member (surface-entry-app-id surf) *chooser-app-ids* :test #'string=)
        (let ((w (surface-entry-width surf))
              (h (surface-visible-height surf)))
          (when (and (surface-entry-active-p surf) (plusp w) (plusp h))
            (%tier1-add-target-light-rect (surface-entry-x surf) (surface-entry-y surf) w h accent)
            (incf count))))))
  count)

(defun meta-run-update-target-lighting (app)
  "Refresh live desktop Presentation Target Lighting rects for APP's highlighted candidate.
Active only under LITHO-THEME-P; returns the count of lit desktop targets."
  (let* ((theme (active-theme))
         (litho-p (litho-theme-p theme))
         (eng (chooser-engine app))
         (old-count (meta-run-lit-target-count app))
         (results (meta-run-results app))
         (index (meta-run-selected-index app))
         (selected (and results (< index (length results)) (nth index results)))
         (win-cand-p (window-candidate-p selected))
         (cmd-ptype (%candidate-target-ptype selected))
         (effective-ptype (or cmd-ptype (and win-cand-p 'desktop-window)))
         (count 0))
    (%tier1-clear-target-light-rects)
    (setf (meta-run-target-ptype app) effective-ptype)
    (%sync-meta-run-badges app litho-p effective-ptype)
    (when (and litho-p eng selected)
      (let* ((accent (theme-signal-accent theme))
             (fp (and generix.session:*active-session*
                      (generix.session:session-front-panel generix.session:*active-session*))))
        (cond
          (win-cand-p
           (let ((surf (candidate-window-entry eng selected)))
             (when (and surf
                        (surface-entry-active-p surf)
                        (eq (surface-entry-activity surf) (engine-active-activity eng))
                        (not (member (surface-entry-app-id surf) *chooser-app-ids* :test #'string=)))
               (let ((w (surface-entry-width surf))
                     (h (surface-visible-height surf)))
                 (when (and (plusp w) (plusp h))
                   (%tier1-add-target-light-rect (surface-entry-x surf) (surface-entry-y surf) w h accent)
                   (setf count 1))))))
          ((and cmd-ptype (presentation-subtypep cmd-ptype 'desktop-window))
           (setf count (%emit-visible-window-lights eng accent count)))
          ((and cmd-ptype (presentation-subtypep cmd-ptype 'desktop-activity))
           (setf count (%emit-front-panel-box-lights
                        eng fp (lambda (box) (eq (presentation-box-ptype box) 'desktop-activity))
                        accent count)))
          ((eq cmd-ptype 'presentation-object)
           (setf count (%emit-visible-window-lights eng accent count))
           (setf count (%emit-front-panel-box-lights eng fp (constantly t) accent count)))
          (cmd-ptype
           (setf count (%emit-front-panel-box-lights
                        eng fp (lambda (box)
                                 (let ((bptype (presentation-box-ptype box)))
                                   (and bptype (presentation-subtypep bptype cmd-ptype))))
                        accent count))))))
    (setf (meta-run-lit-target-count app) count
          (%meta-run-litho-hint-text app)
          (cond
            ((vault-candidate-p selected)
             (if (functionp (palette-item-ctrl-action-fn selected))
                 *vault-totp-hint*
                 *vault-hint*))
            (win-cand-p (if (plusp count) *litho-window-lit-hint* *litho-window-unlit-hint*))
            (t (aref *litho-lit-hint-table* (min count +target-light-max-rects+)))))
    (when (and eng (or (plusp count) (plusp old-count)))
      (engine-mark-dirty eng))
    count))

(defmethod chooser-empty-text ((app meta-run-app))
  (if (member (meta-run-category app) '(:all :apps))
      "Enter runs the typed command"
      "No matching candidates"))

(defun %refilter-meta-run (app)
  (multiple-value-bind (parsed-cat term) (meta-run-parse-query (meta-run-query app))
    (let* ((cats (meta-run-categories))
           (explicit (%meta-run-explicit-category app))
           (category (cond
                       ((not (eq parsed-cat :all))
                        (setf (%meta-run-explicit-category app) nil)
                        parsed-cat)
                       ((and explicit (assoc explicit cats))
                        explicit)
                       (t
                        (setf (%meta-run-explicit-category app) nil)
                        :all))))
      (unless (eq category (meta-run-category app))
        (setf (slot-value app 'category) category)
        (mapc #'ui-invalidate (%meta-run-chips app)))
      (setf (meta-run-results app)
            (%rank-candidates (%meta-run-all-items app) term
                              :kinds (fourth (assoc category cats))
                              :bonus :blend :strict-detail t :limit *meta-run-result-limit*
                              :context-ptype (meta-run-context-ptype app)
                              :category category
                              :filter-category-p t)
            (meta-run-selected-index app) 0))))

(defmethod select-candidate ((app meta-run-app) index)
  (setf (meta-run-selected-index app) index))
(defmethod (setf meta-run-results) :after (items (app meta-run-app))
  "Refresh the retained rows, target lighting, and contextual keyboard hint."
  (declare (ignore items))
  (refresh-candidate-rows app)
  (meta-run-update-target-lighting app)
  (sync-meta-run-hint app))
(defmethod (setf meta-run-selected-index) :after (index (app meta-run-app))
  "Reveal the selected row, update target lighting, and refresh the keyboard hint."
  (reveal-selection app index)
  (meta-run-update-target-lighting app)
  (sync-meta-run-hint app))
(defmethod (setf meta-run-query) :after (text (app meta-run-app))
  (sync-query-field app text))
(defmethod edit-query ((app meta-run-app) text)
  (setf (meta-run-query app) text)
  (%refilter-meta-run app))

(defun meta-run-set-category (app category)
  "Show only CATEGORY, a key of (META-RUN-CATEGORIES), keeping the search term.
Categories with a prefix character rewrite the query with that prefix; prefixless
custom categories keep the bare search term and filter by CATEGORY."
  (let* ((cats (meta-run-categories))
         (entry (or (assoc category cats)
                    (error "Unknown Meta-Run category ~S" category)))
         (prefix (third entry))
         (term (nth-value 1 (meta-run-parse-query (meta-run-query app)))))
    (cond
      (prefix
       (setf (%meta-run-explicit-category app) nil)
       (edit-query app (concatenate 'string (string prefix) term)))
      ((eq category :all)
       (setf (%meta-run-explicit-category app) nil)
       (edit-query app term))
      (t
       (setf (%meta-run-explicit-category app) category)
       (edit-query app term)))
    category))

(defun meta-run-cycle-category (app &optional backwards)
  "Move to the next category chip, or the previous one, wrapping around."
  (let* ((keys (mapcar #'first (meta-run-categories)))
         (index (or (position (meta-run-category app) keys) 0)))
    (meta-run-set-category app (nth (mod (+ index (if backwards -1 1)) (length keys)) keys))))

(defclass meta-run-chip (ui-chooser-chip)
  ((app :initarg :app :reader chip-app)
   (category :initarg :category :reader chip-category))
  (:default-initargs :focusable-p nil)
  (:documentation "One category filter chip in the Meta-Run header."))

(defun %chip-activated (chip)
  ;; Clicking the chip of the current category returns to All.
  (let ((app (chip-app chip)))
    (meta-run-set-category app (if (eq (chip-category chip) (meta-run-category app))
                                   :all
                                   (chip-category chip)))
    (ui-focus (ui-app-root app) (chooser-field app))))

(defclass meta-run-header (ui-chooser-header) ()
  (:documentation "The bar of category chips: a raised machined strip under an accent line."))

(defclass meta-run-panel (ui-chooser-panel) ()
  (:documentation "The body of the Meta-Run dialog: a machined slab on which the
header bar casts its shadow, or a framed architectural Command Matrix under Litho."))

(defmethod ui-render :after ((panel meta-run-panel) canvas theme root)
  (when (litho-theme-p theme)
    (let ((x (ui-draw-x panel root))
          (y (ui-draw-y panel root))
          (w (ui-w panel))
          (h (ui-h panel)))
      (when (and (> w 2) (> h 2))
        (canvas-stroke-rect canvas x y w h 2 (theme-hairline theme))))))

(defmethod chooser-panel-class ((app meta-run-app)) 'meta-run-panel)

(defun %build-meta-run-chips (app)
  "Construct category chip widgets for APP from the current (META-RUN-CATEGORIES)."
  (let ((chips (loop for (category label _prefix kinds) in (meta-run-categories)
                     collect (let ((cat category)
                                   (primary-kind (first kinds)))
                               (make-instance 'meta-run-chip
                                              :app app :category cat
                                              :label label :action #'%chip-activated
                                              :selected-fn (lambda () (eq cat (meta-run-category app)))
                                              :accent-color-fn
                                              (unless (eq cat :all)
                                                (lambda (theme)
                                                  (candidate-chip-accent-color primary-kind theme))))))))
    (setf (%meta-run-chips app) chips
          (%meta-run-categories-gen app) generix.protocol::*meta-run-providers-generation*)
    chips))

(defun %sync-meta-run-chips (app)
  "Rebuild APP's header chips only if the registered provider set changed (0 B when unchanged)."
  (when (/= (%meta-run-categories-gen app) generix.protocol::*meta-run-providers-generation*)
    (let ((header (%meta-run-header app))
          (chips (%build-meta-run-chips app)))
      (when header
        (ui-rebuild-children header chips)))
    (let ((cats (meta-run-categories)))
      (when (and (%meta-run-explicit-category app)
                 (not (assoc (%meta-run-explicit-category app) cats)))
        (setf (%meta-run-explicit-category app) nil))
      (unless (assoc (meta-run-category app) cats)
        (setf (slot-value app 'category) :all)))))

(defmethod chooser-header-nodes ((app meta-run-app))
  (let ((header (make-instance 'meta-run-header :children (%build-meta-run-chips app))))
    (setf (%meta-run-header app) header)
    (list header)))

;;; ---------------------------------------------------------------------------
;;; Built-in Meta-Run Providers (Migrated onto DEFINE-META-RUN-PROVIDER)
;;; ---------------------------------------------------------------------------

(defun %meta-run-collect-native-apps (engine &key editor-app)
  (declare (ignore editor-app))
  (loop for ad in (list-applications)
        unless (member (application-name ad) '(meta-run command-palette run-launcher))
          collect (native-launch-item ad engine)))

(defun %meta-run-collect-menu-commands (engine &key editor-app)
  (declare (ignore engine editor-app))
  (%menu-command-items))

(defun %meta-run-collect-windows (engine &key editor-app)
  (declare (ignore editor-app))
  (%window-items engine *chooser-app-ids*))

(defun %meta-run-collect-buffers (engine &key editor-app)
  (%buffer-items editor-app t
    (and editor-app engine
         (find-if (lambda (entry)
                    (let ((peer (surface-entry-peer entry)))
                      (and (native-window-live-p peer) (eq editor-app (native-window-app peer)))))
                  (engine-list-all-active-surfaces engine)))))

(defun %meta-run-collect-commands (engine &key editor-app)
  (declare (ignore editor-app))
  (%command-items engine))

(defun %meta-run-collect-desktop-apps (engine &key editor-app)
  (declare (ignore editor-app))
  (multiple-value-bind (disp xdisp) (%engine-displays engine)
    (%desktop-app-items disp xdisp)))

(defun %meta-run-collect-firefox (engine &key editor-app)
  (declare (ignore engine editor-app))
  (%firefox-items))

(defun %meta-run-collect-nyxt (engine &key editor-app)
  (declare (ignore engine editor-app))
  (%nyxt-items))

(defun %meta-run-collect-vault (engine &key editor-app)
  (declare (ignore engine editor-app))
  (%vault-meta-run-items))

(defun %meta-run-collect-project-files (engine &key editor-app)
  (declare (ignore engine editor-app))
  (%project-file-items :docs nil))

(defun %meta-run-collect-home-files (engine &key editor-app)
  (declare (ignore engine editor-app))
  (%home-file-items))

(defun %meta-run-collect-docs (engine &key editor-app)
  (declare (ignore engine editor-app))
  (%doc-items))

(defun %meta-run-collect-discovery (engine &key editor-app)
  (declare (ignore engine editor-app))
  (%discovery-items t))

(defun %meta-run-collect-path-executables (engine &key editor-app)
  (declare (ignore editor-app))
  (multiple-value-bind (disp xdisp) (%engine-displays engine)
    (let ((seen (make-hash-table :test #'equalp)))
      (dolist (da (list-desktop-apps))
        (setf (gethash (desktop-app-name da) seen) t))
      (loop for bin in (list-path-executables)
            unless (gethash bin seen)
              collect (let ((b bin))
                        (make-palette-item
                         :kind :bin
                         :label b
                         :detail "Executable on $PATH"
                         :object b
                         :action-fn (lambda () (%spawn-raw-command b disp xdisp))))))))

(define-meta-run-provider :native-apps
  :category :apps :priority 10
  :collector '%meta-run-collect-native-apps
  :documentation "Registered native Common Lisp Generix applications.")

(define-meta-run-provider :menu-commands
  :category :cmds :priority 20
  :collector '%meta-run-collect-menu-commands
  :documentation "Curated desktop-menu shortcut commands.")

(define-meta-run-provider :windows
  :category :wins :priority 30
  :collector '%meta-run-collect-windows
  :documentation "Live windows across all Activities and the Shadow Realm.")

(define-meta-run-provider :buffers
  :category :wins :priority 40
  :collector '%meta-run-collect-buffers
  :documentation "Open Lisp Editor buffers.")

(define-meta-run-provider :commands
  :category :cmds :priority 50
  :collector '%meta-run-collect-commands
  :documentation "All registered typed Generix desktop commands.")

(define-meta-run-provider :desktop-apps
  :category :apps :priority 60
  :collector '%meta-run-collect-desktop-apps
  :documentation "Cached XDG .desktop applications.")

(define-meta-run-provider :firefox
  :category :nyxt :priority 70
  :collector '%meta-run-collect-firefox
  :documentation "Cached Firefox tabs, bookmarks, and history via firefox-bridge.")

(define-meta-run-provider :nyxt
  :category :nyxt :priority 80
  :collector '%meta-run-collect-nyxt
  :documentation "Cached Nyxt tabs and bookmarks via nyxt-bridge.")

(define-meta-run-provider :vault
  :category :all :priority 90
  :collector '%meta-run-collect-vault
  :documentation "Unlocked Passwords vault metadata rows (Enter/Shift+Enter/Ctrl+Enter copy).")

(define-meta-run-provider :project-files
  :category :files :priority 100
  :collector '%meta-run-collect-project-files
  :documentation "Cached :generix repository source files.")

(define-meta-run-provider :home-files
  :category :files :priority 110
  :collector '%meta-run-collect-home-files
  :documentation "Cached text files in the user's home directory.")

(define-meta-run-provider :docs
  :category :docs :priority 120
  :collector '%meta-run-collect-docs
  :documentation "Markdown documentation pages under docs/.")

(define-meta-run-provider :discovery
  :category :docs :priority 130
  :collector '%meta-run-collect-discovery
  :documentation "Live Generix protocols, settings, and keymaps.")

(define-meta-run-provider :path-executables
  :category :apps :priority 140
  :collector '%meta-run-collect-path-executables
  :documentation "Cached executables on $PATH not already named by a .desktop entry.")

(defun %invoke-meta-run-provider (provider engine &key editor-app)
  "Safely invoke PROVIDER's collector, returning a fresh list of stamped PALETTE-ITEMs or NIL on error."
  (handler-case
      (let* ((collector (meta-run-provider-collector provider))
             (fn (cond
                   ((symbolp collector)
                    (when (fboundp collector) (fdefinition collector)))
                   ((functionp collector) collector)
                   (t nil))))
        (when fn
          (let ((raw (funcall fn engine :editor-app editor-app))
                (pid (meta-run-provider-id provider))
                (cat (meta-run-provider-category provider))
                (badge (meta-run-provider-badge provider)))
            (setf (generix.protocol::%meta-run-provider-last-error provider) nil)
            (when (listp raw)
              (loop for item in raw
                    when (typep item 'palette-item)
                      do (unless (palette-item-provider-id item)
                           (setf (palette-item-provider-id item) pid))
                         (when (and cat (not (eq cat :all)) (null (palette-item-category item)))
                           (setf (palette-item-category item) cat))
                         (when (and (stringp badge) (plusp (length badge))
                                    (null (palette-item-badge item)))
                           (setf (palette-item-badge item) badge))
                      and collect item)))))
    (error (c)
      (setf (generix.protocol::%meta-run-provider-last-error provider) (princ-to-string c))
      nil)))

(defun %resolve-meta-run-context-object (engine)
  "Determine the active presentation context object when Meta-Run opens:
prefer the Front Panel's hovered presentation object, falling back to the
currently focused non-chooser desktop window."
  (let* ((session generix.session:*active-session*)
         (fp (and session (generix.session:session-front-panel session)))
         (hovered (and fp (generix.front-panel:front-panel-hovered-obj fp))))
    (or hovered
        (when engine
          (let* ((fid (engine-focused-surface-id engine))
                 (surf (and (/= fid +hal-handle-null+)
                            (generix.tier1::%find-surface-entry engine fid))))
            (when (and surf
                       (surface-entry-active-p surf)
                       (not (member (surface-entry-app-id surf) *chooser-app-ids* :test #'string=)))
              surf))))))

(defun meta-run-refresh-candidates (app engine &key editor-app (query "") (context-object nil context-object-p))
  "Collect Meta-Run's candidates from all registered META-RUN-PROVIDERs and show matches for QUERY.
Each provider runs under error isolation; collectors must read cached in-memory state only."
  (%sync-meta-run-chips app)
  (multiple-value-bind (disp xdisp) (%engine-displays engine)
    (let* ((ctx-obj (if context-object-p context-object (%resolve-meta-run-context-object engine)))
           (ctx-ptype (%object-presentation-type ctx-obj engine)))
      (setf (chooser-engine app) engine
            (slot-value app 'context-object) ctx-obj
            (slot-value app 'context-ptype) ctx-ptype
            (%meta-run-display-name app) (or disp "")
            (%meta-run-xdisplay-name app) (or xdisp "")
            (%meta-run-all-items app)
            (loop for provider in (list-meta-run-providers)
                  nconc (%invoke-meta-run-provider provider engine :editor-app editor-app)))))
  (edit-query app query)
  (length (meta-run-results app)))

(defvar *meta-run-window* nil)

(defun meta-run-window-p (win)
  "Return true when WIN is a live native Meta-Run dialog, even before its first paint."
  (and (native-window-live-p win) (typep (native-window-app win) 'meta-run-app)))

(defmethod app-window-closing :before ((app meta-run-app) win)
  (let* ((engine (chooser-engine app)) (entry (window-entry win))
         (sid (getf (surface-entry-ext entry) :meta-run-return-focus)))
    (meta-run-clear-target-lighting app engine)
    ;; Restore the original seat before unregistering the dialog. Otherwise
    ;; Escape can leave the keyboard on the first tile on a different monitor.
    (when (and engine sid (= (surface-entry-id entry) (engine-focused-surface-id engine)))
      (let ((old (generix.tier1::%find-surface-entry engine sid)))
        (when (and old (eq (surface-entry-activity old) (engine-active-activity engine)))
          (setf (engine-focused-surface-id engine) sid))))))

(defmethod app-render :before ((app meta-run-app) pane)
  (let ((win (pane-ctx-window pane))
        (eng (pane-ctx-engine pane)))
    (when (and win eng)
      (unless (= (surface-entry-id (window-entry win))
                 (engine-focused-surface-id eng))
        (when (plusp (meta-run-lit-target-count app))
          (meta-run-clear-target-lighting app eng))))))

(defun %firefox-web-connected-p ()
  (let* ((pkg (find-package :generix.firefox-bridge))
         (fn (and pkg (find-symbol "FIREFOX-CONNECTED-P" pkg))))
    (and fn (fboundp fn) (ignore-errors (funcall fn)))))

(defun %firefox-reset-meta-run-target ()
  (let* ((pkg (find-package :generix.firefox-bridge))
         (sym (and pkg (find-symbol "*FIREFOX-META-RUN-TARGET*" pkg))))
    (when (and sym (boundp sym))
      (setf (symbol-value sym) :new-tab))))

(defun %firefox-execute-web-query (term &key (new-tab-p :auto))
  (let* ((pkg (find-package :generix.firefox-bridge))
         (fn (and pkg (find-symbol "FIREFOX-EXECUTE-WEB-QUERY" pkg))))
    (when (and fn (fboundp fn))
      (funcall fn term :new-tab-p new-tab-p))))

(defun dismiss-meta-run (win eng)
  (when (and (meta-run-window-p win) generix.session:*active-session*
             (eq eng (generix.session:session-engine generix.session:*active-session*)))
    (meta-run-clear-target-lighting (native-window-app win) eng)
    (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
    (invoke-command 'close-window (window-entry win))
    (unless (native-window-live-p win)
      (when (eq win *meta-run-window*) (setf *meta-run-window* nil))
      t)))

(defun meta-run-close-if-open (app)
  "Dismiss APP's live Meta-Run dialog and release its input grab. Return T only when closed."
  (when (and (typep app 'meta-run-app) generix.session:*active-session*)
    (let ((win (find app (generix.session:session-native-windows generix.session:*active-session*)
                     :key #'native-window-app)))
      (dismiss-meta-run win (generix.session:session-engine generix.session:*active-session*)))))

(defun meta-run-execute-selected (app win eng &key force-raw-p ctrl-p)
  "Run the highlighted candidate and close the dialog. In All and Apps, a query
with arguments that matched only a program name, a query nothing matches, or
FORCE-RAW-P runs the typed text as a shell command. In Web (%) when Firefox is
connected, an unmatched query or Shift+Enter on a raw query opens or searches
the typed text in Firefox. For a window-backed row, FORCE-RAW-P brings the
window to the current Activity instead. For a Passwords vault row, Enter
invokes ACTION-FN (copy password), Shift+Enter (FORCE-RAW-P) invokes
SHIFT-ACTION-FN (copy username), and Ctrl+Enter (CTRL-P) invokes CTRL-ACTION-FN
(copy TOTP). Returns the candidate, the command line, or NIL when there was
nothing to run and the dialog stays open."
  (multiple-value-bind (parsed-category term) (meta-run-parse-query (meta-run-query app))
    (let* ((category (if (eq parsed-category :all) (meta-run-category app) parsed-category))
           (runnable (member category '(:all :apps)))
           (web-omnibox-p (and (eq category :nyxt) (plusp (length term)) (%firefox-web-connected-p)))
           (results (meta-run-results app))
           (index (meta-run-selected-index app))
           (item (and results (< index (length results)) (nth index results)))
           (kind (and item (palette-item-kind item)))
           (window-p (window-candidate-p item))
           (vault-p (vault-candidate-p item))
           (chosen (and item
                        (or window-p vault-p (not (and force-raw-p runnable)))
                        (or (null (position #\Space term))
                            (not (member kind '(:app :cmd :desk :bin)))
                            (and (not (eq kind :bin))
                                 (%search-ci term (palette-item-label item))))
                        item))
           (raw (and (not chosen) runnable (plusp (length term)) term))
           (web-raw (and (not chosen) web-omnibox-p term)))
      (when (or chosen raw web-raw)
        ;; Capture the receiving Activity before dismissal restores focus.
        (let ((here (engine-active-activity eng))
              (output-id (and window-p (native-window-live-p win)
                              (surface-entry-output-id (window-entry win)))))
          (dismiss-meta-run win eng)
          (when window-p
            (%firefox-reset-meta-run-target)
            (return-from meta-run-execute-selected
              (activate-window-item item (and force-raw-p here) output-id))))
        (cond (chosen
               (let ((fn (cond
                           ((and ctrl-p (functionp (palette-item-ctrl-action-fn chosen)))
                            (palette-item-ctrl-action-fn chosen))
                           ((and force-raw-p (functionp (palette-item-shift-action-fn chosen)))
                            (palette-item-shift-action-fn chosen))
                           (t (palette-item-action-fn chosen)))))
                 (when (functionp fn)
                   (funcall fn)))
               chosen)
              (web-raw
               (%firefox-execute-web-query
                web-raw
                :new-tab-p (if force-raw-p t :auto))
               web-raw)
              (t (%firefox-reset-meta-run-target)
                 (%spawn-raw-command raw (%meta-run-display-name app) (%meta-run-xdisplay-name app))
                 raw))))))

(defmethod execute-candidate ((app meta-run-app) win engine raw-p)
  (meta-run-execute-selected app win engine :force-raw-p raw-p))

(defmethod app-handle-key ((app meta-run-app) win eng kc ks mods state)
  (when (= state +hal-key-pressed+)
    (setf (chooser-engine app) eng)
    (let* ((chord (logand mods #x4c)) (plain (zerop chord)) (ctrl (= chord #x04))
           (shift (logbitp 0 mods))
           (count (length (meta-run-results app)))
           (index (meta-run-selected-index app)))
      (flet ((select (to wrap)
               (when (plusp count)
                 (select-candidate app (if wrap (mod to count) (max 0 (min (1- count) to)))))
               t))
        (cond ((= ks #xff1b) (dismiss-meta-run win eng) t)
              ((and ctrl (member ks '(#xff0d #xff8d)))
               (meta-run-execute-selected app win eng :ctrl-p t)
               t)
              ((or (and plain (member ks '(#xff0d #xff8d))) (and ctrl (member ks '(#x6a #x6d))))
               (execute-candidate app win eng shift)
               t)
              ;; Tab and Shift+Tab walk the category chips.
              ((and plain (member ks '(#xff09 #xfe20)))
               (meta-run-cycle-category app (or shift (= ks #xfe20)))
               t)
              ((or (and plain (= ks #xff54)) (and ctrl (= ks #x6e))) (select (1+ index) t))
              ((or (and plain (= ks #xff52)) (and ctrl (= ks #x70))) (select (1- index) t))
              ((and plain (= ks #xff56)) (select (+ index 8) nil))
              ((and plain (= ks #xff55)) (select (- index 8) nil))
              (t
               (let* ((field (chooser-field app)) (old (ui-value field))
                      (generix.ui::*input-engine* eng)
                      (handled (ui-handle-key field kc ks mods state)))
                 (when handled
                   (ui-focus (ui-app-root app) field)
                   (unless (eq old (ui-value field)) (edit-query app (ui-value field))))
                 handled)))))))

(define-application meta-run
    (:title "Meta-Run" :default-activity :dev)
  "Unified fuzzy dialog: applications, PATH executables, commands, windows, buffers, files, Nyxt and docs."
  (make-instance 'meta-run-app))

;;; Opening Meta-Run

(defun meta-run-window ()
  "The open Meta-Run window, or NIL."
  (and (meta-run-window-p *meta-run-window*) *meta-run-window*))

(defun %prefix-query (prefix)
  (typecase prefix
    (character (string prefix))
    (string prefix)
    (t "")))

(defun meta-run-open-with-prefix (&optional (prefix "") (session generix.session:*active-session*))
  "Open Meta-Run with PREFIX as its query: \"\" for every category, or a prefix
character such as \"!\" or #\\> with any search term after it. An open Meta-Run
is given the new query instead. Returns the window, or NIL outside a workspace
session."
  (when (and session (eq (generix.session:session-workspace-mode session) :workspace))
    (let ((eng (generix.session:session-engine session))
          (query (%prefix-query prefix))
          (win (meta-run-window)))
      ;; Modal choosers never stack on each other.
      (dolist (other (list (generix.session:session-palette-win session)
                           (generix.session:session-launcher-win session)))
        (when (native-window-live-p other)
          (invoke-command 'close-window (window-entry other))))
      (cond
        (win (edit-query (native-window-app win) query))
        (t
         ;; Capture hovered presentation object or focused window BEFORE launching Meta-Run.
         (let ((ctx-obj (%resolve-meta-run-context-object eng))
               (previous (engine-focused-surface-id eng)))
           (setf win (let ((*window-mapped-hook* nil)) (launch-application 'meta-run eng))
                 (getf (surface-entry-ext (window-entry win)) :meta-run-return-focus) previous
                 *meta-run-window* win)
           (push win (generix.session:session-native-windows session))
           (let* ((entry (window-entry win))
                  (out (engine-find-output eng (surface-entry-output-id entry)))
                  (out-w (if out (output-entry-width out) (engine-output-width eng)))
                  (out-h (if out (output-entry-height out) (engine-output-height eng)))
                  (litho-p (litho-theme-p (active-theme)))
                  (fp-rect (engine-front-panel-rect eng))
                  (fp-rect-h (if fp-rect (truncate (aref fp-rect 3)) 0))
                  (fp-h (if (plusp fp-rect-h) fp-rect-h 64))
                  (fw (if litho-p
                          (max 560 (min 1080 (- out-w 28)))
                          (min 820 (max 520 (truncate (* out-w 56) 100)))))
                  (fh (if litho-p
                          (max 240 (min 310 (truncate (* out-h 36) 100)))
                          (min 460 (max 300 (truncate (* out-h 58) 100)))))
                  (fx (if litho-p
                          (max 0 (floor (- out-w fw) 2))
                          (max 16 (truncate (- out-w fw) 2))))
                  (fy (if litho-p
                          (max 40 (- out-h fh fp-h 10))
                          (max 44 (truncate (- out-h fh) 5))))
                  (editor (generix.session:session-editor-win session)))
             (engine-set-floating eng (surface-entry-id entry) t
                                  :x (+ fx (if out (output-entry-x out) 0))
                                  :y (+ fy (if out (output-entry-y out) 0)) :width fw :height fh)
             ;; Modal placement is a launch default. Apply map policy once, after it.
             (when *window-mapped-hook* (funcall *window-mapped-hook* eng entry))
             (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
               (engine-set-activity eng (surface-entry-activity entry)))
             (meta-run-refresh-candidates (native-window-app win) eng
                                          :editor-app (and (native-window-live-p editor)
                                                           (native-window-app editor))
                                          :query query
                                          :context-object ctx-obj)))))
      (invoke-command 'focus-window (window-entry win))
      win)))

(define-command open-meta-run ((prefix presentation-object))
    (:keybinding "Super-Space")
  "Open or dismiss Meta-Run, the unified launcher for applications, commands, windows, files, Nyxt and docs. A prefix such as \"!\" or \">\" opens it on that category."
  (let ((win (meta-run-window))
        (query (%prefix-query prefix)))
    (cond ((and win (or (zerop (length query))
                        (eq (meta-run-parse-query query)
                            (meta-run-category (native-window-app win)))))
           (meta-run-close-if-open (native-window-app win))
           nil)
          (t (meta-run-open-with-prefix query)))))

;;; The older names, for callers that open one of the two former dialogs.

(defun open-command-palette ()
  "Open or dismiss the Command Palette (the OPEN-PALETTE command)."
  (invoke-command 'open-palette nil))

(defun open-run-launcher ()
  "Open or dismiss the Run Launcher (the OPEN-LAUNCHER command)."
  (invoke-command 'open-launcher nil))
