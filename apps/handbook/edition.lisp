;;;; The Handbook is authored and versioned independently of the desktop.
;;;; Consume the same plain data as the offline reader. Never load the book
;;;; as Lisp, intern its names or run an example.
(defpackage #:generix.handbook
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:import-from #:generix.ui #:passage-style #:passage-parts #:span-ref #:span-x #:span-y #:spans)
  (:import-from #:generix.json #:json-field #:json-records)
  (:export #:handbook-package-version #:handbook-package-self-check
           #:handbook-app #:open-handbook #:handbook-path #:reload-handbook))
(in-package #:generix.handbook)

(defstruct edition path pages volumes shortcuts files revision)
;; Keep open readers valid across a Lisp source reload. A v2 book from
;; before the reference index still works and still has live shortcuts.
(defstruct (indexed-edition (:include edition)) (catalog #()))
(defstruct (guided-edition (:include indexed-edition)) (routes #()))

(defun edition-catalog (book)
  (if (indexed-edition-p book) (indexed-edition-catalog book) #()))

(defun edition-routes (book)
  (if (guided-edition-p book) (guided-edition-routes book) #()))

(defun desktop-root ()
  (or (generix.world:generation-root)
      (asdf:system-source-directory "generix/base")))

(defun handbook-path ()
  "Find the installed JSON edition or a sibling generix-handbook checkout.
GENERIX_HANDBOOK_DIR can select a particular checkout or edition directory."
  (let* ((override (or (uiop:getenvp "GENERIX_HANDBOOK_DIR")
                       (unless (generix.world:packaged-p) (uiop:getenvp "HANDBOOK_DIR"))))
         (root (if override
                   (uiop:ensure-directory-pathname (sb-ext:parse-native-namestring override))
                   (desktop-root))))
    (loop for name in (cond (override '("examples/handbook.json" "handbook.json"))
                             ((generix.world:packaged-p) '("handbook/edition/handbook.json"))
                             (t '("../generix-handbook/examples/handbook.json"
                                  "handbook/edition/handbook.json")))
          thereis (probe-file (merge-pathnames name root)))))

(defun string-field (object key)
  (let ((value (json-field object key)))
    (if (stringp value) value (error "Expected text in ~A" key))))

(defun strings-field (object key)
  (let ((items (json-field object key #())))
    (unless (and (simple-vector-p items) (every #'stringp items))
      (error "Expected a list of strings in ~A" key))
    items))

(defun item-id (object) (json-field object "id"))
(defun item-kind (object) (json-field object "kind"))
(defun item-target (object) (json-field object "target"))
(defun item-label (object) (json-field object "label"))
(defun line-parts (line) (json-field line "parts"))
(defun line-number-of (line) (json-field line "line"))
(defun chapter-lines (page) (json-field page "lines"))

(defun layer-index (layer)
  (cond ((or (equal layer "common") (equal layer "user")) 0)
        ((equal layer "hacker") 1)
        ((equal layer "designer") 2)
        (t (error "Unknown reading depth ~A" layer))))

(defun line-depth (line) (layer-index (json-field line "layer")))

(defun validate-reference (ref)
  (dolist (key '("kind" "label" "target")) (string-field ref key))
  (dolist (key '("doc" "owner" "source"))
    (when (json-field ref key) (string-field ref key)))
  (let ((n (json-field ref "source-line")))
    (when (and n (not (typep n '(integer 1 *)))) (error "Invalid source line")))
  (strings-field ref "chords"))

(defun validate-catalog (rows pages)
  (let ((names (make-hash-table :test #'equal)))
    (loop for ref across rows do
      (validate-reference ref)
      (let ((key (list (item-kind ref) (json-field ref "owner") (item-target ref))))
        (when (gethash key names) (error "Duplicate reference ~A" (item-target ref)))
        (setf (gethash key names) t))
      (when (json-field ref "detail") (string-field ref "detail"))
      (flet ((check-id (id)
               (unless (find id pages :key #'item-id :test #'equal)
                 (error "Unknown chapter ~A in reference ~A" id (item-target ref)))))
        (when (json-field ref "guide") (check-id (string-field ref "guide")))
        (map nil #'check-id (strings-field ref "chapters"))))))

(defun validate-chapter (page)
  (dolist (key '("id" "volume" "title" "label" "precis" "status"))
    (string-field page key))
  (dolist (key '("group" "verified" "verification"))
    (when (json-field page key) (string-field page key)))
  (strings-field page "examples")
  (strings-field page "aliases")
  (strings-field page "covers")
  (loop for block across (json-records page "figures") do
    (string-field block "anchor")
    (loop for figure across (json-records block "images")
          for name = (string-field figure "name") do
      (unless (and (plusp (length name))
                   (every (lambda (c) (or (alphanumericp c) (find c "_-"))) name))
        (error "Invalid figure name"))
      (string-field figure "title")
      (string-field figure "caption")))
  (loop with previous = 0 for line across (json-records page "lines") do
    (line-depth line)
    (unless (and (member (item-kind line) '("blank" "text" "heading" "fence" "code") :test #'equal)
                 (integerp (line-number-of line)) (> (line-number-of line) previous)
                 (simple-vector-p (line-parts line)))
      (error "Invalid line in ~A" (item-id page)))
    (setf previous (line-number-of line))
    (loop for part across (line-parts line) unless (stringp part) do (validate-reference part))))

(defun read-edition (path)
  "Validate a complete replacement before changing an open reader."
  (unless path (error "No local Handbook edition found"))
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (when (> (file-length in) (* 8 1024 1024)) (error "Handbook exceeds 8 MiB")))
  (let* ((data (generix.json:parse-json (uiop:read-file-string path :external-format :utf-8)))
         (pages (json-records data "pages"))
         (volumes (json-records data "volumes"))
         (files (json-records data "files"))
         (catalog (if (nth-value 1 (json-field data "catalog")) (json-records data "catalog") #()))
         (routes (if (nth-value 1 (json-field data "routes")) (json-records data "routes") #()))
         (keys (json-records data "shortcuts")))
    (unless (and (equal "generix-handbook-preview/2" (json-field data "schema"))
                 (plusp (length pages)) (plusp (length volumes)))
      (error "Expected a Handbook v2 edition with chapters"))
    (loop for volume across volumes for i from 0 do
      (string-field volume "id") (string-field volume "label")
      (unless (= i (position (item-id volume) volumes :key #'item-id :test #'equal))
        (error "Duplicate volume ~A" (item-id volume))))
    (loop for page across pages for i from 0 do
      (validate-chapter page)
      (unless (and (find (json-field page "volume") volumes :key #'item-id :test #'equal)
                   (= i (position (item-id page) pages :key #'item-id :test #'equal)))
        (error "Invalid chapter index for ~A" (item-id page))))
    (loop for file across files do (string-field file "name") (string-field file "text"))
    (map nil #'validate-reference keys)
    (validate-catalog catalog pages)
    (loop for route across routes
          for ids = (strings-field route "chapters") do
      (unless (and (plusp (length (string-field route "question"))) (plusp (length ids)))
        (error "Empty reading route"))
      (loop for id across ids unless (find id pages :key #'item-id :test #'equal)
            do (error "Unknown chapter ~A in reading guide" id)))
    (make-guided-edition :pages pages :volumes volumes :shortcuts keys :files files
                         :path (truename path) :catalog catalog :routes routes
                         :revision (string-field (json-field data "repos") "generix"))))

(defun review-warning (page)
  ;; Verification compares the author's evidence to the exported snapshot.
  ;; Even a current edition cannot tell which forms have been redefined live.
  (let ((checked (json-field page "verified")))
    (cond ((or (null checked) (equal "unverified" (json-field page "verification")))
           "Needs review. This chapter has no recorded verification.")
          ((not (equal "current" (json-field page "verification")))
           (format nil "Needs review. The snapshot differs from the last check (~A)." checked)))))

(defun find-page (book id)
  (when book (find id (edition-pages book) :test #'equal :key #'item-id)))

(defun reference-matches-p (part entry)
  "Match a citation to its stock descriptor without interning any names."
  (when (hash-table-p part)
    (let* ((kind (item-kind part))
           (owner (json-field part "owner"))
           (command-key (and (equal kind "key") (equal (item-kind entry) "cmd")))
           (raw (item-target part))
           (name (if command-key (subseq raw 0 (position #\Space raw)) raw)))
      (and (or (equal kind (item-kind entry)) command-key
               (and (equal kind "sym")
                    (equal (json-field part "source") (json-field entry "source"))
                    (eql (json-field part "source-line") (json-field entry "source-line"))))
           (or (not owner) (equal owner (json-field entry "owner")))
           (or (equal name (item-target entry))
               (and owner (equal name (format nil "~a~a~a" owner (if (equal kind "mcp") "/" ":")
                                               (item-target entry)))))))))

(defun find-catalog-entry (book ref)
  (find-if (lambda (entry) (reference-matches-p ref entry)) (edition-catalog book)))

(defun catalog-lookup (book address)
  ;; Use the same spelling as source references, including server/tool or
  ;; package:name. Never guess when two registries share an unqualified name.
  (let ((colon (position #\: address)) (match nil))
    (when colon
      (let ((kind (subseq address 0 colon)) (name (subseq address (1+ colon))))
        (loop for entry across (edition-catalog book)
              for owner = (json-field entry "owner")
              for target = (item-target entry)
              when (and (string-equal kind (item-kind entry))
                        (or (string-equal name target)
                            (and owner (string-equal name (format nil "~A~A~A" owner
                                                                   (if (string-equal kind "mcp") "/" ":")
                                                                   target)))))
                do (when match (return-from catalog-lookup (values nil :ambiguous)))
                   (setf match entry))))
    match))

(defun chapter-citation (page ref)
  (find-if (lambda (line)
             (some (lambda (part) (reference-matches-p part ref)) (line-parts line)))
           (chapter-lines page)))

(defun line-anchor (line)
  (loop for part across (line-parts line)
        when (equal (item-kind part) "anchor") return (item-target part)))

(defun split-destination (book target)
  (let* ((hash (position #\# target))
         (page (find-page book (subseq target 0 hash)))
         (anchor (when hash (subseq target (1+ hash))))
         (line (when (and page anchor)
                 (find anchor (chapter-lines page) :key #'line-anchor :test #'equal))))
    (when (or (null anchor) line) (values page line))))

(defun binding-name (command argument)
  ;; Matches registry-key-name in generix-handbook. Arguments distinguish
  ;; e.g. the nine switch-activity rows and the Meta-Run filters.
  (if argument
      (format nil "~(~A ~A~A~)" command (if (keywordp argument) ":" "") argument)
      (string-downcase command)))

(defun global-chords ()
  (let ((keys (make-hash-table :test #'equal))
        (map (find-keymap :global-wm)))
    (when map
      (maphash (lambda (chord action)
                 (destructuring-bind (command . arg) action
                   (when (and (symbolp command) (not (eq command :prefix)))
                     (push (format-key-chord (car chord) (cdr chord))
                           (gethash (binding-name command arg) keys)))))
               (keymap-bindings map))
      (maphash (lambda (target list)
                 (setf (gethash target keys) (sort list #'string<)))
               keys))
    keys))

(defun chord-summary (chords)
  (if (plusp (length chords))
      (format nil "~{~A~^ / ~}" (sort (coerce (copy-seq chords) 'list) #'string<))
      "Unbound"))

(defun part-text (part &optional keys)
  (cond ((stringp part) part)
        ((and keys (equal (item-kind part) "key"))
         (let ((live (gethash (item-target part) keys)))
           (or (find (item-label part) live :test #'equal) (first live)
               (format nil "~A (unbound)" (item-target part)))))
        (t (item-label part))))

(defun line-text (line &optional keys)
  (with-output-to-string (out)
    (loop for part across (line-parts line) do (write-string (part-text part keys) out))))

(defun matches-all-p (terms text)
  (every (lambda (word) (search word text :test #'char-equal)) terms))

(defun catalog-match-p (ref terms)
  (matches-all-p terms
    (with-output-to-string (out)
      (dolist (key '("kind" "target" "label" "owner" "doc" "detail" "source"))
        (let ((text (json-field ref key)))
          (when text (write-string text out) (write-char #\Space out))))
      (loop for chord across (strings-field ref "chords")
            do (write-string chord out) (write-char #\Space out)))))

(defun catalog-matches (book query)
  (let* ((terms (uiop:split-string query :separator '(#\Space #\Tab)))
         (exact (catalog-lookup book query))
         (matches (loop for r across (edition-catalog book)
                        when (or (eq r exact) (catalog-match-p r terms)) collect r)))
    (stable-sort matches #'<
                 :key (lambda (r)
                        (cond ((or (eq r exact) (string-equal query (item-target r))) 0)
                              ((or (matches-all-p terms (item-target r))
                                   (matches-all-p terms (item-label r))) 1)
                              (t 2))))))

(defun manual-match-p (page query)
  (let ((name (string-trim '(#\Space #\Tab) query)))
    (or (string-equal name (item-id page))
        (find name (strings-field page "aliases") :test #'string-equal))))

(defun manual-page (book query)
  (when book
    (find-if (lambda (page) (manual-match-p page query)) (edition-pages book))))

(defun ranked-pages (book query)
  "Promote the manual without reordering the shared edition or other hits."
  (let ((pages (edition-pages book)) (first (manual-page book query)))
    (if first (concatenate 'vector (list first) (remove first pages)) pages)))

(defun chapter-match (page query keys)
  "Return a title or the first matching passage, including hidden depths."
  (let* ((terms (uiop:split-string query :separator '(#\Space #\Tab)))
         (title (format nil "~A ~A ~A ~A" (item-id page) (item-label page)
                        (json-field page "title") (json-field page "precis"))))
    (or (when (or (manual-match-p page query) (matches-all-p terms title)) :title)
        (loop for line across (chapter-lines page)
              when (matches-all-p
                    terms (with-output-to-string (out)
                            (loop for part across (line-parts line) do
                              (write-string (part-text part keys) out)
                              (unless (stringp part)
                                (format out " ~A ~A " (item-target part) (item-label part))))))
                return line)
        ;; A declaration can support a chapter without appearing in its text.
        ;; Prefer the actual passage for a search from Inspector.
        (when (some (lambda (ref) (matches-all-p terms ref)) (strings-field page "covers"))
          :title))))
