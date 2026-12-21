;;;; Folio owns the JSON store. The original hn-state.sexp is read only during import.
(in-package #:generix.folio-hn)

(defvar *hn-state-path* nil
  "Optional override for the legacy Hacker News import path.
Defaults to ~/.local/share/generix/hn-state.sexp.")

(defun resolve-hn-state-path ()
  "Return the legacy Hacker News state pathname for one-time import."
  (if *hn-state-path*
      (pathname *hn-state-path*)
      (merge-pathnames ".local/share/generix/hn-state.sexp" (user-homedir-pathname))))

(defclass hn-local-state ()
  ((read-ids :initarg :read-ids :initform (make-hash-table :test 'equal)
             :accessor hn-state-read-ids)
   (saved-stories :initarg :saved-stories :initform nil
                  :accessor hn-state-saved-stories)
   (seen-comment-counts :initarg :seen-comment-counts :initform (make-hash-table :test 'equal)
                        :accessor hn-state-seen-comment-counts))
  (:documentation "Local persistent reader state: read story IDs, offline saved story snapshots,
and last-seen comment counts for computing +N new comment deltas."))

(defun make-hn-local-state ()
  "Return an empty reader state without accessing the saved state file."
  (make-instance 'hn-local-state))

(dolist (pair '((hn-state-read-ids . "Hash table of story IDs marked as read.")
                (hn-state-saved-stories . "Offline story snapshots, most recently saved first.")
                (hn-state-seen-comment-counts . "Table mapping story IDs to comment counts at last read.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun hn-story-saved-in-state-p (state story-id)
  (and state (not (null (find story-id (hn-state-saved-stories state)
                              :key #'story-id :test #'equal)))))

(defun hn-decorate-story-with-state (state story)
  "Apply local read/saved/seen-comment-count metadata to STORY and compute +N new delta."
  (when (and state story)
    (let* ((id (story-id story))
           (readp (not (null (gethash id (hn-state-read-ids state)))))
           (savedp (hn-story-saved-in-state-p state id))
           (seen (gethash id (hn-state-seen-comment-counts state)))
           (delta (if (and (integerp seen) (integerp (story-descendants story)))
                      (max 0 (- (story-descendants story) seen))
                      0)))
      (setf (story-read-p story) readp
            (story-saved-p story) savedp
            (story-last-seen-comments story) seen
            (story-new-comments-delta story) delta)))
  story)

(defun hn-mark-story-read (state story)
  "Mark STORY read in STATE and record its current comment count as seen."
  (when (and state story)
    (let ((id (story-id story))
          (desc (or (story-descendants story) 0)))
      (setf (gethash id (hn-state-read-ids state)) t
            (gethash id (hn-state-seen-comment-counts state)) desc
            (story-read-p story) t
            (story-last-seen-comments story) desc
            (story-new-comments-delta story) 0)))
  story)

(defun hn-toggle-story-saved (state story)
  "Toggle saved/bookmarked status of STORY in STATE. Returns new saved boolean."
  (when (and state story)
    (let* ((id (story-id story))
           (existing (find id (hn-state-saved-stories state) :key #'story-id :test #'equal)))
      (if existing
          (progn
            (setf (hn-state-saved-stories state)
                  (remove id (hn-state-saved-stories state) :key #'story-id :test #'equal)
                  (story-saved-p story) nil)
            nil)
          (let ((snap (%copy-story story)))
            (setf (story-feed snap) :saved
                  (story-read-p snap) (story-read-p story)
                  (story-saved-p snap) t
                  (story-saved-p story) t)
            (push snap (hn-state-saved-stories state))
            t)))))

(defun hn-saved-stories-list (state)
  "Return offline copies of all saved stories decorated with STATE."
  (when state
    (loop for s in (hn-state-saved-stories state)
          collect (hn-decorate-story-with-state state (%copy-story s)))))

(defstruct store (state (make-hn-local-state)) replies (origin "missing"))
(defstruct reply story chain)

(defun item-p (n) (and (typep n 'fixnum) (plusp n)))
(defun count-p (n) (and (typep n 'fixnum) (not (minusp n))))
(defun namespaced (id)
  (cond ((or (mastodon-id-p id) (lemmy-id-p id "post") (lemmy-id-p id "comment")) id)
        ((item-p id) (format nil "hn/news.ycombinator.com/~D" id))
        ((lobster-item-p id) (f::cat "lobsters/lobste.rs/" id))
        (t (error "Invalid network item ID."))))

(defun native-id (s)
  (when (or (f::prefix "lemmy/" s) (f::prefix "mastodon/" s)) (return-from native-id (namespaced s)))
  (let* ((prefix "lobsters/lobste.rs/")
         (id (if (f::prefix prefix s) (subseq s (length prefix))
                 (parse-integer s :start (1+ (position #\/ s :from-end t))))))
    (f::required (equal s (namespaced id)) "Unexpected item namespace.")
    id))

(defun valid-tag-p (name)
  (and (stringp name) (<= 1 (length name) 25)
       (or (equal name "c++") (every (lambda (c) (or (f::ascii-word-p c) (find c "-_"))) name))))

(defun federated-url-p (s)
  (and (stringp s) (<= (length s) 4096) (f::prefix "https://" s)
       (not (find-if (lambda (ch) (find ch "{}[]`")) s)) (article-key s)))

(defun valid-status-p (item id)
  (and (mastodon-id-p id) (federated-url-p (federated-origin item))
       (or (null (content-warning item))
           (and (stringp (content-warning item)) (<= 1 (length (content-warning item)) 4096)))
       (typep (status-media item) '(vector t)) (<= (length (status-media item)) 16)
       (every (lambda (pair)
                (and (typep pair '(vector t 2)) (stringp (aref pair 0)) (<= (length (aref pair 0)) 4096)
                     (federated-url-p (aref pair 1))))
              (status-media item))))

(defun validate-story (story)
  (f::required
    (and (typep story 'hn-story)
         (typecase story
           (mastodon-story
            (and (valid-status-p story (story-id story)) (count-p (story-score story))
                 (or (null (status-parent story)) (status-number-p (status-parent story)))
                 (or (null (boosted-by story)) (stringp (boosted-by story)))))
           (lemmy-story
            (and (lemmy-id-p (story-id story) "post") (typep (story-score story) 'fixnum)
                 (community-address-p (lemmy-community story)) (federated-url-p (lemmy-origin story))))
           (lobster-story
            (and (lobster-id-p (story-id story) "s/") (typep (story-score story) 'fixnum)
                  (<= (length (story-tags story)) 32) (every #'valid-tag-p (story-tags story))))
           (t (and (item-p (story-id story)) (count-p (story-score story)))))
         (every #'stringp (list (story-title story) (story-by story) (story-text story)))
         (plusp (length (story-title story))) (<= (length (story-title story)) 4096)
         (<= (length (story-by story)) 128) (<= (length (story-text story)) 262144)
         (or (null (story-url story)) (and (stringp (story-url story)) (<= (length (story-url story)) 4096)))
         (or (null (story-domain story)) (stringp (story-domain story)))
         (every #'count-p (list (story-time story) (story-descendants story)))
         (member (story-kind story) '(:story :show :ask :job :poll)))
    "Malformed network submission.")
  story)

(defun validate-tree (story comments)
  ;; The backend returns preorder. Require each parent on the current path.
  (let ((path (make-array 10 :initial-element nil)) (level 0) (seen (make-hash-table :test 'equal)))
    (setf (aref path 0) (story-id story) (gethash (story-id story) seen) t)
    (f::required (and (listp comments) (<= (length comments) 120)) "Oversized discussion.")
    (dolist (c comments)
      (let ((id (comment-id c)) (depth (comment-depth c)))
        (f::required
          (and (typecase story
                 (mastodon-story (and (typep c 'mastodon-comment) (valid-status-p c id)
                                      (equal (item-server id) (item-server (story-id story)))))
                 (lemmy-story (and (typep c 'lemmy-comment) (lemmy-id-p id "comment")
                                   (equal (item-server id) (item-server (story-id story)))
                                   (federated-url-p (lemmy-origin c))))
                 (lobster-story (and (typep c 'lobster-comment) (lobster-id-p id "c/")))
                 (t (item-p id)))
               (not (gethash id seen)) (equal (comment-story-id c) (story-id story))
               (count-p depth) (<= depth level) (<= depth 8)
               (equal (aref path depth) (comment-parent-id c))
               (count-p (comment-time c)) (stringp (comment-by c)) (<= (length (comment-by c)) 128)
               (stringp (comment-text c)) (<= (length (comment-text c)) 65536))
          "Malformed network reply or parent.")
        (setf level (1+ depth) (aref path level) id (gethash id seen) t))))
  comments)

(defun pack-story (s)
  (validate-story s)
  (vector (namespaced (story-id s)) (story-title s) (or (story-url s) "") (or (story-domain s) "")
          (story-by s) (story-score s) (story-time s) (story-descendants s) (story-text s)
          (typecase s
            (mastodon-story (vector (federated-origin s) (or (boosted-by s) "")
                                    (or (content-warning s) "") (status-media s) (or (status-parent s) "")))
            (lemmy-story (vector (lemmy-origin s) (lemmy-community s) (if (sensitive-p s) 1 0)))
            (lobster-story (coerce (story-tags s) 'vector))
            (t (story-kind s)))))

(defun unpack-story (record)
  (destructuring-bind (id title url domain by score time n text kind) (coerce record 'list)
    (let ((sid (native-id id)))
      (validate-story
       (apply #'make-instance
              (cond ((mastodon-id-p sid) 'mastodon-story) ((lemmy-id-p sid "post") 'lemmy-story)
                    ((lobster-id-p sid "s/") 'lobster-story) (t 'hn-story))
              :id sid :title title :url (f::nonempty url) :domain domain
              :by by :score score :time time :descendants n :text text :feed :saved
              (cond ((mastodon-id-p sid)
                     (destructuring-bind (origin boost warning media parent) (coerce kind 'list)
                       (list :origin origin :boost (f::nonempty boost) :warning (f::nonempty warning)
                             :media media :parent (f::nonempty parent))))
                    ((lemmy-id-p sid "post")
                     (destructuring-bind (origin community warning) (coerce kind 'list)
                       (list :origin origin :community community :sensitive (not (zerop warning)))))
                    ((lobster-id-p sid "s/") (list :tags (coerce kind 'list)))
                    (t (list :kind (find kind '(:story :ask :show :job :poll) :test #'string-equal)))))))))

(defun pack-reply (r)
  (vector (pack-story (reply-story r))
          (map 'vector (lambda (c)
                         (apply #'vector (namespaced (comment-id c)) (namespaced (comment-parent-id c))
                                (comment-by c) (comment-time c) (comment-text c)
                                (if (comment-deleted-p c) 1 0)
                                (typecase c
                                  (mastodon-comment (list (federated-origin c) (or (reply-warning c) "")
                                                         (status-media c)))
                                  (lemmy-comment (list (lemmy-origin c))))))
               (reply-chain r))))

(defun unpack-reply (v)
  (let* ((story (unpack-story (aref v 0)))
         (class (typecase story (mastodon-story 'mastodon-comment) (lemmy-story 'lemmy-comment)
                                (lobster-story 'lobster-comment) (t 'hn-comment)))
         (chain (loop for row across (aref v 1) for depth from 0 collect
                  (destructuring-bind (id parent by time text deleted &optional origin warning media) (coerce row 'list)
                    (apply #'make-instance class
                           :story-id (story-id story) :id (native-id id) :parent-id (native-id parent)
                           :by by :text text :time time :deleted-p (= deleted 1)
                           :op-p (equal by (story-by story)) :depth depth
                           (cond ((eq class 'mastodon-comment)
                                  (list :origin origin :warning (f::nonempty warning) :media media))
                                 (origin (list :origin origin))))))))
    (make-reply :story story :chain (validate-tree story (f::required chain "Empty saved reply.")))))

(defun records (store)
  (let ((state (store-state store)))
    (list "complete" (store-origin store)
          (coerce (loop for id being the hash-keys of (hn-state-read-ids state) collect (namespaced id)) 'vector)
          (coerce (loop for id being the hash-keys of (hn-state-seen-comment-counts state)
                          using (hash-value count) collect (vector (namespaced id) count)) 'vector)
          (map 'vector #'pack-story (hn-state-saved-stories state))
          (map 'vector #'pack-reply (store-replies store)))))

(defun restore-records (data &optional (network :hn))
  (destructuring-bind (marker origin read seen stories replies) data
    (f::required (and (equal marker "complete") (member origin '("missing" "empty" "imported") :test #'equal)
                      (every (lambda (v) (and (vectorp v) (not (stringp v)))) (list read seen stories replies)))
                 "Incomplete Folio store.")
    (let ((state (make-hn-local-state)))
      (loop for s across read do (setf (gethash (native-id s) (hn-state-read-ids state)) t))
      (loop for row across seen for n = (aref row 1) do
        (f::required (count-p n) "Invalid comment count.")
        (setf (gethash (native-id (aref row 0)) (hn-state-seen-comment-counts state)) n))
      (setf (hn-state-saved-stories state) (map 'list #'unpack-story stories))
      (let ((saved (map 'list #'unpack-reply replies)))
        (flet ((check (id)
                 (f::required (ecase network
                                (:mastodon (mastodon-id-p id)) (:lemmy (lemmy-id-p id "post"))
                                (:lobsters (lobster-id-p id "s/")) (:hn (item-p id)))
                              "Wrong network in saved state.")))
          (loop for id being the hash-keys of (hn-state-read-ids state) do (check id))
          (loop for id being the hash-keys of (hn-state-seen-comment-counts state) do (check id))
          (dolist (s (hn-state-saved-stories state)) (check (story-id s)))
          (dolist (r saved) (check (story-id (reply-story r)))))
        (make-store :state state :origin origin :replies saved)))))

(defun legacy-story (pl)
  (when (and (listp pl) (integerp (getf pl :id)))
    (make-hn-story
     :id (getf pl :id)
     :title (or (getf pl :title) "")
     :url (getf pl :url)
     :domain (getf pl :domain)
     :by (or (getf pl :by) "")
     :score (or (getf pl :score) 0)
     :time (or (getf pl :time) 0)
     :descendants (or (getf pl :descendants) 0)
     :text (or (getf pl :text) "")
     :kind (or (getf pl :kind) :story)
     :feed :saved
     :saved-p t)))

(defun read-legacy (path)
  ;; Reject corrupt records before recording a completed import.
  (with-open-file (in path :external-format :utf-8)
    (f::required (< 0 (file-length in) (* 16 1024 1024)) "Empty or oversized HN state.")
    (with-standard-io-syntax
      (let ((*read-eval* nil) (*readtable* (copy-readtable nil)))
        ;; No dispatch forms (including circular references and reader macros).
        (set-macro-character #\# (lambda (s c) (declare (ignore s c)) (error "Unexpected dispatch in HN state.")))
        (let ((form (read in)) (end (gensym)) (state (make-hn-local-state)))
          (f::required (and (eq end (read in nil end)) (eql 1 (getf form :version))
                            (= 8 (length form))
                            (every (lambda (k) (listp (getf form k :absent)))
                                   '(:read-ids :seen-comment-counts :saved-stories)))
                       "Invalid or unsupported HN state.")
          (dolist (id (getf form :read-ids))
            (f::required (item-p id) "Invalid read ID.")
            (setf (gethash id (hn-state-read-ids state)) t))
          (dolist (pair (getf form :seen-comment-counts))
            (f::required (and (item-p (car pair)) (count-p (cdr pair))) "Invalid HN counts.")
            (setf (gethash (car pair) (hn-state-seen-comment-counts state)) (cdr pair)))
          (dolist (pl (getf form :saved-stories))
            (f::required (and (stringp (getf pl :text)) (stringp (getf pl :title))
                              (count-p (getf pl :descendants))
                              (not (hn-story-saved-in-state-p state (getf pl :id))))
                         "Invalid HN snapshot.")
            (push (validate-story (legacy-story pl)) (hn-state-saved-stories state)))
          (setf (hn-state-saved-stories state) (nreverse (hn-state-saved-stories state)))
          (make-store :state state
                      :origin (if (or (getf form :read-ids) (getf form :seen-comment-counts)
                                      (getf form :saved-stories)) "imported" "empty")))))))

(defun store-path (network)
  (f::storage (ecase network (:mastodon "mastodon") (:lemmy "lemmy") (:lobsters "lobsters") (:hn "hacker-news"))))

(defun commit-store (store &optional (network :hn))
  (let ((data (records store)))
    (restore-records data network)
    (f::write-records (store-path network) data))
  store)

(defun load-store (&optional (network :hn))
  (let ((path (store-path network)) (legacy (resolve-hn-state-path)))
    (cond ((probe-file path) (restore-records (f::read-records path) network))
          ((and (eq network :hn) (probe-file legacy)) (commit-store (read-legacy legacy)))
          (t (make-store)))))

(defun saved-reply-id (r) (comment-id (car (last (reply-chain r)))))

(defun toggle-reply (store story comments selected)
  (let* ((id (comment-id selected)) (saved (store-replies store)))
    (when (find id saved :key #'saved-reply-id :test #'equal)
      (setf (store-replies store) (remove id saved :key #'saved-reply-id :test #'equal))
      (return-from toggle-reply nil))
    (validate-tree story comments)
    (let ((chain nil))
      (loop for c = selected then (find (comment-parent-id c) comments :key #'comment-id :test #'equal)
            while c do (push (%copy-comment c) chain))
      (dolist (c chain) (setf (comment-collapsed-p c) nil))
      (push (make-reply :story (%copy-story story) :chain chain) (store-replies store))
      t)))
