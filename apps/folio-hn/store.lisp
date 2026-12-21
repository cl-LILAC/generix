;;;; HN's numeric IDs stop at this adapter. No shared library or feed records
;;;; are rewritten by the import, and rollback can still use hn-state.sexp.
(defpackage #:generix.folio-hn
  (:use #:cl #:generix.ui #:generix.protocol #:generix.hacker-news)
  (:export #:folio-hn-package-version #:folio-hn-package-self-check)
  (:local-nicknames (#:f #:generix.smallweb) (#:hn #:generix.hacker-news)
                    (#:win #:generix.windows) (#:agent #:generix.agentic)))
(in-package #:generix.folio-hn)

(defstruct store (state (make-hn-local-state)) replies (origin "missing"))
(defstruct reply story chain)

(defun item-p (n) (and (typep n 'fixnum) (plusp n)))
(defun count-p (n) (and (typep n 'fixnum) (not (minusp n))))
(defun key (id &optional parent)
  (f::make-post-key :provider "hn" :instance "news.ycombinator.com"
                    :item (write-to-string id) :parent (when parent (write-to-string parent))))
(defun namespaced (id)
  (let ((k (key (f::required (and (item-p id) id) "Invalid HN id."))))
    (format nil "~A/~A/~A" (f::post-key-provider k) (f::post-key-instance k) (f::post-key-item k))))
(defun native-id (s)
  (let ((id (parse-integer s :start (1+ (position #\/ s :from-end t)))))
    (f::required (equal s (namespaced id)) "Unexpected HN namespace.")
    id))

(defun validate-story (story)
  (f::required
    (and (typep story 'hn-story) (item-p (story-id story))
         (every #'stringp (list (story-title story) (story-by story) (story-text story)))
         (plusp (length (story-title story))) (<= (length (story-title story)) 4096)
         (<= (length (story-by story)) 128) (<= (length (story-text story)) 262144)
         (or (null (story-url story)) (and (stringp (story-url story)) (<= (length (story-url story)) 4096)))
         (or (null (story-domain story)) (stringp (story-domain story)))
         (every #'count-p (list (story-time story) (story-score story) (story-descendants story)))
         (member (story-kind story) '(:story :show :ask :job :poll)))
    "Malformed Hacker News submission.")
  story)

(defun validate-tree (story comments)
  ;; The backend returns preorder. Require each parent on the current path.
  (let ((path (make-array 10 :initial-element nil)) (level 0) (seen (make-hash-table)))
    (setf (aref path 0) (story-id story) (gethash (story-id story) seen) t)
    (f::required (and (listp comments) (<= (length comments) 120)) "Oversized discussion.")
    (dolist (c comments)
      (let ((id (comment-id c)) (depth (comment-depth c)))
        (f::required
          (and (item-p id) (not (gethash id seen)) (eql (comment-story-id c) (story-id story))
               (count-p depth) (<= depth level) (<= depth 8)
               (eql (aref path depth) (comment-parent-id c))
               (count-p (comment-time c)) (stringp (comment-by c)) (<= (length (comment-by c)) 128)
               (stringp (comment-text c)) (<= (length (comment-text c)) 65536))
          "Malformed Hacker News reply or parent.")
        (setf level (1+ depth) (aref path level) id (gethash id seen) t))))
  comments)

(defun pack-story (s)
  (validate-story s)
  (vector (namespaced (story-id s)) (story-title s) (or (story-url s) "") (or (story-domain s) "")
          (story-by s) (story-score s) (story-time s) (story-descendants s) (story-text s) (story-kind s)))

(defun unpack-story (record)
  (destructuring-bind (id title url domain by score time n text kind) (coerce record 'list)
    (validate-story
      (make-hn-story :id (native-id id) :title title :url (f::nonempty url) :domain domain
                     :by by :score score :time time :descendants n :text text :feed :saved
                     :kind (find kind '(:story :ask :show :job :poll) :test #'string-equal)))))

(defun pack-reply (r)
  (vector (pack-story (reply-story r))
          (map 'vector (lambda (c)
                         (vector (namespaced (comment-id c)) (namespaced (comment-parent-id c))
                                 (comment-by c) (comment-time c) (comment-text c)
                                 (if (comment-deleted-p c) 1 0)))
               (reply-chain r))))

(defun unpack-reply (v)
  (let* ((story (unpack-story (aref v 0)))
         (chain (loop for row across (aref v 1) for depth from 0 collect
                  (destructuring-bind (id parent by time text deleted) (coerce row 'list)
                    (make-hn-comment :story-id (story-id story) :id (native-id id) :parent-id (native-id parent)
                                     :by by :text text :time time :deleted-p (= deleted 1)
                                     :op-p (equal by (story-by story)) :depth depth)))))
    (make-reply :story story :chain (validate-tree story (f::required chain "Empty saved reply.")))))

(defun records (store)
  (let ((state (store-state store)))
    (list "complete" (store-origin store)
          (coerce (loop for id being the hash-keys of (hn-state-read-ids state) collect (namespaced id)) 'vector)
          (coerce (loop for id being the hash-keys of (hn-state-seen-comment-counts state)
                          using (hash-value count) collect (vector (namespaced id) count)) 'vector)
          (map 'vector #'pack-story (hn-state-saved-stories state))
          (map 'vector #'pack-reply (store-replies store)))))

(defun restore-records (data)
  (destructuring-bind (marker origin read seen stories replies) data
    (f::required (and (equal marker "complete") (member origin '("missing" "empty" "imported") :test #'equal)
                      (every (lambda (v) (and (vectorp v) (not (stringp v)))) (list read seen stories replies)))
                 "Incomplete Folio HN store.")
    (let ((state (make-hn-local-state)))
      (loop for s across read do (setf (gethash (native-id s) (hn-state-read-ids state)) t))
      (loop for row across seen for n = (aref row 1) do
        (f::required (count-p n) "Invalid comment count.")
        (setf (gethash (native-id (aref row 0)) (hn-state-seen-comment-counts state)) n))
      (setf (hn-state-saved-stories state) (map 'list #'unpack-story stories))
      (make-store :state state :origin origin :replies (map 'list #'unpack-reply replies)))))

(defun read-legacy (path)
  ;; The standalone loader deliberately tolerates bad records. Import must
  ;; distinguish those from a real, empty v1 file before publishing anything.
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
                              (not (hn::hn-story-saved-in-state-p state (getf pl :id))))
                         "Invalid HN snapshot.")
            (push (validate-story (hn::%plist-to-story pl)) (hn-state-saved-stories state)))
          (setf (hn-state-saved-stories state) (nreverse (hn-state-saved-stories state)))
          (make-store :state state
                      :origin (if (or (getf form :read-ids) (getf form :seen-comment-counts)
                                      (getf form :saved-stories)) "imported" "empty")))))))

(defun commit-store (store)
  (let ((data (records store)))
    (restore-records data)
    (f::write-records (f::storage "hacker-news") data))
  store)

(defun load-store ()
  (let ((path (f::storage "hacker-news")) (legacy (resolve-hn-state-path)))
    (cond ((probe-file path) (restore-records (f::read-records path)))
          ((probe-file legacy) (commit-store (read-legacy legacy)))
          (t (make-store)))))

(defun saved-reply-id (r) (comment-id (car (last (reply-chain r)))))

(defun toggle-reply (store story comments selected)
  (let* ((id (comment-id selected)) (saved (store-replies store)))
    (when (find id saved :key #'saved-reply-id)
      (setf (store-replies store) (remove id saved :key #'saved-reply-id))
      (return-from toggle-reply nil))
    (validate-tree story comments)
    (let ((chain nil))
      (loop for c = selected then (find (comment-parent-id c) comments :key #'comment-id)
            while c do (push (hn::%copy-comment c) chain))
      (dolist (c chain) (setf (comment-collapsed-p c) nil))
      (push (make-reply :story (hn::%copy-story story) :chain chain) (store-replies store))
      t)))
