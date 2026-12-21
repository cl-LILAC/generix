;;;; Read-only Lobsters provider for Folio's ranked lists and discussions.
(in-package #:generix.folio-hn)

(defstruct (lobsters-view (:include view)) (page 1))

(defclass lobsters-backend ()
  ((transport :initarg :transport :initform (make-instance 'f::feed) :reader lobsters-transport)))

(defun lobsters-p (v)
  (and (view-p v) (typep (view-backend v) 'lobsters-backend)))

(defun network-name (v)
  (if (lobsters-p v) "Lobsters" "Hacker News"))

(defun listing-subject (v)
  (cond ((lobsters-p v) (list (view-feed v) (view-query v) (lobsters-view-page v)))
        ((eq (view-feed v) :search) (view-query v))
        (t (view-feed v))))

(defconstant +last-page+ 100)

(defun lobsters-list-url (feed query page)
  (f::required (and (integerp page) (<= 1 page +last-page+)) "Page outside the browsing limit.")
  (let ((path (ecase feed
                (:hottest (if (= page 1) "hottest" ""))
                (:newest "newest")
                (:active "active")
                (:tag (f::required (valid-tag-p query) "Enter a single tag, for example lisp.")
                      (f::cat "t/" query)))))
    (format nil "https://lobste.rs/~A~A.json" path
            (if (= page 1) "" (format nil "~:[~;/~]page/~D" (plusp (length path)) page)))))

(defun lobsters-api-p (url)
  (multiple-value-bind (scheme host port) (f::endpoint url)
    (and (equal scheme "https") (equal host "lobste.rs") (= port 443))))

(defun lobsters-time (stamp)
  ;; Rails sends ISO 8601 with fractional seconds and the server's UTC offset.
  (when (null stamp) (return-from lobsters-time 0))
  (f::required (and (stringp stamp) (<= 20 (length stamp) 40)) "Invalid submission date.")
  (flet ((number-at (start &optional (length 2))
           (parse-integer stamp :start start :end (+ start length))))
    (let* ((pos (position-if (lambda (c) (find c "+-Z")) stamp :start 19))
           (offset (case (and pos (char stamp pos))
                     (#\Z 0)
                     ((#\+ #\-) (* (if (char= #\+ (char stamp pos)) 1 -1)
                                    (+ (* 3600 (number-at (+ 1 pos))) (* 60 (number-at (+ 4 pos))))))
                     (t (error "Missing time zone.")))))
      (- (encode-universal-time (number-at 17) (number-at 14) (number-at 11)
                                (number-at 8) (number-at 5) (number-at 0 4) 0)
         offset +unix-epoch-offset+))))

(defun lobsters-id (prefix raw)
  (f::required (and (stringp raw) (<= 1 (length raw) 16) (every #'f::ascii-word-p raw))
               "Bad Lobsters short ID.")
  (f::cat prefix raw))

(defun lobsters-story (object feed)
  (flet ((field (k) (json:json-field object k)))
    (let* ((url (f::nonempty (field "url"))) (tags (field "tags")))
      (f::required (and (typep tags '(vector t)) (not (stringp tags)) (<= (length tags) 32)
                        (typep (field "score") 'fixnum) (count-p (field "comment_count")))
                   "Invalid Lobsters listing.")
      (validate-story
        (make-instance 'lobster-story
          :id (lobsters-id "s/" (field "short_id")) :title (field "title") :url url
          :domain (if url (hn-extract-domain url) "lobste.rs") :tags (coerce tags 'list)
          :by (or (field "submitter_user") "[deleted]") :time (lobsters-time (field "created_at"))
          :score (field "score") :descendants (field "comment_count") :feed feed
          :text (or (field "description_plain") (hn-decode-html (field "description"))))))))

(defclass unavailable-parent (lobster-comment) ())

(defun reply-count (comments)
  (count-if-not (lambda (c) (typep c 'unavailable-parent)) comments))

(defun lobsters-comment (story id parent depth row)
  (let* ((missing (eq row :missing))
         (deleted (or missing (eq t (json:json-field row "is_deleted"))
                              (eq t (json:json-field row "is_moderated"))))
         (by (if deleted "[deleted]" (or (json:json-field row "commenting_user") "[deleted]"))))
    (make-instance (if missing 'unavailable-parent 'lobster-comment)
      :story-id (story-id story) :id id :parent-id parent :depth depth
      :deleted-p deleted :by by :op-p (and (not deleted) (equal by (story-by story)))
      :time (if deleted 0 (lobsters-time (json:json-field row "created_at")))
      :text (cond (missing "[parent unavailable]")
                  (deleted "[deleted]")
                  (t (or (json:json-field row "comment_plain")
                         (hn-decode-html (json:json-field row "comment"))))))))

(defun lobsters-comments (story rows)
  ;; The wire format is flat. Rebuild preorder from parent IDs, independent of
  ;; arrival order or reported depth. Never attach an orphan to a nearby reply.
  (f::required (and (vectorp rows) (not (stringp rows)) (<= (length rows) 4096))
               "Missing or oversized Lobsters discussion.")
  (let ((by-id (make-hash-table :test 'equal)) (children (make-hash-table :test 'equal))
        (root (story-id story)) (parents nil) (result nil) (visited 0) (left 120))
    (flet ((remember (id parent row)
             (f::required (not (gethash id by-id)) "Duplicate Lobsters comment.")
             (setf (gethash id by-id) row)
             (push id (gethash parent children))))
      (loop for row across rows
            for id = (lobsters-id "c/" (json:json-field row "short_id"))
            for raw = (json:json-field row "parent_comment")
            for parent = (if raw (lobsters-id "c/" raw) root)
            do (remember id parent row) (push parent parents))
      (dolist (parent (nreverse parents))
        (unless (or (equal parent root) (gethash parent by-id)) (remember parent root :missing))))
    ;; Visit even the portion beyond the display limit to detect cycles.
    ;; Pushing siblings in reverse order preserves the site's ranking.
    (loop with stack = (list (list root nil -1))
          while stack do
      (destructuring-bind (id parent depth) (pop stack)
        (dolist (child (gethash id children)) (push (list child id (1+ depth)) stack))
        (when parent
          (incf visited)
          (when (and (<= depth 8) (plusp left))
            (decf left)
            (push (lobsters-comment story id parent depth (gethash id by-id)) result)))))
    (f::required (= visited (hash-table-count by-id)) "Cycle in Lobsters discussion.")
    (setf (story-descendants story) (max (length rows) (story-descendants story)))
    (validate-tree story (nreverse result))))

(defun fetch-lobsters (backend op req result)
  (let ((read-json (make-json-reader req result :allowed #'lobsters-api-p :http (lobsters-transport backend)))
        (subject (operation-subject op)))
    (ecase (operation-kind op)
      (:feed
       (let ((rows (funcall read-json (apply #'lobsters-list-url subject))))
         (f::required (and (vectorp rows) (not (stringp rows)) (<= (length rows) 100))
                      "Unexpected Lobsters listing.")
         (let ((posts (loop for row across rows collect (lobsters-story row (first subject)))))
           (f::required (= (length posts) (length (remove-duplicates posts :key #'story-id :test #'equal)))
                        "Duplicate Lobsters story.")
           (make-listing :stories posts))))
      (:thread
       (f::required (and (typep subject 'lobster-story) (lobster-id-p (story-id subject) "s/"))
                    "Invalid Lobsters story.")
       (let* ((row (funcall read-json (f::cat (permalink subject) ".json")))
              (post (lobsters-story row (story-feed subject))))
         (f::required (equal (story-id subject) (story-id post)) "Wrong Lobsters discussion.")
         (make-discussion :story post :comments (lobsters-comments post (json:json-field row "comments"))))))))
