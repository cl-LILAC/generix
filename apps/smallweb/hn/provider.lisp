(in-package #:generix.folio-hn)

(declaim (ftype function refresh-tail))

(defun network-id (v)
  (cond ((mastodon-view-p v) :mastodon) ((lemmy-view-p v) :lemmy) ((lobsters-p v) :lobsters) (t :hn)))

(defun network-name (v)
  (ecase (network-id v) (:mastodon "Mastodon") (:lemmy "Lemmy") (:lobsters "Lobsters") (:hn "Hacker News")))

(defun last-key (network)
  (ecase network (:mastodon :last-mastodon) (:lemmy :last-lemmy) (:lobsters :last-lobsters) (:hn :last-hn)))

(defun listing-subject (v &optional more)
  "Describe the first part of the listing in V, or with MORE the part after the last one loaded."
  (cond ((mastodon-view-p v)
         (list (mastodon-view-instance v) (view-feed v) (view-query v)
               (if more (cons (view-more v) (mastodon-view-cursors v)) '(nil))))
        ((lemmy-view-p v)
         (list (lemmy-view-instance v) (view-feed v) (view-query v) (lemmy-view-sort v)
               (if more (1+ (lemmy-view-page v)) 1)))
        ((lobsters-p v) (list (view-feed v) (view-query v) (if more (1+ (lobsters-view-page v)) 1)))
        ((eq (view-feed v) :search) (view-query v))
        (t (view-feed v))))

(defun bounded-backend (backend req result)
  (if (or (not (typep backend 'firebase-hn-backend)) (backend-json-reader backend))
      backend
      (make-instance 'firebase-hn-backend
        :algolia-base (backend-algolia-base backend) :firebase-base (backend-firebase-base backend)
        :json-reader (make-json-reader req result))))

(defun fetch-hn (backend op subject)
  (ecase (operation-kind op)
    ((:feed :search)
     (let ((posts (if (eq :feed (operation-kind op))
                      (hn-fetch-feed backend subject :limit 30)
                      (hn-search backend subject :limit 30))))
       (f::required (and (listp posts) (<= (length posts) 30)) "Invalid HN listing.")
       (mapc #'validate-story posts)
       (f::required (= (length posts) (length (remove-duplicates posts :key #'story-id)))
                    "Duplicate HN submission.")
       (make-listing :stories posts)))
    (:thread
     (let* ((copy (%copy-story subject))
            (comments (hn-fetch-comments backend copy :max-depth 8 :max-count 120)))
       (make-discussion :story (validate-story copy) :comments (validate-tree copy comments))))
    ((:user :commenter)
     (let* ((name (if (eq :commenter (operation-kind op)) (comment-by subject) subject))
            (user (hn-fetch-user backend name)))
       (f::required (and (typep user 'hn-user) (equal name (user-id user))
                         (integerp (user-karma user)) (stringp (user-about user)))
                    "Profile unavailable.")
       user))))

(defmethod f:sw-fetch ((b adapter) req)
  (let* ((op (f::request-kind req)) (subject (operation-subject op))
         (result (f::make-result)) (backend (bounded-backend (operation-backend op) req result)))
    (let ((answer
            (catch 'stop-fetch
              (typecase backend
                (mastodon-backend (fetch-mastodon backend op req result))
                (lemmy-backend (fetch-lemmy backend op req result))
                (lobsters-backend (fetch-lobsters backend op req result))
                (t (fetch-hn backend op subject))))))
      (when (stringp answer) (error "~A" answer))
      (setf (f::result-data result) answer)
      result)))

(defmethod f:sw-decode ((b adapter) req result)
  (declare (ignore req))
  (f::result-data result))

(defun request (app kind subject &key more)
  (f::required (not (or (f::offline-p app) (f::closed-p app))) "Offline · local copies only")
  (let* ((v (f::source app))
         (op (make-operation :kind kind :backend (view-backend v)
                             :subject (if (eq kind :feed) (listing-subject v more) subject)))
         (list-p (member kind '(:search :feed)))
         (req (f::make-request :kind op :lane (if list-p :list :detail))))
    (if list-p
        (setf (view-list-token v) op (view-message v) nil)
        (setf (view-detail-token v) op (view-problem v) nil))
    (f::status app (f::cat "Loading from " (network-name v) "…"))
    (f::enqueue app (cons (make-instance 'adapter) req))
    (when list-p (refresh-tail app v))))

(defun current-operation-p (v op)
  (and (eq (view-backend v) (operation-backend op))
       (case (operation-kind op)
         ((:feed :search) (and (eq op (view-list-token v))
                              (or (equal (operation-subject op) (listing-subject v))
                                  (equal (operation-subject op) (listing-subject v t)))))
         (:thread (and (eq op (view-detail-token v)) (eq (operation-subject op) (view-story v))))
         (:user (and (eq op (view-detail-token v)) (view-story v)
                     (equal (operation-subject op) (story-by (view-story v)))))
         (:commenter (and (eq op (view-detail-token v)) (eq :discussion (view-mode v))
                          (eql (view-selected v) (comment-id (operation-subject op))))))))
