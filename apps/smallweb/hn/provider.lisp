(in-package #:generix.folio-hn)

;; Operations have no references to the window. In particular, filling in
;; self-text on an Algolia response must not mutate a retained story.
(defstruct operation backend kind subject)
(defstruct listing stories)
(defstruct discussion story comments)
(defclass adapter (f::backend) ())
(defstruct view backend (feed :top) (query "") boosted posts highlighted
           story comments selected loaded excerpt (mode :discussion) (focus :list)
           list-restricted restricted (positions nil) list-token detail-token)

(defun bounded-backend (backend req result)
  (if (or (not (typep backend 'firebase-hn-backend)) (backend-json-reader backend))
      backend
      (make-instance 'firebase-hn-backend
        :algolia-base (backend-algolia-base backend) :firebase-base (backend-firebase-base backend)
        :json-reader (make-json-reader req result))))

(defmethod f:sw-fetch ((b adapter) req)
  (let* ((op (f::request-kind req)) (subject (operation-subject op))
         (result (f::make-result)) (backend (bounded-backend (operation-backend op) req result)))
    (let ((answer
            (catch 'stop-fetch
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
                   user))))))
      (when (stringp answer) (error "~A" answer))
      (setf (f::result-data result) answer)
      result)))

(defmethod f:sw-decode ((b adapter) req result)
  (declare (ignore req))
  (f::result-data result))

(defun request (app kind subject)
  (f::required (not (or (f::offline-p app) (f::closed-p app))) "Offline · local copies only")
  (let* ((v (f::source app))
         (op (make-operation :kind kind :backend (view-backend v) :subject subject))
         (list-p (member kind '(:search :feed)))
         (req (f::make-request :kind op :lane (if list-p :list :detail))))
    (if list-p (setf (view-list-token v) op) (setf (view-detail-token v) op))
    (f::status app (if list-p "Loading stories…" "Loading from Hacker News…"))
    (f::enqueue app (cons (make-instance 'adapter) req))))

(defun current-operation-p (v op)
  (and (eq (view-backend v) (operation-backend op))
       (case (operation-kind op)
         ((:feed :search) (and (eq op (view-list-token v))
                              (equal (operation-subject op)
                                     (if (eq (view-feed v) :search) (view-query v) (view-feed v)))))
         (:thread (and (eq op (view-detail-token v)) (eq (operation-subject op) (view-story v))))
         (:user (and (eq op (view-detail-token v)) (view-story v)
                     (equal (operation-subject op) (story-by (view-story v)))))
         (:commenter (and (eq op (view-detail-token v)) (eq :discussion (view-mode v))
                          (eql (view-selected v) (comment-id (operation-subject op))))))))
