;;;; Local-only article matching. Neither DNS nor a provider search is needed.
(in-package #:generix.folio-hn)

(declaim (ftype function open-post show-mode request))

(defun public-article-host-p (host)
  (let ((labels (f::split host #\.)))
    (and (rest labels)
         (not (member (car (last labels))
                      '("localhost" "local" "localdomain" "internal" "lan" "home" "arpa" "onion" "invalid" "test")
                      :test #'equal))
         (or (and (some #'alpha-char-p (car (last labels)))
                  (not (f::prefix "0x" (car (last labels)))))
             (and (= (length labels) 4)
                  (every (lambda (s) (and (<= (length s) 3) (every #'digit-char-p s))) labels)
                  (let ((ip (map 'vector #'parse-integer labels)))
                    (and (every (lambda (n) (<= n 255)) ip)
                         (equal host (f::address-string ip)) (f::public-ip-p ip))))))))

(defun article-key (url)
  ;; Use the original suffix. ENDPOINT strips fragments and supplies a slash,
  ;; both of which would change equivalence for these deliberately strict keys.
  (ignore-errors
    (multiple-value-bind (scheme host port path origin) (f::endpoint url)
      (declare (ignore path))
      (when (and (member scheme '("http" "https") :test #'equal) (public-article-host-p host))
        (format nil "~A://~A~@[:~D~]~A" scheme host
                (unless (= port (cdr (assoc scheme f::+ports+ :test #'equal))) port)
                (subseq url (length origin)))))))

(defun entry-key (entry)
  ;; A linkless RSS item falls back to the subscription URL. Only a real
  ;; article link (also present after a cache round trip) can form a match.
  (when (and (typep entry 'f:feed-entry) (not (f::private-p entry))
             (some (lambda (block)
                     (and (eq :section (first block))
                          (some (lambda (r) (and (consp r) (equal (third r) (f:document-url entry))))
                                (f::runs block))))
                   (f::blocks entry)))
    (article-key (f:document-url entry))))

(defun local-entry (app url)
  (let ((library (f::library-of app)))
    (flet ((matches (d) (equal url (entry-key d))))
      (or (loop for r in (f::shelf-revisions library)
                thereis (and (f::reusable-p r) (typep (first (f::revision-docs r)) 'f:feed-source)
                             (find-if #'matches (rest (f::revision-docs r)))))
          (find-if #'matches (f::shelf-saved library))))))

(defstruct reference url story location)

(defun index-view (app v posts)
  ;; Store only references to locally encountered posts, keyed by provider
  ;; and native ID. A newer listing must not replace an open comment tree.
  (let ((index (f::article-index app)) (loc (f::current app)))
    ;; Do not keep entire lists or trees alive after the window evicts them.
    (let ((keep (make-hash-table)))
      (setf (gethash loc keep) t)
      (dolist (key '(:last-hn :last-lobsters))
        (setf (gethash (gethash key (f::source-data app)) keep) t))
      (dolist (entry (f::past app)) (setf (gethash entry keep) t))
      (dolist (entry (f::future app)) (setf (gethash entry keep) t))
      (maphash (lambda (id ref)
                 (unless (gethash (reference-location ref) keep) (remhash id index)))
               index))
    (flet ((remember (s detail restricted)
             (let* ((id (story-id s)) (old (gethash id index))
                    (url (and (not restricted) (article-key (story-url s)))))
               (cond ((not url) (remhash id index))
                     ((or detail (not old) (not (equal url (reference-url old)))
                          (null (view-story (f::location-source (reference-location old)))))
                      (setf (gethash id index) (make-reference :url url :story s :location loc)))))))
      (unless (eq :replies (view-feed v))
        (dolist (s posts) (remember s nil (view-list-restricted v))))
      (when (and (view-story v) (not (view-excerpt v)))
        (remember (view-story v) t (view-restricted v))))))

(defun exclusions ()
  (let ((records (f::read-records (f::storage "separate"))))
    (f::required (every #'stringp records) "Invalid separated story list.")
    records))

(defun separated-p (app s)
  ;; An unreadable preference file must not prevent opening a discussion.
  ;; Leave it untouched and disable matches until recovery.
  (let ((cache (f::source-data app)))
    (unless (nth-value 1 (gethash :separate cache))
      (setf (gethash :separate cache) (handler-case (exclusions) (error () :unavailable))))
    (let ((ids (gethash :separate cache)))
      (or (eq :unavailable ids) (member (namespaced (story-id s)) ids :test #'equal)))))

(defun matched-url (app v)
  (let ((s (view-story v)))
    (and s (not (view-restricted v)) (not (view-excerpt v))
         (not (separated-p app s)) (article-key (story-url s)))))

(defun matched-entry (app v)
  (let ((url (matched-url app v)))
    (and url (local-entry app url))))

(defun match-control (app v)
  (let ((s (view-story v)))
    (when (and (not (view-restricted v)) (not (view-excerpt v)) (article-key (story-url s))
               (or (separated-p app s) (ui-visible-p (f::widget app :related))))
      (when (eq :unavailable (gethash :separate (f::source-data app)))
        (return-from match-control (f::text-block "Matching disabled. Check separate.json." :warning)))
      (let ((apart (separated-p app s)) (id (namespaced (story-id s))))
        (ui-btn (if apart "Restore article matches" "Separate this submission")
          (lambda ()
            (f::safely app
              (let ((next (if apart (remove id (exclusions) :test #'equal)
                              (adjoin id (exclusions) :test #'equal))))
                (f::write-records (f::storage "separate") next)
                (setf (gethash :separate (f::source-data app)) next))
              (f::draw-page app)
              (f::status app (if apart "Matches restored." "Submission separated."))))
          :id :separate)))))

(defun open-reference (app ref)
  (let* ((loc (reference-location ref)) (v (f::location-source loc)) (s (reference-story ref)))
    (cond ((not (and (view-story v) (equal (story-id (view-story v)) (story-id s))))
           (open-post app s :from loc))
          ((eq loc (f::current app)) (show-mode app :discussion))
          (t
           (let ((offset (if (eq :discussion (view-mode v)) (f::location-offset loc)
                             (getf (view-positions v) :discussion 0))))
             (unless (eq :discussion (view-mode v))
               (setf (getf (view-positions v) (view-mode v)) (f::location-offset loc)))
             (setf (view-mode v) :discussion (view-focus v) :reader)
             (f::visit app nil :source v :restore loc :position offset)
             (unless (or (view-loaded v) (f::offline-p app) (eq (view-feed v) :saved))
               (request app :thread s)))))))

(defun discussion-choice (app refs lobsters)
  (let* ((name (if lobsters "Lobsters" "HN"))
         (s (reference-story (first refs)))
         (v (f::source app)))
    (ui-btn (if (rest refs) (format nil "~A (~D)" name (length refs))
                (format nil "~A ~D" name (story-descendants s)))
      (lambda ()
        (f::safely app
          (if (rest refs)
              (f::prompt app (f::cat name " discussions")
                (loop for item in refs collect
                  (let ((ref item) (post (reference-story item)))
                    (ui-btn (format nil "~A · ~A · ~D repl~:@P" (story-by post)
                                    (story-title post) (story-descendants post))
                            (lambda () (f::safely app (open-reference app ref)))))))
              (open-reference app (first refs)))))
      :weight 1 :id (if lobsters :match-lobsters :match-hn)
      :tooltip (format nil "~A · ~A" name (story-title s))
      :active-fn (lambda () (and (view-p v) (eq :discussion (view-mode v)) (eq lobsters (lobsters-p v)))))))

(defun choices (app url &optional entry)
  (when (and url (plusp (hash-table-count (f::article-index app))))
    (let ((feed (or entry (local-entry app url))) (hn nil) (lobsters nil))
      (loop for ref being the hash-values of (f::article-index app)
            for s = (reference-story ref)
            when (and (equal url (reference-url ref)) (not (separated-p app s)))
              do (if (typep s 'lobster-story) (push ref lobsters) (push ref hn)))
      (when (or (and feed (or hn lobsters)) (and hn lobsters) (rest hn) (rest lobsters))
        (remove nil
          (list (when feed
                  (ui-btn "Feed" (lambda () (f::safely app (f::visit app feed)))
                          :id :match-feed :weight 1 :tooltip (f:document-source feed)
                          :active-fn (lambda () (eq feed (f::shown app)))))
                (when hn (discussion-choice app hn nil))
                (when lobsters (discussion-choice app lobsters t))))))))

(defmethod f::related-actions (app (v view))
  (choices app (matched-url app v)))

(defmethod f::related-actions (app (entry f:feed-entry))
  (unless (some (lambda (r) (and (f::revision-ephemeral r) (member entry (f::revision-docs r))))
                (f::shelf-revisions (f::library-of app)))
    (choices app (entry-key entry) entry)))
