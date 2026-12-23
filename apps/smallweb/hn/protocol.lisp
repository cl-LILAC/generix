;;;; Folio's Hacker News source. Keep existing Listener forms and user filters working.
(defpackage #:generix.folio-hn
  (:nicknames #:generix.hacker-news)
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:agent #:generix.agentic)
                    (#:f #:generix.smallweb)
                    (#:json #:generix.json)
                    (#:win #:generix.windows)
                    (#:session #:generix.session))
  (:export
   ;; Domain presentation models
   #:hn-story #:make-hn-story
   #:story-id #:story-title #:story-url #:story-domain #:story-by
   #:story-score #:story-time #:story-descendants #:story-text #:story-kids
   #:story-kind #:story-feed #:story-read-p #:story-saved-p
   #:story-last-seen-comments #:story-new-comments-delta
   #:story-boosted-p #:story-boost-tag
   #:hn-story-hn-url #:hn-extract-domain #:hn-format-age
   #:hn-comment #:make-hn-comment
   #:comment-id #:comment-parent-id #:comment-story-id #:comment-by
   #:comment-time #:comment-text #:comment-kids #:comment-depth
   #:comment-collapsed-p #:comment-op-p #:comment-deleted-p
   #:comment-children-loaded-p
   #:hn-user #:make-hn-user
   #:user-id #:user-karma #:user-created #:user-about
   ;; Backend protocol & implementations
   #:hn-backend-protocol
   #:hn-fetch-feed #:hn-fetch-item #:hn-fetch-comments #:hn-search #:hn-fetch-user
   #:firebase-hn-backend #:mock-hn-backend
   #:*hn-backend* #:hn-decode-html #:hn-url-encode
   ;; Live Lisp filter / boost predicates
   #:*hn-mute-domains* #:*hn-boost-predicates*
   #:hn-story-muted-p #:hn-story-boost-tag #:hn-apply-filters
   ;; Persistent local state
   #:*hn-state-path* #:resolve-hn-state-path
   #:hn-local-state #:make-hn-local-state
   #:hn-state-read-ids #:hn-state-saved-stories #:hn-state-seen-comment-counts
   #:hn-mark-story-read #:hn-toggle-story-saved
   #:hn-decorate-story-with-state #:hn-saved-stories-list
   ;; Notes clipping & browser hooks
   #:*hn-notes-directory* #:*hn-open-url-fn* #:*hn-open-note-fn*
   #:open-hacker-news #:hn-visible-comments))

(in-package #:generix.folio-hn)

;;; ---------------------------------------------------------------------------
;;; 1. Domain Helpers (URLs, Domains, Ages)
;;; ---------------------------------------------------------------------------

(defconstant +unix-epoch-offset+ 2208988800
  "Seconds between Common Lisp universal time (1900-01-01) and Unix epoch (1970-01-01).")

(defun hn-now-unix ()
  "Current Unix timestamp in integer seconds."
  (max 0 (- (get-universal-time) +unix-epoch-offset+)))

(defun hn-story-hn-url (story-or-id)
  "Return the canonical Hacker News discussion URL for STORY-OR-ID."
  (let ((id (if (typep story-or-id 'hn-story) (story-id story-or-id) story-or-id)))
    (format nil "https://news.ycombinator.com/item?id=~A" id)))

(defun hn-extract-domain (url)
  "Extract a concise lowercase hostname (stripping leading www.) from URL, or \"\"."
  (if (or (null url) (not (stringp url)) (zerop (length url)))
      ""
      (let* ((scheme-pos (search "://" url))
             (start (if scheme-pos (+ scheme-pos 3) 0))
             (end (or (position-if (lambda (c) (member c '(#\/ #\? #\# #\:))) url :start start)
                      (length url)))
             (host (string-downcase (subseq url start end))))
        (if (and (>= (length host) 4) (string= "www." host :end2 4))
            (subseq host 4)
            host))))

(defun hn-format-age (unix-time &optional (now (hn-now-unix)))
  "Format UNIX-TIME as a compact Hacker News relative age string (e.g. \"45m\", \"2h\", \"3d\")."
  (if (or (null unix-time) (not (integerp unix-time)) (<= unix-time 0))
      ""
      (let ((delta (max 0 (- now unix-time))))
        (cond
          ((< delta 60) "just now")
          ((< delta 3600) (format nil "~Dm" (floor delta 60)))
          ((< delta 86400) (format nil "~Dh" (floor delta 3600)))
          ((< delta (* 86400 365)) (format nil "~Dd" (floor delta 86400)))
          (t (format nil "~Dy" (floor delta (* 86400 365))))))))

(defun hn-format-iso-date (&optional (ut (get-universal-time)))
  "Format universal time UT as YYYY-MM-DD."
  (multiple-value-bind (sec min hr day month year) (decode-universal-time ut)
    (declare (ignore sec min hr))
    (format nil "~4,'0D-~2,'0D-~2,'0D" year month day)))

;;; ---------------------------------------------------------------------------
;;; 2. First-Class CLOS Presentation Models
;;; ---------------------------------------------------------------------------

(defclass hn-story ()
  ((id :initarg :id :initform 0 :accessor story-id)
   (title :initarg :title :initform "" :accessor story-title)
   (preview :initarg :preview :initform nil :reader story-preview)
   (url :initarg :url :initform nil :accessor story-url)
   (domain :initarg :domain :initform nil :accessor story-domain)
   (by :initarg :by :initform "" :accessor story-by)
   (score :initarg :score :initform 0 :accessor story-score)
   (time :initarg :time :initform 0 :accessor story-time)
   (descendants :initarg :descendants :initform 0 :accessor story-descendants)
   (text :initarg :text :initform "" :accessor story-text)
   (kids :initarg :kids :initform nil :accessor story-kids)
   (kind :initarg :kind :initform :story :accessor story-kind)
   (feed :initarg :feed :initform :top :accessor story-feed)
   (read-p :initarg :read-p :initform nil :accessor story-read-p)
   (saved-p :initarg :saved-p :initform nil :accessor story-saved-p)
   (last-seen-comments :initarg :last-seen-comments :initform nil :accessor story-last-seen-comments)
   (new-comments-delta :initarg :new-comments-delta :initform 0 :accessor story-new-comments-delta)
   (boosted-p :initarg :boosted-p :initform nil :accessor story-boosted-p)
   (boost-tag :initarg :boost-tag :initform nil :accessor story-boost-tag))
  (:documentation "A Hacker News story presentation with local read/saved/boost metadata."))

(defmethod initialize-instance :after ((s hn-story) &key)
  (when (or (null (story-domain s)) (and (stringp (story-domain s)) (zerop (length (story-domain s)))))
    (setf (story-domain s)
          (let ((d (hn-extract-domain (story-url s))))
            (if (plusp (length d)) d "news.ycombinator.com"))))
  (unless (story-title s) (setf (story-title s) ""))
  (unless (story-by s) (setf (story-by s) ""))
  (unless (story-text s) (setf (story-text s) ""))
  (unless (integerp (story-score s)) (setf (story-score s) 0))
  (unless (integerp (story-descendants s)) (setf (story-descendants s) 0)))

(defun make-hn-story (&rest initargs)
  "Construct an HN-STORY from INITARGS, deriving a missing domain from the URL."
  (apply #'make-instance 'hn-story initargs))

(dolist (pair '((story-id . "Hacker News item ID of the story.")
                (story-title . "Headline shown in the list and thread header.")
                (story-url . "External article URL, if supplied by the submitter.")
                (story-domain . "Host label shown beside the story.")
                (story-by . "Username of the story submitter.")
                (story-score . "Number of points reported for the story.")
                (story-time . "Submission time in Unix seconds.")
                (story-descendants . "Reported comment count, including nested replies.")
                (story-text . "Body of a text submission, or an empty string.")
                (story-kids . "IDs of the top-level comments in display order.")
                (story-kind . "Kind of submission, such as :STORY, :ASK or :SHOW.")
                (story-feed . "Feed from which the story was retrieved.")
                (story-read-p . "Whether this reader has marked the story as read.")
                (story-saved-p . "Whether the story is bookmarked for offline reading.")
                (story-last-seen-comments . "Comment count at the last read, or NIL if unseen.")
                (story-new-comments-delta . "Increase in comment count since the last read.")
                (story-boosted-p . "Whether a live boost predicate matched the story.")
                (story-boost-tag . "Badge text from the matching boost predicate, if any.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defclass hn-comment ()
  ((id :initarg :id :initform 0 :accessor comment-id)
   (parent-id :initarg :parent-id :initform nil :accessor comment-parent-id)
   (story-id :initarg :story-id :initform nil :accessor comment-story-id)
   (by :initarg :by :initform "" :accessor comment-by)
   (time :initarg :time :initform 0 :accessor comment-time)
   (text :initarg :text :initform "" :accessor comment-text)
   (kids :initarg :kids :initform nil :accessor comment-kids)
   (depth :initarg :depth :initform 0 :accessor comment-depth)
   (collapsed-p :initarg :collapsed-p :initform nil :accessor comment-collapsed-p)
   (op-p :initarg :op-p :initform nil :accessor comment-op-p)
   (deleted-p :initarg :deleted-p :initform nil :accessor comment-deleted-p)
   (children-loaded-p :initarg :children-loaded-p :initform t :accessor comment-children-loaded-p))
  (:documentation "A Hacker News comment node in a foldable discussion tree."))

(defmethod initialize-instance :after ((c hn-comment) &key)
  (unless (comment-by c) (setf (comment-by c) "[deleted]"))
  (unless (comment-text c) (setf (comment-text c) "")))

(defun make-hn-comment (&rest initargs)
  "Construct an HN-COMMENT from INITARGS."
  (apply #'make-instance 'hn-comment initargs))

(dolist (pair '((comment-id . "Hacker News item ID of the comment.")
                (comment-parent-id . "ID of the story or comment being answered.")
                (comment-story-id . "ID of the story containing this discussion.")
                (comment-by . "Comment author's username or a placeholder for a deleted account.")
                (comment-time . "Comment posting time in Unix seconds.")
                (comment-text . "Decoded body of the comment.")
                (comment-kids . "IDs of direct replies in display order.")
                (comment-depth . "Nesting depth, starting at zero for top-level comments.")
                (comment-collapsed-p . "Whether the reader has folded this comment and its replies.")
                (comment-op-p . "Whether the comment author submitted the story.")
                (comment-deleted-p . "Whether the comment was deleted.")
                (comment-children-loaded-p . "Whether the reader has loaded this comment's replies.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

;; Each network keeps its own presentation type. Lobsters short IDs live
;; in two separate namespaces, even if a story and a reply share an ID.
(defclass lobster-story (hn-story)
  ((tags :initarg :tags :initform nil :reader story-tags)))
(defclass lobster-comment (hn-comment) ())

(defun lobster-id-p (id prefix)
  (and (stringp id) (<= 3 (length id) 18) (f::prefix prefix id)
       (every #'f::ascii-word-p (subseq id 2))))

(defun lobster-item-p (id)
  (or (lobster-id-p id "s/") (lobster-id-p id "c/")))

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

(defclass federated-item ()
  ((origin :initarg :origin :reader federated-origin)))

(defclass lemmy-item (federated-item) ())
(defun lemmy-origin (item) (federated-origin item))

(defclass mastodon-item (federated-item)
  ((warning :initarg :warning :initform nil :reader content-warning)
   (media :initarg :media :initform #() :reader status-media)))

(defclass mastodon-story (hn-story mastodon-item)
  ((boost :initarg :boost :initform nil :reader boosted-by)
   (parent :initarg :parent :initform nil :reader status-parent)
   (ancestors :initform nil :accessor earlier-posts)))

(defclass mastodon-comment (hn-comment mastodon-item)
  ((revealed :initform nil :accessor reply-revealed-p)))

(defun reply-warning (c)
  (when (typep c 'mastodon-comment) (content-warning c)))

(defun reply-preview (c)
  (if (reply-warning c) (f::cat "CW: " (reply-warning c)) (comment-text c)))

(defun reply-display-text (c)
  (if (and (reply-warning c) (not (reply-revealed-p c)))
      (reply-preview c) (comment-text c)))

(defclass lemmy-story (hn-story lemmy-item)
  ((community :initarg :community :reader lemmy-community)
   (sensitive :initarg :sensitive :initform nil :reader lemmy-sensitive-p)))

(defclass lemmy-comment (hn-comment lemmy-item) ())

(defun instance-p (host)
  (and (stringp host) (f::clean-host-p host) (equal host (string-downcase host))
       (public-article-host-p host)))

(defun lemmy-id-p (id kind)
  (when (and (stringp id) (<= (length id) 300) (f::prefix "lemmy/" id))
    (let* ((parts (f::split id #\/)) (n (fourth parts)))
      (and (= 4 (length parts)) (instance-p (second parts)) (equal kind (third parts))
           (<= 1 (length n) 10) (not (char= (char n 0) #\0)) (every #'digit-char-p n)))))

(defun status-number-p (id)
  (and (stringp id) (<= 1 (length id) 24) (char/= (char id 0) #\0)
       (every (lambda (c) (char<= #\0 c #\9)) id)))

(defun mastodon-id-p (id)
  (when (and (stringp id) (<= (length id) 300) (f::prefix "mastodon/" id))
    (let ((parts (f::split id #\/)))
      (and (= 3 (length parts)) (instance-p (second parts)) (status-number-p (third parts))))))

(defun item-server (id) (second (f::split id #\/)))
(defun local-number (id) (subseq id (1+ (position #\/ id :from-end t))))

(defun local-post-url (s)
  (f::cat "https://" (item-server (story-id s)) "/post/" (local-number (story-id s))))

(defun sensitive-p (s)
  (typecase s (mastodon-story (content-warning s)) (lemmy-story (lemmy-sensitive-p s))))

(defun community-name-p (s)
  (and (stringp s) (<= 1 (length s) 64)
       (every (lambda (c) (or (f::ascii-word-p c) (char= c #\_))) s)))

(defun community-address-p (s)
  (and (stringp s) (<= (length s) 318)
       (let ((parts (f::split s #\@)))
         (and (= (length parts) 2) (community-name-p (first parts)) (instance-p (second parts))))))

(defun permalink (item)
  (let ((id (etypecase item (hn-story (story-id item)) (hn-comment (comment-id item)))))
    (cond ((typep item 'federated-item) (federated-origin item))
          ((lobster-item-p id) (f::cat "https://lobste.rs/" id))
          (t (hn-story-hn-url id)))))

(defclass hn-user ()
  ((id :initarg :id :initform "" :accessor user-id)
   (karma :initarg :karma :initform 0 :accessor user-karma)
   (created :initarg :created :initform 0 :accessor user-created)
   (about :initarg :about :initform "" :accessor user-about))
  (:documentation "A Hacker News user profile presentation."))

(defun make-hn-user (&rest initargs)
  "Construct an HN-USER from INITARGS."
  (apply #'make-instance 'hn-user initargs))

(dolist (pair '((user-id . "Hacker News username identifying the account.")
                (user-karma . "Karma points reported for the account.")
                (user-created . "Account creation time in Unix seconds.")
                (user-about . "Profile text supplied by the user.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

;;; ---------------------------------------------------------------------------
;;; 3. Presentations, Object Inspector & Agentic Serialization
;;; ---------------------------------------------------------------------------

(define-presentation-type hn-story (presentation-object)
  "A Hacker News story with score, domain, author, and discussion thread.")

(define-presentation-type hn-comment (presentation-object)
  "A Hacker News comment in a nested thread.")

(define-presentation-type mastodon-story (presentation-object)
  "A public Mastodon post, with the original author and optional boost attribution.")

(define-presentation-type mastodon-comment (presentation-object)
  "A public reply in a Mastodon conversation.")

(define-presentation-type lemmy-story (presentation-object)
  "A Lemmy post with a browsing server, community and original federated link.")

(define-presentation-type lemmy-comment (presentation-object)
  "A Lemmy comment belonging to one server's copy of a post.")

(define-presentation-type lobster-story (presentation-object)
  "A Lobsters submission with its original tags, score and discussion.")

(define-presentation-type lobster-comment (presentation-object)
  "A reply in a Lobsters discussion.")

(define-presentation-type hn-user (presentation-object)
  "A Hacker News user profile.")

(defmethod present-object ((s hn-story))
  (values (type-of s)
          (format nil "[~D] ~A (~A)" (story-score s) (story-title s) (story-domain s))))

(defmethod present-object ((c hn-comment))
  (let* ((txt (reply-preview c))
         (nl (position #\Newline txt))
         (head (subseq txt 0 (min (or nl (length txt)) 72))))
    (values (typecase c (mastodon-comment 'mastodon-comment) (lemmy-comment 'lemmy-comment) (lobster-comment 'lobster-comment) (t 'hn-comment))
            (format nil "~A~:[~; [OP]~]: ~A" (comment-by c) (comment-op-p c) head))))

(defmethod present-object ((u hn-user))
  (values 'hn-user
          (format nil "~A (~D karma)" (user-id u) (user-karma u))))

(defmethod inspect-object ((s hn-story) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (remove nil
      (list (format nil "ID          ~A" (story-id s))
            (format nil "Title       ~A" (story-title s))
            (format nil "URL         ~A" (or (story-url s) (permalink s)))
            (format nil "Thread      ~A" (permalink s))
            (when (typep s 'lemmy-story) (format nil "Community   !~A" (lemmy-community s)))
            (format nil "Domain      ~A" (story-domain s))
            (format nil "Author      ~A" (story-by s))
            (format nil "Score       ~D pts" (story-score s))
            (format nil "Comments    ~D~@[ (+~D new)~]"
                    (story-descendants s)
                    (when (plusp (story-new-comments-delta s)) (story-new-comments-delta s)))
            (format nil "Kind / Feed ~S / ~S" (story-kind s) (story-feed s))
            (format nil "Boost       ~A" (or (story-boost-tag s) "none"))
            (format nil "Status      ~A~:[~;, saved~]"
                    (if (story-read-p s) "read" "unread") (story-saved-p s))
            (when (and (not (sensitive-p s)) (plusp (length (story-text s))))
              (format nil "Text        ~A" (subseq (story-text s) 0 (min 200 (length (story-text s))))))))))

(defmethod inspect-object ((c hn-comment) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Comment ID  ~A" (comment-id c))
          (format nil "Parent ID   ~A" (comment-parent-id c))
          (format nil "Story ID    ~A" (comment-story-id c))
          (format nil "Author      ~A~:[~; [OP]~]" (comment-by c) (comment-op-p c))
          (format nil "Depth       ~D" (comment-depth c))
          (format nil "Age         ~A" (hn-format-age (comment-time c)))
          (format nil "Collapsed   ~A" (if (comment-collapsed-p c) "yes" "no"))
          (format nil "Text        ~A" (subseq (reply-preview c) 0 (min 300 (length (reply-preview c))))))))

(defmethod inspect-object ((u hn-user) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "User        ~A" (user-id u))
          (format nil "Karma       ~D" (user-karma u))
          (format nil "Created     ~A" (hn-format-age (user-created u)))
          (format nil "About       ~A" (if (plusp (length (user-about u))) (user-about u) "(none)")))))

(defmethod agent:serialize-for-agent ((s hn-story) &key (detail-level :standard))
  (let* ((brief (eq detail-level :brief))
         (body (when (and (not (sensitive-p s)) (not brief) (plusp (length (story-text s))))
                 (story-text s))))
    (agent:make-context-packet (typecase s (mastodon-story :mastodon-story) (lemmy-story :lemmy-story) (lobster-story :lobster-story) (t :hn-story)) (story-title s)
      :fields (agent:context-fields
               "ID" (story-id s)
               "URL" (or (story-url s) (permalink s))
               "Thread" (permalink s)
               "Community" (when (typep s 'lemmy-story) (lemmy-community s))
               "Boosted by" (when (typep s 'mastodon-story) (boosted-by s))
               "Domain" (story-domain s)
               "Author" (story-by s)
               "Score" (story-score s)
               "Comments" (story-descendants s)
               "New Comments" (when (plusp (story-new-comments-delta s))
                                (story-new-comments-delta s))
               "Boost" (story-boost-tag s)
               "Saved" (when (story-saved-p s) "yes"))
      :body body
      :language "markdown")))

(defmethod agent:serialize-for-agent ((c hn-comment) &key (detail-level :standard))
  (let* ((limit (ecase detail-level (:brief 320) (:standard 1800) (:full 6000)))
         (txt (reply-preview c))
         (clipped (if (> (length txt) limit) (subseq txt 0 limit) txt)))
    (agent:make-context-packet (typecase c (mastodon-comment :mastodon-comment) (lemmy-comment :lemmy-comment) (lobster-comment :lobster-comment) (t :hn-comment))
      (format nil "~A comment by ~A~:[~; [OP]~]" (typecase c (mastodon-comment "Mastodon") (lemmy-comment "Lemmy") (lobster-comment "Lobsters") (t "HN")) (comment-by c) (comment-op-p c))
      :fields (agent:context-fields
               "Comment ID" (comment-id c)
               "Story ID" (comment-story-id c)
               "Parent ID" (comment-parent-id c)
               "Author" (comment-by c)
               "Depth" (comment-depth c)
               "Link" (permalink c))
      :body clipped
      :language "markdown"
      :truncated-p (> (length txt) limit))))

(defmethod agent:serialize-for-agent ((u hn-user) &key (detail-level :standard))
  (agent:make-context-packet :hn-user (user-id u)
    :fields (agent:context-fields
             "Username" (user-id u)
             "Karma" (user-karma u)
             "Profile" (format nil "https://news.ycombinator.com/user?id=~A" (user-id u)))
    :body (unless (eq detail-level :brief)
            (when (plusp (length (user-about u))) (user-about u)))))

;;; ---------------------------------------------------------------------------
;;; 4. Backend Protocol
;;; ---------------------------------------------------------------------------

(define-protocol hn-backend-protocol
  "Fetch Hacker News feeds, items, comment trees, searches, and user profiles."
  (:generic hn-fetch-feed (backend feed &key limit)
   "Return a list of HN-STORY instances for FEED (:top :best :new :ask :show :saved).")
  (:generic hn-fetch-item (backend id)
   "Fetch one HN-STORY or HN-COMMENT by numeric ID.")
  (:generic hn-fetch-comments (backend story &key max-depth max-count)
   "Return a flat pre-order list of HN-COMMENT instances for STORY.")
  (:generic hn-search (backend query &key limit)
   "Search Hacker News stories matching QUERY and return a list of HN-STORY instances.")
  (:generic hn-fetch-user (backend username)
   "Fetch an HN-USER profile for USERNAME."))

;;; ---------------------------------------------------------------------------
;;; 5. Live Lisp Filter & Boost Predicates (REPL-editable!)
;;; ---------------------------------------------------------------------------

(defvar *hn-mute-domains* nil
  "List of case-insensitive domain substrings to hide from Hacker News feeds.
Editable live from the Generix Super-Workbench REPL.")

(defun %story-contains-any-p (story needles)
  (let ((title (string-downcase (or (story-title story) "")))
        (domain (string-downcase (or (story-domain story) ""))))
    (some (lambda (needle)
            (let ((n (string-downcase needle)))
              (or (search n title) (search n domain))))
          needles)))

(defun hn-lisp-story-p (story)
  (%story-contains-any-p story
    '("common lisp" "sbcl" "lisp" "scheme" "racket" "clojure" "emacs" "genera" "symbolics" "nyxt" "clim")))

(defun hn-systems-story-p (story)
  (%story-contains-any-p story
    '("linux" "kernel" "wayland" "wlroots" "compiler" "risc-v" "game boy" "gbc" "z80" "sm83"
      "btrfs" "filesystem" "posix" "c11" "fpga" "emulator" "allocator" "operating system")))

(defun hn-show-story-p (story)
  (or (eq (story-kind story) :show)
      (uiop:string-prefix-p "Show HN:" (or (story-title story) ""))))

(defvar *hn-boost-predicates*
  (list (cons "LISP" #'hn-lisp-story-p)
        (cons "SYS"  #'hn-systems-story-p)
        (cons "SHOW" #'hn-show-story-p))
  "Alist of (TAG . PREDICATE) evaluated live on each HN-STORY.
Matching stories receive a crisp highlight badge and can be filtered with Boosted Only.
Add, remove, or redefine entries live from the Workbench REPL.")

(defun hn-story-muted-p (story)
  "True when STORY matches any domain substring in *HN-MUTE-DOMAINS*."
  (when *hn-mute-domains*
    (let ((domain (string-downcase (or (story-domain story) "")))
          (url (string-downcase (or (story-url story) ""))))
      (some (lambda (pat)
              (and (stringp pat) (plusp (length pat))
                   (let ((p (string-downcase pat)))
                     (or (search p domain) (search p url)))))
            *hn-mute-domains*))))

(defun hn-story-boost-tag (story)
  "Evaluate *HN-BOOST-PREDICATES* against STORY and return the first matching tag string or NIL."
  (loop for entry in *hn-boost-predicates*
        when (consp entry)
          do (let* ((tag (car entry))
                    (pred (cdr entry))
                    (hit (ignore-errors (and (or (functionp pred) (symbolp pred))
                                             (funcall pred story)))))
               (when hit
                 (return (if (stringp tag) tag (princ-to-string tag)))))))

(defun hn-apply-filters (stories &key boosted-only-p)
  "Filter STORIES using *HN-MUTE-DOMAINS* and annotate each story with *HN-BOOST-PREDICATES*.
When BOOSTED-ONLY-P is true, retain only boosted stories."
  (loop for s in stories
        unless (hn-story-muted-p s)
          do (let ((tag (hn-story-boost-tag s)))
               (setf (story-boost-tag s) tag
                     (story-boosted-p s) (not (null tag))))
          and when (or (not boosted-only-p) (story-boosted-p s))
                collect s))

;; Operations have no references to the window. In particular, filling in
;; self-text on an Algolia response must not mutate a retained story.
(defstruct operation backend kind subject)
(defstruct listing stories)
(defstruct discussion story comments)
(defclass adapter (f::backend) ())
(defstruct view backend (feed :top) (query "") boosted posts highlighted
           story comments selected loaded excerpt (mode :discussion) (focus :list)
           list-restricted restricted (positions nil) list-token detail-token)
;; A live update loads over the running Folio, and a loaded structure cannot
;; gain or lose slots. Keep these layouts. POSITIONS is a plist, so it also holds
;; what came later: MORE continues the listing, MESSAGE and PROBLEM explain a
;; failed list or discussion.
(macrolet ((entry (name key)
             `(progn (defun ,name (v) (getf (view-positions v) ,key))
                     (defun (setf ,name) (value v) (setf (getf (view-positions v) ,key) value)))))
  (entry view-more :more)
  (entry view-message :message)
  (entry view-problem :problem))
