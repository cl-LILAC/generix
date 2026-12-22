;;;; Hacker News HTML, JSON transport and offline fixtures for Folio.
(in-package #:generix.folio-hn)

;;; ---------------------------------------------------------------------------
;;; 1. Pure-Lisp URL Encoding & HN HTML Decoder
;;; ---------------------------------------------------------------------------

(defun hn-url-encode (text)
  "Percent-encode UTF-8 TEXT for URL query parameters and path segments."
  (let ((bytes (sb-ext:string-to-octets (or text "") :external-format :utf-8)))
    (with-output-to-string (out)
      (loop for b across bytes do
        (if (or (<= #x30 b #x39) (<= #x41 b #x5a) (<= #x61 b #x7a)
                (member b '(#x2d #x2e #x5f #x7e)))
            (write-char (code-char b) out)
            (format out "%~2,'0X" b))))))

(defun %decode-html-entity (str start end)
  "Decode one HTML entity between & at START and ; at END, or return NIL."
  (let ((name (subseq str (1+ start) end)))
    (cond
      ((zerop (length name)) nil)
      ((char= (char name 0) #\#)
       (let* ((hex-p (and (> (length name) 1)
                          (member (char name 1) '(#\x #\X))))
              (num-str (subseq name (if hex-p 2 1)))
              (code (and (plusp (length num-str))
                         (ignore-errors (parse-integer num-str :radix (if hex-p 16 10))))))
         (when (and code (<= 1 code #x10ffff) (not (<= #xd800 code #xdfff)))
           (string (code-char code)))))
      ((string= name "amp") "&")
      ((string= name "lt") "<")
      ((string= name "gt") ">")
      ((string= name "quot") "\"")
      ((string= name "apos") "'")
      ((string= name "nbsp") " ")
      ((string= name "mdash") "—")
      ((string= name "ndash") "–")
      ((string= name "hellip") "…")
      ((string= name "lsquo") "‘")
      ((string= name "rsquo") "’")
      ((string= name "ldquo") "“")
      ((string= name "rdquo") "”")
      (t nil))))

(defun %decode-html-entities (text)
  "Decode named and numeric HTML entities in TEXT."
  (if (or (null text) (not (find #\& text)))
      (or text "")
      (let ((len (length text)))
        (with-output-to-string (out)
          (loop with i = 0
                while (< i len)
                do (let ((c (char text i)))
                     (if (char= c #\&)
                         (let* ((limit (min len (+ i 12)))
                                (semi (position #\; text :start (1+ i) :end limit))
                                (decoded (and semi (%decode-html-entity text i semi))))
                           (if decoded
                               (progn (write-string decoded out)
                                      (setf i (1+ semi)))
                               (progn (write-char c out) (incf i))))
                         (progn (write-char c out) (incf i)))))))))

(defun %extract-tag-href (tag-body)
  "Extract the decoded href attribute from an <a ...> tag body, or NIL."
  (let* ((lower (string-downcase tag-body))
         (pos (search "href=" lower)))
    (when pos
      (let ((start (+ pos 5))
            (len (length tag-body)))
        (when (< start len)
          (let ((quote-ch (char tag-body start)))
            (cond
              ((or (char= quote-ch #\") (char= quote-ch #\'))
               (let ((end (position quote-ch tag-body :start (1+ start))))
                 (when end
                   (%decode-html-entities (subseq tag-body (1+ start) end)))))
              (t
               (let ((end (or (position-if (lambda (c) (member c '(#\Space #\Tab #\>)))
                                           tag-body :start start)
                              len)))
                 (%decode-html-entities (subseq tag-body start end)))))))))))

(defun %tag-name-from-body (tag-body)
  "Return (VALUES LOWERCASE-NAME CLOSING-P) for the contents inside <...>."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) tag-body))
         (closing (and (plusp (length trimmed)) (char= (char trimmed 0) #\/)))
         (start (if closing 1 0))
         (end (or (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\/)))
                               trimmed :start start)
                  (length trimmed))))
    (values (string-downcase (subseq trimmed start end)) closing)))

(defun %format-pre-block (raw-code)
  "Normalize a <pre>/<code> block so every non-empty line is indented by at least 4 spaces."
  (let ((decoded (%decode-html-entities raw-code)))
    (with-output-to-string (out)
      (loop with len = (length decoded)
            with start = 0
            while (< start len)
            for nl = (position #\Newline decoded :start start)
            for end = (or nl len)
            for line = (string-right-trim '(#\Return) (subseq decoded start end))
            do (when (plusp (length line))
                 (if (and (>= (length line) 4) (string= "    " line :end2 4))
                     (write-string line out)
                     (progn (write-string "    " out)
                            (write-string line out))))
               (when nl (write-char #\Newline out))
               (setf start (if nl (1+ nl) len))))))

(defun hn-decode-html (html)
  "Convert Hacker News HTML markup and entities into clean, readable plain text.
Preserves paragraph breaks, <pre><code> blocks (4-space indented for tinting),
inline `code`, *italic* emphasis, and full decoded link URLs."
  (when (or (null html) (not (stringp html)) (zerop (length html)))
    (return-from hn-decode-html ""))
  (let* ((len (length html))
         (in-pre nil)
         (pre-buf nil)
         (in-link nil)
         (link-href nil)
         (link-buf nil)
         (raw-out
           (with-output-to-string (out)
             (labels ((emit-str (s)
                        (cond
                          (in-pre (write-string s pre-buf))
                          (in-link (write-string s link-buf))
                          (t (write-string s out))))
                      (emit-ch (c)
                        (cond
                          (in-pre (write-char c pre-buf))
                          (in-link (write-char c link-buf))
                          (t (write-char c out)))))
               (loop with i = 0
                     while (< i len)
                     do (let ((c (char html i)))
                          (cond
                            ((char= c #\<)
                             (let ((close (position #\> html :start (1+ i))))
                               (if (null close)
                                   (progn (emit-ch c) (incf i))
                                   (let ((body (subseq html (1+ i) close)))
                                     (multiple-value-bind (name closing) (%tag-name-from-body body)
                                       (cond
                                         ((string= name "pre")
                                          (if closing
                                              (when in-pre
                                                (setf in-pre nil)
                                                (let ((block-txt (get-output-stream-string pre-buf)))
                                                  (setf pre-buf nil)
                                                  (write-char #\Newline out)
                                                  (write-string (%format-pre-block block-txt) out)
                                                  (write-char #\Newline out)))
                                              (unless in-pre
                                                (setf in-pre t
                                                      pre-buf (make-string-output-stream)))))
                                         ((string= name "code")
                                          (unless in-pre
                                            (emit-ch #\`)))
                                         ((or (string= name "i") (string= name "em"))
                                          (unless in-pre
                                            (emit-ch #\*)))
                                         ((string= name "p")
                                          (unless in-pre
                                            (unless closing
                                              (terpri out)
                                              (terpri out))))
                                         ((string= name "br")
                                          (emit-ch #\Newline))
                                         ((string= name "a")
                                          (if closing
                                              (when in-link
                                                (let* ((label (string-trim '(#\Space #\Tab)
                                                                           (%decode-html-entities
                                                                            (get-output-stream-string link-buf))))
                                                       (href (or link-href "")))
                                                  (setf in-link nil link-href nil link-buf nil)
                                                  (cond
                                                    ((zerop (length href))
                                                     (write-string label out))
                                                    ((or (zerop (length label))
                                                         (string= label href)
                                                         (uiop:string-suffix-p label "...")
                                                         (uiop:string-suffix-p label "…")
                                                         (uiop:string-prefix-p "http://" label)
                                                         (uiop:string-prefix-p "https://" label))
                                                     (write-string href out))
                                                    (t
                                                     (format out "~A (~A)" label href)))))
                                              (unless in-pre
                                                (setf in-link t
                                                      link-href (%extract-tag-href body)
                                                      link-buf (make-string-output-stream)))))
                                         (t nil)))
                                     (setf i (1+ close))))))
                            ((and (char= c #\&) (not in-pre))
                             (let* ((limit (min len (+ i 12)))
                                    (semi (position #\; html :start (1+ i) :end limit))
                                    (decoded (and semi (%decode-html-entity html i semi))))
                               (if decoded
                                   (progn (emit-str decoded) (setf i (1+ semi)))
                                   (progn (emit-ch c) (incf i)))))
                            (t
                             (emit-ch c)
                             (incf i)))))
               ;; Flush unclosed blocks gracefully
               (when (and in-pre pre-buf)
                 (write-string (%format-pre-block (get-output-stream-string pre-buf)) out))
               (when (and in-link link-buf)
                 (write-string (%decode-html-entities (get-output-stream-string link-buf)) out))))))
    ;; Collapse 3+ consecutive newlines into double-newline paragraph breaks and trim ends.
    (let ((cleaned
            (with-output-to-string (out)
              (loop with nl-run = 0
                    for ch across raw-out do
                      (cond
                        ((char= ch #\Return) nil)
                        ((char= ch #\Newline)
                         (incf nl-run)
                         (when (<= nl-run 2) (write-char ch out)))
                        (t
                         (setf nl-run 0)
                         (write-char ch out)))))))
      (string-trim '(#\Newline #\Return #\Space #\Tab) cleaned))))

;;; ---------------------------------------------------------------------------
;;; 2. Firebase + Algolia HTTPS JSON Backend
;;; ---------------------------------------------------------------------------

(defclass firebase-hn-backend ()
  ((json-reader :initarg :json-reader :initform nil :reader backend-json-reader
                :documentation "Optional function of URL returning parsed JSON in place of Folio transport.")
   (firebase-base :initarg :firebase-base
                  :initform "https://hacker-news.firebaseio.com/v0"
                  :reader backend-firebase-base)
   (algolia-base :initarg :algolia-base
                 :initform "https://hn.algolia.com/api/v1"
                 :reader backend-algolia-base))
  (:documentation "Live Hacker News backend using Algolia HN API + Firebase v0 fallback through Folio."))

(defun permitted-api-p (url)
  (multiple-value-bind (scheme host port) (f::endpoint url)
    (and (equal scheme "https") (= port 443)
         (member host '("hn.algolia.com" "hacker-news.firebaseio.com") :test #'equal))))

(defun make-json-reader (req result &key (allowed #'permitted-api-p) (http (make-instance 'f::feed)))
  ;; Every request in one operation shares its cancellation flag and budgets.
  (let ((left 36) (bytes (* 8 1024 1024)))
    (lambda (url)
      (loop repeat 4 do
        (when (or (minusp (decf left)) (car (f::request-cancelled req)) (not (funcall allowed url)))
          (throw 'stop-fetch "Cancelled or blocked network request."))
        (let* ((part (f::make-request :url url :cancelled (f::request-cancelled req)))
               (answer (handler-case (f:sw-fetch http part)
                         (f::rate-limited () (throw 'stop-fetch "Rate limited. Try again later.")))))
          (case (f::result-status answer)
            (:redirect (setf url (f::link-target http url (f::result-meta answer))))
            (:ok (let ((body (f::result-data answer)))
                   (when (minusp (decf bytes (length body))) (throw 'stop-fetch "Oversized JSON response."))
                   (when (f::result-no-store answer) (setf (f::result-no-store result) t))
                   (return (generix.json:parse-json (f::decode body) :reject-duplicates t))))
            (t (error "Unexpected JSON response."))))
        finally (error "Too many redirects.")))))

(defun %hn-http-get-json (backend url)
  ;; Direct protocol calls use the same checked transport as the reader.
  (if (backend-json-reader backend)
      (funcall (backend-json-reader backend) url)
      (let ((reason (catch 'stop-fetch
                      (return-from %hn-http-get-json
                        (funcall (make-json-reader (f::make-request) (f::make-result)) url)))))
        (error "~A" reason))))

(defun %parse-int-id (val)
  (cond
    ((integerp val) val)
    ((stringp val) (or (ignore-errors (parse-integer val)) 0))
    (t 0)))

(defun %infer-story-kind (title type-str tags)
  (let ((t-str (or title "")))
    (cond
      ((and (stringp type-str) (string-equal type-str "job")) :job)
      ((or (and (vectorp tags) (find "ask_hn" tags :test #'equal))
           (uiop:string-prefix-p "Ask HN:" t-str))
       :ask)
      ((or (and (vectorp tags) (find "show_hn" tags :test #'equal))
           (uiop:string-prefix-p "Show HN:" t-str))
       :show)
      (t :story))))

(defun %algolia-hit-to-story (hit feed)
  (let* ((id (%parse-int-id (or (json:json-field hit "objectID")
                                (json:json-field hit "story_id"))))
         (title (or (json:json-field hit "title") (json:json-field hit "story_title") ""))
         (url (let ((u (or (json:json-field hit "url") (json:json-field hit "story_url"))))
                (and (stringp u) (plusp (length u)) u)))
         (by (or (json:json-field hit "author") ""))
         (score (or (json:json-field hit "points") 0))
         (time (or (json:json-field hit "created_at_i") 0))
         (desc (or (json:json-field hit "num_comments") 0))
         (raw-text (or (json:json-field hit "story_text") ""))
         (tags (json:json-field hit "_tags"))
         (kind (%infer-story-kind title nil tags)))
    (make-hn-story
     :id id :title title :url url :by by
     :score (if (integerp score) score 0)
     :time (if (integerp time) time 0)
     :descendants (if (integerp desc) desc 0)
     :text (hn-decode-html raw-text)
     :kind kind :feed feed)))

(defun %firebase-record-to-item (rec &key (feed :top) story-id (depth 0) story-author)
  (when (hash-table-p rec)
    (let ((type (json:json-field rec "type"))
          (id (%parse-int-id (json:json-field rec "id")))
          (kids-vec (json:json-field rec "kids")))
      (let ((kids (when (vectorp kids-vec) (coerce kids-vec 'list))))
        (if (equal type "comment")
            (let ((by (or (json:json-field rec "by") "[deleted]"))
                  (deleted (or (eq t (json:json-field rec "deleted"))
                               (eq t (json:json-field rec "dead")))))
              (make-hn-comment
               :id id
               :parent-id (%parse-int-id (json:json-field rec "parent"))
               :story-id story-id
               :by by
               :time (or (json:json-field rec "time") 0)
               :text (if deleted "[deleted]" (hn-decode-html (json:json-field rec "text")))
               :kids kids
               :depth depth
               :op-p (and story-author (string-equal by story-author))
               :deleted-p deleted
               :children-loaded-p t))
            (let ((title (or (json:json-field rec "title") ""))
                  (url (json:json-field rec "url")))
              (make-hn-story
               :id id :title title
               :url (and (stringp url) (plusp (length url)) url)
               :by (or (json:json-field rec "by") "")
               :score (or (json:json-field rec "score") 0)
               :time (or (json:json-field rec "time") 0)
               :descendants (or (json:json-field rec "descendants") 0)
               :text (hn-decode-html (json:json-field rec "text"))
               :kids kids
               :kind (%infer-story-kind title type nil)
               :feed feed)))))))

(defun %algolia-feed-url (backend feed limit)
  (let ((base (backend-algolia-base backend)))
    (case feed
      (:top (format nil "~A/search?tags=front_page&hitsPerPage=~D" base limit))
      (:new (format nil "~A/search_by_date?tags=story&hitsPerPage=~D" base limit))
      (:ask (format nil "~A/search?tags=ask_hn&hitsPerPage=~D" base limit))
      (:show (format nil "~A/search?tags=show_hn&hitsPerPage=~D" base limit))
      (:best (format nil "~A/search?tags=story&numericFilters=points%3E150&hitsPerPage=~D" base limit))
      (otherwise nil))))

(defun %firebase-feed-name (feed)
  (case feed
    (:top "topstories")
    (:best "beststories")
    (:new "newstories")
    (:ask "askstories")
    (:show "showstories")
    (:jobs "jobstories")
    (otherwise "topstories")))

(defun %firebase-fetch-feed (backend feed limit)
  (let* ((url (format nil "~A/~A.json" (backend-firebase-base backend) (%firebase-feed-name feed)))
         (ids (%hn-http-get-json backend url)))
    (when (vectorp ids)
      (loop for i from 0 below (min limit (length ids))
            for id = (aref ids i)
            for item = (ignore-errors (hn-fetch-item backend id))
            when (and (typep item 'hn-story) (eql id (story-id item)))
              do (setf (story-feed item) feed)
              and collect item))))

(defmethod hn-fetch-feed ((backend firebase-hn-backend) feed &key (limit 30))
  (when (eq feed :saved)
    (return-from hn-fetch-feed nil))
  (let ((algolia-url (%algolia-feed-url backend feed limit)))
    (or (when algolia-url
          (ignore-errors
            (let* ((data (%hn-http-get-json backend algolia-url))
                   (hits (and (hash-table-p data) (json:json-field data "hits"))))
              (when (and (vectorp hits) (plusp (length hits)))
                (loop for hit across hits
                      when (hash-table-p hit)
                        collect (%algolia-hit-to-story hit feed))))))
        (%firebase-fetch-feed backend feed limit))))

(defmethod hn-fetch-item ((backend firebase-hn-backend) id)
  (let* ((url (format nil "~A/item/~A.json" (backend-firebase-base backend) id))
         (rec (%hn-http-get-json backend url)))
    (%firebase-record-to-item rec)))

(defun %flatten-algolia-children (children story-id story-author parent-id depth max-depth max-count acc)
  (when (and (vectorp children) (<= depth max-depth) (< (length acc) max-count))
    (loop for child across children
          while (< (length acc) max-count)
          when (hash-table-p child)
            do (let* ((cid (%parse-int-id (json:json-field child "id")))
                      (by (or (json:json-field child "author") "[deleted]"))
                      (raw-text (json:json-field child "text"))
                      (deleted (or (null raw-text) (and (stringp raw-text) (zerop (length raw-text)))))
                      (sub (json:json-field child "children"))
                      (kid-ids (when (vectorp sub)
                                 (loop for c across sub
                                       when (hash-table-p c)
                                         collect (%parse-int-id (json:json-field c "id")))))
                      (comment (make-hn-comment
                                :id cid
                                :parent-id parent-id
                                :story-id story-id
                                :by by
                                :time (or (json:json-field child "created_at_i") 0)
                                :text (if deleted "[deleted]" (hn-decode-html raw-text))
                                :kids kid-ids
                                :depth depth
                                :op-p (and story-author (string-equal by story-author))
                                :deleted-p deleted
                                :children-loaded-p t)))
                 ;; Algolia nests replies and may also include explicit IDs.
                 ;; Never silently attach a conflicting reply to this thread.
                 (dolist (field (list (cons "parent_id" parent-id) (cons "story_id" story-id)))
                   (let ((value (json:json-field child (car field))))
                     (when (and value (not (eql (%parse-int-id value) (cdr field))))
                       (error "Mismatched reply ancestry."))))
                 (unless (and deleted (null kid-ids))
                   (vector-push-extend comment acc)
                   (%flatten-algolia-children sub story-id story-author cid
                                              (1+ depth) max-depth max-count acc))))))

(defun %firebase-fetch-comments-rec (backend kid-ids story-id story-author depth max-depth max-count acc)
  "Collect usable replies in ACC and return the first fetch failure, if any."
  (let ((failure nil))
    (when (and kid-ids (<= depth max-depth))
      (dolist (kid kid-ids)
        (when (>= (length acc) max-count) (return))
        (let* ((url (format nil "~A/item/~A.json" (backend-firebase-base backend) kid))
               (rec (handler-case (%hn-http-get-json backend url)
                      (error (e) (unless failure (setf failure e)) nil)))
               (item (%firebase-record-to-item rec :story-id story-id :depth depth
                                                   :story-author story-author)))
          ;; Deleted leaves and JSON null have no visible row. A failed
          ;; request also has no row, but cannot prove the thread is empty.
          (when (and (typep item 'hn-comment) (eql kid (comment-id item))
                     (not (and (comment-deleted-p item) (null (comment-kids item)))))
            (vector-push-extend item acc)
            (let ((nested (%firebase-fetch-comments-rec backend (comment-kids item) story-id story-author
                                                        (1+ depth) max-depth max-count acc)))
              (unless failure (setf failure nested)))))))
    failure))

(defmethod hn-fetch-comments ((backend firebase-hn-backend) story &key (max-depth 8) (max-count 120))
  (let* ((sid (if (typep story 'hn-story) (story-id story) story))
         (author (when (typep story 'hn-story) (story-by story)))
         (acc (make-array 32 :adjustable t :fill-pointer 0)))
    ;; Fast path: Algolia returns the entire nested comment tree in ONE HTTPS request.
    (let ((algolia-ok
            (ignore-errors
              (let* ((url (format nil "~A/items/~A" (backend-algolia-base backend) sid))
                     (data (%hn-http-get-json backend url))
                     (children (and (hash-table-p data) (json:json-field data "children"))))
                (when (and (typep children 'simple-vector)
                           (eql sid (%parse-int-id (json:json-field data "id"))))
                  (%flatten-algolia-children children sid author sid 0 max-depth max-count acc)
                  (when (and (typep story 'hn-story)
                             (zerop (length (story-text story)))
                             (stringp (json:json-field data "text")))
                    (setf (story-text story) (hn-decode-html (json:json-field data "text"))))
                  t)))))
      (unless algolia-ok
        ;; Never mix a partially decoded Algolia response with Firebase.
        (setf (fill-pointer acc) 0)
        (let ((kids (when (typep story 'hn-story) (story-kids story))))
          (unless kids
            (let ((fresh (hn-fetch-item backend sid)))
              (unless (and (typep fresh 'hn-story) (eql sid (story-id fresh)))
                (error "No discussion found for story ~A" sid))
              (setf kids (story-kids fresh))))
          (let ((failure (%firebase-fetch-comments-rec backend kids sid author 0 max-depth max-count acc)))
            (when (and failure (zerop (length acc))) (error failure)))))
      (coerce acc 'list))))

(defmethod hn-search ((backend firebase-hn-backend) query &key (limit 30))
  (let* ((q (string-trim '(#\Space #\Tab #\Newline) (or query "")))
         (url (format nil "~A/search?query=~A&tags=story&hitsPerPage=~D"
                      (backend-algolia-base backend) (hn-url-encode q) limit))
         (data (%hn-http-get-json backend url))
         (hits (and (hash-table-p data) (json:json-field data "hits"))))
    (when (vectorp hits)
      (loop for hit across hits
            when (hash-table-p hit)
              collect (%algolia-hit-to-story hit :top)))))

(defmethod hn-fetch-user ((backend firebase-hn-backend) username)
  (let* ((url (format nil "~A/user/~A.json"
                      (backend-firebase-base backend) (hn-url-encode username)))
         (rec (%hn-http-get-json backend url)))
    (when (hash-table-p rec)
      (make-hn-user
       :id (or (json:json-field rec "id") username)
       :karma (or (json:json-field rec "karma") 0)
       :created (or (json:json-field rec "created") 0)
       :about (hn-decode-html (json:json-field rec "about"))))))

;;; ---------------------------------------------------------------------------
;;; 3. Deterministic In-Memory Mock Backend (Offline & Headless Tests)
;;; ---------------------------------------------------------------------------

(defclass mock-hn-backend ()
  ((stories :initarg :stories :initform nil :accessor mock-stories)
   (comments :initarg :comments :initform (make-hash-table :test 'eql) :accessor mock-comments)
   (users :initarg :users :initform (make-hash-table :test 'equal) :accessor mock-users))
  (:documentation "Deterministic zero-network Hacker News backend for tests and offline demos."))

(defun %default-mock-dataset ()
  (let* ((now (hn-now-unix))
         (s1 (make-hn-story
              :id 42001001
              :title "Building a Zero-Allocation Wayland Compositor in SBCL Common Lisp"
              :url "https://sbcl.org/blog/generix-wayland-compositor"
              :by "lisper"
              :score 548
              :time (- now (* 2 3600))
              :descendants 184
              :kids '(42002001 42002005 42002008)
              :kind :story :feed :top))
         (s2 (make-hn-story
              :id 42001002
              :title "Linux 6.14 io_uring Zero-Copy Buffer Rings and Scheduler Latency"
              :url "https://lwn.net/Articles/991420/"
              :by "kernelhack"
              :score 412
              :time (- now (* 4 3600))
              :descendants 136
              :kids '(42002101 42002103)
              :kind :story :feed :top))
         (s3 (make-hn-story
              :id 42001003
              :title "Show HN: CHROMA – A Lisp Macro-Assembler & Live Debugger for Game Boy Color"
              :url "https://github.com/cl-lilac/chroma-gbc"
              :by "gbdev"
              :score 367
              :time (- now (* 3 3600))
              :descendants 92
              :text (hn-decode-html
                     "Hi HN! I built a Common Lisp SM83 macro-assembler targeting the Game Boy Color with live SameBoy memory inspection and hot-patching.<p>Source and example ROMs are MIT licensed. Happy to answer questions about MBC5 banking or scanline budgets!")
              :kids '(42002201 42002203)
              :kind :show :feed :show))
         (s4 (make-hn-story
              :id 42001004
              :title "Why Symbolics Genera Presentations Still Outpace Modern Desktop Toolkits"
              :url "https://bitsavers.org/notes/genera-presentations.html"
              :by "steelefan"
              :score 289
              :time (- now (* 6 3600))
              :descendants 118
              :kids '(42002301)
              :kind :story :feed :best))
         (s5 (make-hn-story
              :id 42001005
              :title "Ask HN: What tools make your Linux workstation feel genuinely fast?"
              :url nil
              :by "workstation_dev"
              :score 214
              :time (- now (* 5 3600))
              :descendants 247
              :text (hn-decode-html
                     "After years of Electron bloat I&#x27;m moving back to native apps with sub-10ms input latency.<p>What native editors, readers, and utilities have stuck with you in 2026?")
              :kids '(42002401 42002403)
              :kind :ask :feed :ask))
         (s6 (make-hn-story
              :id 42001006
              :title "Designing Crisp 5-Tone Bevel Ramps for High-DPI Motif Interfaces"
              :url "https://motif-craft.dev/bevel-ramps"
              :by "pixelwright"
              :score 176
              :time (- now (* 45 60))
              :descendants 43
              :kids '(42002501)
              :kind :story :feed :new))
         (s7 (make-hn-story
              :id 42001007
              :title "Clickbait Growth Hacks for SaaS Landing Pages"
              :url "https://growth.spam.example/funnel"
              :by "marketer99"
              :score 64
              :time (- now (* 90 60))
              :descendants 12
              :kind :story :feed :new))
         (stories (list s1 s2 s3 s4 s5 s6 s7))
         (cmap (make-hash-table :test 'eql))
         (umap (make-hash-table :test 'equal)))
    ;; Rich nested comment tree for s1 (with HTML entities, code blocks, OP reply, 3 top-level threads)
    (setf (gethash 42001001 cmap)
          (list
           (make-hn-comment
            :id 42002001 :parent-id 42001001 :story-id 42001001 :by "cl_veteran"
            :time (- now (* 100 60)) :depth 0 :kids '(42002002 42002004)
            :text (hn-decode-html
                   "The <code>0 B</code> steady-state allocation gate is the real secret here. Most GC&#x27;d UI toolkits accidentally cons closures or format strings on every frame.<p>Keeping paint paths purely over pre-cached vectors gives SBCL rock-solid 120 Hz pacing."))
           (make-hn-comment
            :id 42002002 :parent-id 42002001 :story-id 42001001 :by "lisper" :op-p t
            :time (- now (* 82 60)) :depth 1 :kids '(42002003)
            :text (hn-decode-html
                   (format nil "Exactly! We verify it in CI with a 4,096-frame idle loop:<pre><code>(let ((before (sb-ext:get-bytes-consed)))~%  (dotimes (i 4096) (session-step s :timeout-ms 0))~%  (assert (zerop (- (sb-ext:get-bytes-consed) before))))</code></pre><p>Catching regressions on the exact commit makes zero-cons UI easy to maintain.")))
           (make-hn-comment
            :id 42002003 :parent-id 42002002 :story-id 42001001 :by "systems_reader"
            :time (- now (* 65 60)) :depth 2 :kids nil
            :text (hn-decode-html
                   "Love that you put <i>allocations</i> right into the unit test harness. Check out <a href=\"https://sbcl.org/manual/#Memory-Allocation\">https://sbcl.org/manual/...</a> for SBCL arena hints too."))
           (make-hn-comment
            :id 42002004 :parent-id 42002001 :story-id 42001001 :by "wlroots_fan"
            :time (- now (* 50 60)) :depth 1 :kids nil
            :text (hn-decode-html
                   "How thin is the C11 HAL shim? Keeping wlroots behind a clean C ABI while doing all layout &amp; rendering in Lisp seems like the sweet spot."))
           (make-hn-comment
            :id 42002005 :parent-id 42001001 :story-id 42001001 :by "emacs_user"
            :time (- now (* 70 60)) :depth 0 :kids '(42002006)
            :text (hn-decode-html
                   "Live-editing boost predicates from the Workbench REPL while the reader window is open is pure Lisp Machine joy &mdash; zero restarts, instant feedback."))
           (make-hn-comment
            :id 42002006 :parent-id 42002005 :story-id 42001001 :by "lisper" :op-p t
            :time (- now (* 55 60)) :depth 1 :kids nil
            :text (hn-decode-html
                   "Try pushing a custom predicate onto <code>*hn-boost-predicates*</code> and pressing <code>r</code> &mdash; every matching story lights up immediately."))
           (make-hn-comment
            :id 42002008 :parent-id 42001001 :story-id 42001001 :by "motif_nostalgic"
            :time (- now (* 30 60)) :depth 0 :kids nil
            :text (hn-decode-html
                   "Those chiseled CDE bevels paired with dark syntax wells look razor sharp at 1400x800."))))
    (setf (gethash 42001002 cmap)
          (list
           (make-hn-comment
            :id 42002101 :parent-id 42001002 :story-id 42001002 :by "perf_eng"
            :time (- now (* 120 60)) :depth 0 :kids '(42002102)
            :text (hn-decode-html
                   "Registered buffer rings cut tail latency by nearly 40% on our NVMe proxy workload."))
           (make-hn-comment
            :id 42002102 :parent-id 42002101 :story-id 42001002 :by "kernelhack" :op-p t
            :time (- now (* 95 60)) :depth 1 :kids nil
            :text (hn-decode-html
                   "Glad to hear it! Multishot accept + provided buffers is a huge win."))
           (make-hn-comment
            :id 42002103 :parent-id 42001002 :story-id 42001002 :by "bsd_dev"
            :time (- now (* 40 60)) :depth 0 :kids nil
            :text (hn-decode-html
                   "Interesting comparison against kqueue batching &mdash; especially under high thread contention."))))
    (setf (gethash 42001003 cmap)
          (list
           (make-hn-comment
            :id 42002201 :parent-id 42001003 :story-id 42001003 :by "retro_coder"
            :time (- now (* 90 60)) :depth 0 :kids '(42002202)
            :text (hn-decode-html
                   "Writing Game Boy Color assembly with Lisp macros is a dream come true! Does it export RGBDS .sym files?"))
           (make-hn-comment
            :id 42002202 :parent-id 42002201 :story-id 42001003 :by "gbdev" :op-p t
            :time (- now (* 72 60)) :depth 1 :kids nil
            :text (hn-decode-html
                   "Yes! Full RGBDS .sym export plus live VRAM/OAM inspection over libsameboy."))
           (make-hn-comment
            :id 42002203 :parent-id 42001003 :story-id 42001003 :by "chip_music"
            :time (- now (* 35 60)) :depth 0 :kids nil
            :text (hn-decode-html
                   "The 4-channel APU SFX audition deck is super slick."))))
    (setf (gethash 42001004 cmap)
          (list
           (make-hn-comment
            :id 42002301 :parent-id 42001004 :story-id 42001004 :by "lisp_historian"
            :time (- now (* 180 60)) :depth 0 :kids nil
            :text (hn-decode-html
                   "Once you&#x27;ve used typed presentations where every printed object is inspectable &amp; spliceable, plain text terminals feel frozen in amber."))))
    (setf (gethash 42001005 cmap)
          (list
           (make-hn-comment
            :id 42002401 :parent-id 42001005 :story-id 42001005 :by "minimalist"
            :time (- now (* 160 60)) :depth 0 :kids '(42002402)
            :text (hn-decode-html
                   "Native Wayland compositor + Nyxt + local SilverBullet Markdown notes. Everything responds in under a frame."))
           (make-hn-comment
            :id 42002402 :parent-id 42002401 :story-id 42001005 :by "workstation_dev" :op-p t
            :time (- now (* 140 60)) :depth 1 :kids nil
            :text (hn-decode-html
                   "That setup sounds awesome &mdash; keeping notes as plain Markdown files is so durable."))
           (make-hn-comment
            :id 42002403 :parent-id 42001005 :story-id 42001005 :by "keyboard_first"
            :time (- now (* 80 60)) :depth 0 :kids nil
            :text (hn-decode-html
                   "Keyboard-driven readers with j/k navigation and instant tree folding save hours every week."))))
    (setf (gethash 42001006 cmap)
          (list
           (make-hn-comment
            :id 42002501 :parent-id 42001006 :story-id 42001006 :by "ui_tinkerer"
            :time (- now (* 20 60)) :depth 0 :kids nil
            :text (hn-decode-html
                   "Deriving hi/lo/sel bevels parametrically from a single base color makes theme switching effortless."))))
    ;; Mock users
    (setf (gethash "lisper" umap)
          (make-hn-user :id "lisper" :karma 14820 :created (- now (* 8 365 86400))
                        :about "Common Lisp systems hacker building Generix DE.")
          (gethash "kernelhack" umap)
          (make-hn-user :id "kernelhack" :karma 9410 :created (- now (* 6 365 86400))
                        :about "Linux I/O and scheduler performance engineer.")
          (gethash "gbdev" umap)
          (make-hn-user :id "gbdev" :karma 6230 :created (- now (* 5 365 86400))
                        :about "Retro hardware & Game Boy Color homebrew developer."))
    (values stories cmap umap)))

(defmethod initialize-instance :after ((b mock-hn-backend) &key)
  (unless (mock-stories b)
    (multiple-value-bind (stories cmap umap) (%default-mock-dataset)
      (setf (mock-stories b) stories
            (mock-comments b) cmap
            (mock-users b) umap))))

(defun %copy-story (s)
  (apply #'make-instance (type-of s)
   :id (story-id s) :title (story-title s) :url (story-url s) :domain (story-domain s)
   :preview (story-preview s)
   :by (story-by s) :score (story-score s) :time (story-time s)
   :descendants (story-descendants s) :text (story-text s)
   :kids (copy-list (story-kids s)) :kind (story-kind s) :feed (story-feed s)
   (typecase s
     (mastodon-story (list :origin (federated-origin s) :boost (boosted-by s)
                           :warning (content-warning s) :media (status-media s) :parent (status-parent s)))
     (lobster-story (list :tags (story-tags s)))
     (lemmy-story (list :origin (lemmy-origin s) :community (lemmy-community s)
                        :sensitive (lemmy-sensitive-p s))))))

(defun %copy-comment (c)
  (apply #'make-instance (type-of c)
   :id (comment-id c) :parent-id (comment-parent-id c) :story-id (comment-story-id c)
   :by (comment-by c) :time (comment-time c) :text (comment-text c)
   :kids (copy-list (comment-kids c)) :depth (comment-depth c)
   :collapsed-p (comment-collapsed-p c) :op-p (comment-op-p c)
   :deleted-p (comment-deleted-p c) :children-loaded-p (comment-children-loaded-p c)
   (typecase c
     (mastodon-comment (list :origin (federated-origin c) :warning (content-warning c) :media (status-media c)))
     (lemmy-comment (list :origin (lemmy-origin c))))))

(defmethod hn-fetch-feed ((b mock-hn-backend) feed &key (limit 30))
  (let* ((all (mock-stories b))
         (selected
           (case feed
             (:top all)
             (:best (sort (copy-list all) #'> :key #'story-score))
             (:new (sort (copy-list all) #'> :key #'story-time))
             (:ask (remove-if-not (lambda (s) (eq (story-kind s) :ask)) all))
             (:show (remove-if-not (lambda (s) (eq (story-kind s) :show)) all))
             (:jobs (remove-if-not (lambda (s) (eq (story-kind s) :job)) all))
             (:saved nil)
             (otherwise all))))
    (loop for s in selected repeat limit collect (%copy-story s))))

(defmethod hn-fetch-item ((b mock-hn-backend) id)
  (or (let ((s (find id (mock-stories b) :key #'story-id :test #'eql)))
        (when s (%copy-story s)))
      (maphash (lambda (sid list)
                 (declare (ignore sid))
                 (let ((hit (find id list :key #'comment-id :test #'eql)))
                   (when hit (return-from hn-fetch-item (%copy-comment hit)))))
               (mock-comments b))))

(defmethod hn-fetch-comments ((b mock-hn-backend) story &key (max-depth 8) (max-count 120))
  (let* ((sid (if (typep story 'hn-story) (story-id story) story))
         (list (gethash sid (mock-comments b))))
    (loop for c in list
          with n = 0
          while (< n max-count)
          when (<= (comment-depth c) max-depth)
            do (incf n)
            and collect (%copy-comment c))))

(defmethod hn-search ((b mock-hn-backend) query &key (limit 30))
  (let ((q (string-downcase (string-trim '(#\Space #\Tab #\Newline) (or query "")))))
    (if (zerop (length q))
        (hn-fetch-feed b :top :limit limit)
        (loop for s in (mock-stories b)
              with n = 0
              while (< n limit)
              when (or (search q (string-downcase (story-title s)))
                       (search q (string-downcase (story-domain s)))
                       (search q (string-downcase (story-by s)))
                       (search q (string-downcase (story-text s))))
                do (incf n)
                and collect (%copy-story s)))))

(defmethod hn-fetch-user ((b mock-hn-backend) username)
  (or (gethash username (mock-users b))
      (make-hn-user :id username :karma 100 :created (- (hn-now-unix) (* 365 86400)) :about "")))

(defvar *hn-backend* nil
  "Optional default Hacker News backend. When NIL, uses a fresh FIREBASE-HN-BACKEND.")
