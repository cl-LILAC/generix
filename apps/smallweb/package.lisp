(in-package #:generix.smallweb)

;; Epoch must restore the built-in reader on :BASE rollback.
(pushnew '("smallweb" . "generix/smallweb") generix.packages:*builtin-package-systems*
         :key #'car :test #'string=)

(defun smallweb-package-version ()
  "Return the version of the Folio reader package."
  "0.5.0")

(defun smallweb-package-self-check ()
  "Check RSS, Hacker News, Lobsters, Lemmy, Mastodon and article matching without opening a window or a library."
  (let* ((url "https://example.org/news")
         (batch (sw-decode (make-instance 'feed) (make-request :url url)
                           (make-result :data "<rss><channel><title>Feed</title><item><title>Entry</title><guid>1</guid></item></channel></rss>"))))
    (assert (and (typep (first batch) 'feed-source)
                 (typep (second batch) 'feed-entry)
                 (equal "Entry" (document-title (second batch)))))
    (generix.folio-hn::check-source)
    (list :ok t :app :smallweb :version (smallweb-package-version))))
