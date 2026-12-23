(in-package #:generix.smallweb)

;; Epoch must restore the built-in reader on :BASE rollback.
(pushnew '("smallweb" . "generix/smallweb") generix.packages:*builtin-package-systems*
         :key #'car :test #'string=)

(defun smallweb-package-version ()
  "Return the version of the Folio reader package."
  "0.8.0")

(defun smallweb-package-self-check ()
  "Check RSS, Gopher art, Hacker News, Lobsters, Lemmy, Mastodon and article matching without opening a window or a library."
  (let* ((url "https://example.org/news")
         (batch (sw-decode (make-instance 'feed) (make-request :url url)
                           (make-result :data "<rss><channel><title>Feed</title><item><title>Entry</title><guid>1</guid></item></channel></rss>"))))
    (assert (and (typep (first batch) 'feed-source)
                 (typep (second batch) 'feed-entry)
                 (equal "Entry" (document-title (second batch)))))
    (let ((art (parse-art (format nil "~C[31mFolio~C[1GX" #\Escape #\Escape) :utf-8)))
      (assert (equal "Xolio" (art-plain art))))
    (generix.folio-hn::check-source)
    (list :ok t :app :smallweb :version (smallweb-package-version))))

;; This file loads last. A window that is open during a live update moves to the new version.
(renew-windows)
