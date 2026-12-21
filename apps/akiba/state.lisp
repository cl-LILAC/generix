;;;; Akiba State, Disk S-exp Cache, Monthly Canopy Credit Meter, Watchlist,
;;;; Saved Searches, Japan Rabbit Basket, and CJK Font Fallback Helper.

(in-package #:generix.akiba)

;;; ---------------------------------------------------------------------------
;;; 1. TTL Constants & Directory Resolution
;;; ---------------------------------------------------------------------------

(defparameter +akiba-search-ttl-s+ (* 24 3600)
  "Disk cache lifetime for Canopy search responses (24 hours).")

(defparameter +akiba-product-ttl-s+ (* 7 24 3600)
  "Disk cache lifetime for Canopy product detail responses (7 days).")

(defparameter +akiba-fx-ttl-s+ (* 6 3600)
  "Disk cache lifetime for Frankfurter JPY/USD FX rate (6 hours).")

(defun %akiba-month-key (&optional (ut (get-universal-time)))
  (multiple-value-bind (_s _m _h _d month year) (decode-universal-time ut)
    (declare (ignore _s _m _h _d))
    (format nil "~4,'0D-~2,'0D" year month)))

(defun %akiba-state-dir ()
  "Resolve persistent Akiba state directory respecting XDG_STATE_HOME / HOME."
  (let* ((xdg (uiop:getenv "XDG_STATE_HOME"))
         (base (if (and (stringp xdg) (plusp (length xdg)))
                   (uiop:ensure-directory-pathname xdg)
                   (merge-pathnames ".local/state/" (user-homedir-pathname)))))
    (merge-pathnames "generix/akiba/" base)))

(defun %akiba-cache-dir ()
  "Resolve Akiba image/response cache directory respecting XDG_CACHE_HOME / HOME."
  (let* ((xdg (uiop:getenv "XDG_CACHE_HOME"))
         (base (if (and (stringp xdg) (plusp (length xdg)))
                   (uiop:ensure-directory-pathname xdg)
                   (merge-pathnames ".cache/" (user-homedir-pathname)))))
    (merge-pathnames "generix/akiba/" base)))

(defun %safe-read-sexp-file (path)
  "Read a single S-expression from PATH with *READ-EVAL* NIL, returning NIL on missing/corrupt files."
  (when (and path (probe-file path))
    (ignore-errors
      (let ((*read-eval* nil)
            (*package* (find-package :keyword)))
        (with-open-file (s path :direction :input :external-format :utf-8)
          (read s nil nil))))))

(defun %atomic-write-sexp-file (path form)
  "Write FORM atomically to PATH as UTF-8 readable S-expression."
  (ensure-directories-exist path)
  (let ((tmp (merge-pathnames
              (format nil "~A.tmp-~D" (file-namestring path) (random 1000000))
              (uiop:pathname-directory-pathname path))))
    (with-open-file (s tmp :direction :output :if-exists :supersede :external-format :utf-8)
      (let ((*print-readably* nil)
            (*print-pretty* t)
            (*print-circle* nil)
            (*package* (find-package :keyword)))
        (prin1 form s)
        (terpri s)))
    (rename-file tmp path)
    path))

;;; ---------------------------------------------------------------------------
;;; 2. Akiba Store Object & Serialization
;;; ---------------------------------------------------------------------------

(defclass akiba-store ()
  ((state-dir :initarg :state-dir :initform nil :accessor akiba-store-state-dir)
   (cache-dir :initarg :cache-dir :initform nil :accessor akiba-store-cache-dir)
   (fx-rate :initarg :fx-rate :initform 154.0d0 :accessor akiba-store-fx-rate
            :documentation "Cached JPY per 1 USD exchange rate.")
   (fx-source :initarg :fx-source :initform "Default" :accessor akiba-store-fx-source
              :documentation "Source label for the cached FX rate.")
   (fx-fetched-at :initarg :fx-fetched-at :initform 0 :accessor akiba-store-fx-fetched-at)
   (monthly-calls-table :initform (make-hash-table :test #'equal)
                        :accessor %store-monthly-table)
   (search-cache :initform (make-hash-table :test #'equal)
                 :accessor %store-search-cache)
   (product-cache :initform (make-hash-table :test #'equal)
                  :accessor %store-product-cache)
   (translation-cache :initform (make-hash-table :test #'equal)
                      :accessor %store-translation-cache)
   (image-cache :initform (make-hash-table :test #'equal)
                :accessor %store-image-cache)
   (watchlist :initform nil :accessor akiba-store-watchlist
              :documentation "List of AKIBA-WATCHLIST-ENTRY records.")
   (saved-searches :initform nil :accessor akiba-store-saved-searches
                   :documentation "List of AKIBA-SAVED-SEARCH records.")
   (basket :initform nil :accessor akiba-store-basket
           :documentation "List of AKIBA-BASKET-ENTRY records for Japan Rabbit.")
   (shipping-usd :initarg :shipping-usd :initform 26.0d0 :accessor akiba-store-shipping-usd
                 :documentation "Editable estimated international shipping USD for Japan Rabbit.")
   (duty-pct :initarg :duty-pct :initform 15.0d0 :accessor akiba-store-duty-pct
             :documentation "Editable estimated US import duty percentage.")
   (avalon-ok-p :initform t :accessor %store-avalon-ok-p)
   (last-cache-hit-p :initform nil :accessor %store-last-cache-hit-p)
   (persist-p :initarg :persist-p :initform t :accessor %store-persist-p))
  (:documentation "Persistent local state, response/translation cache, watchlist, and Japan Rabbit basket."))

(defvar *akiba-store* nil
  "Global shared AKIBA-STORE instance used by UI windows and MCP tools.")

(defun make-akiba-store (&key state-dir cache-dir (persist-p t))
  "Create a fresh AKIBA-STORE with optional custom STATE-DIR and CACHE-DIR."
  (make-instance 'akiba-store
                 :state-dir (or state-dir (%akiba-state-dir))
                 :cache-dir (or cache-dir (%akiba-cache-dir))
                 :persist-p persist-p))

(defun akiba-store-monthly-calls (store &optional (month-key (%akiba-month-key)))
  "Return the recorded Canopy API call count in STORE for MONTH-KEY."
  (gethash month-key (%store-monthly-table store) 0))

(defun %inc-monthly-calls (store &optional (delta 1))
  (let ((k (%akiba-month-key)))
    (incf (gethash k (%store-monthly-table store) 0) delta)))

(defun %item->plist (it)
  (list :asin (item-asin it)
        :jp-title (item-jp-title it)
        :en-title (item-en-title it)
        :jpy-price (item-jpy-price it)
        :currency (item-currency it)
        :price-display (item-price-display it)
        :rating (item-rating it)
        :ratings-total (item-ratings-total it)
        :is-prime (item-is-prime it)
        :sponsored-p (item-sponsored-p it)
        :is-new (item-is-new it)
        :is-in-stock (item-is-in-stock it)
        :url (item-url it)
        :main-image-url (item-main-image-url it)
        :image-urls (item-image-urls it)
        :seller (item-seller it)
        :jp-bullets (item-jp-bullets it)
        :en-bullets (item-en-bullets it)
        :jp-specs (item-jp-specs it)
        :en-specs (item-en-specs it)
        :detail-loaded-p (item-detail-loaded-p it)
        :ocr-notes (item-ocr-notes it)
        :fetched-at (item-fetched-at it)))

(defun %plist->item (pl &key from-cache-p)
  (when (and (listp pl) (getf pl :asin))
    (make-akiba-item
     :asin (getf pl :asin)
     :jp-title (getf pl :jp-title)
     :en-title (getf pl :en-title)
     :jpy-price (getf pl :jpy-price)
     :currency (getf pl :currency)
     :price-display (getf pl :price-display)
     :rating (getf pl :rating)
     :ratings-total (getf pl :ratings-total)
     :is-prime (getf pl :is-prime)
     :sponsored-p (getf pl :sponsored-p)
     :is-new (getf pl :is-new)
     :is-in-stock (getf pl :is-in-stock t)
     :url (getf pl :url)
     :main-image-url (getf pl :main-image-url)
     :image-urls (getf pl :image-urls)
     :seller (getf pl :seller)
     :jp-bullets (getf pl :jp-bullets)
     :en-bullets (getf pl :en-bullets)
     :jp-specs (getf pl :jp-specs)
     :en-specs (getf pl :en-specs)
     :detail-loaded-p (getf pl :detail-loaded-p)
     :ocr-notes (getf pl :ocr-notes)
     :fetched-at (or (getf pl :fetched-at) 0)
     :from-cache-p from-cache-p)))

(defun %ht->alist (ht &optional val-fn)
  (let ((out nil))
    (maphash (lambda (k v)
               (push (cons k (if val-fn (funcall val-fn v) v)) out))
             ht)
    out))

(defun akiba-save-store (store)
  "Persist STORE cache and library files atomically to disk when persistence is enabled."
  (unless (and store (%store-persist-p store))
    (return-from akiba-save-store nil))
  (let* ((dir (uiop:ensure-directory-pathname (akiba-store-state-dir store)))
         (cache-path (merge-pathnames "cache.sexp" dir))
         (lib-path (merge-pathnames "library.sexp" dir)))
    (ignore-errors
      (%atomic-write-sexp-file
       cache-path
       (list :schema :akiba-cache :version 1
             :fx-rate (akiba-store-fx-rate store)
             :fx-source (akiba-store-fx-source store)
             :fx-fetched-at (akiba-store-fx-fetched-at store)
             :monthly-calls (%ht->alist (%store-monthly-table store))
             :translations (%ht->alist (%store-translation-cache store))
             :products (%ht->alist (%store-product-cache store) #'%item->plist)
             :searches (%ht->alist (%store-search-cache store)
                                   (lambda (sr)
                                     (list :query-en (search-query-en sr)
                                           :query-jp (search-query-jp sr)
                                           :jp-variants (search-jp-variants sr)
                                           :page (search-page sr)
                                           :has-next-p (search-has-next-p sr)
                                           :fetched-at (search-fetched-at sr)
                                           :translated-p (search-translated-p sr)
                                           :items (mapcar #'%item->plist (search-items sr))))))))
    (ignore-errors
      (%atomic-write-sexp-file
       lib-path
       (list :schema :akiba-library :version 1
             :shipping-usd (akiba-store-shipping-usd store)
             :duty-pct (akiba-store-duty-pct store)
             :watchlist (mapcar (lambda (w)
                                  (list :asin (watch-entry-asin w)
                                        :added-at (watch-entry-added-at w)
                                        :last-jpy (watch-entry-last-jpy w)
                                        :last-usd (watch-entry-last-usd w)
                                        :price-history (watch-entry-price-history w)
                                        :item (and (watch-entry-item w)
                                                   (%item->plist (watch-entry-item w)))))
                                (akiba-store-watchlist store))
             :saved-searches (mapcar (lambda (s)
                                       (list :label (saved-search-label s)
                                             :query-en (saved-search-query-en s)
                                             :query-jp (saved-search-query-jp s)
                                             :saved-at (saved-search-saved-at s)))
                                     (akiba-store-saved-searches store))
             :basket (mapcar (lambda (b)
                               (list :asin (basket-entry-asin b)
                                     :qty (basket-entry-qty b)
                                     :item (and (basket-entry-item b)
                                                (%item->plist (basket-entry-item b)))))
                             (akiba-store-basket store)))))
    t))

(defun akiba-load-store (store)
  "Hydrate STORE from its cache.sexp and library.sexp files if present."
  (let* ((dir (uiop:ensure-directory-pathname (akiba-store-state-dir store)))
         (cache (%safe-read-sexp-file (merge-pathnames "cache.sexp" dir)))
         (lib (%safe-read-sexp-file (merge-pathnames "library.sexp" dir))))
    (when (and (listp cache) (eq (getf cache :schema) :akiba-cache))
      (when (realp (getf cache :fx-rate))
        (setf (akiba-store-fx-rate store) (float (getf cache :fx-rate) 1.0d0)))
      (when (stringp (getf cache :fx-source))
        (setf (akiba-store-fx-source store) (getf cache :fx-source)))
      (when (integerp (getf cache :fx-fetched-at))
        (setf (akiba-store-fx-fetched-at store) (getf cache :fx-fetched-at)))
      (dolist (pair (getf cache :monthly-calls))
        (when (and (consp pair) (stringp (car pair)) (integerp (cdr pair)))
          (setf (gethash (car pair) (%store-monthly-table store)) (cdr pair))))
      (dolist (pair (getf cache :translations))
        (when (and (consp pair) (stringp (car pair)) (stringp (cdr pair)))
          (setf (gethash (car pair) (%store-translation-cache store)) (cdr pair))))
      (dolist (pair (getf cache :products))
        (when (and (consp pair) (stringp (car pair)))
          (let ((it (%plist->item (cdr pair) :from-cache-p t)))
            (when it (setf (gethash (car pair) (%store-product-cache store)) it)))))
      (dolist (pair (getf cache :searches))
        (when (and (consp pair) (stringp (car pair)) (listp (cdr pair)))
          (let ((pl (cdr pair)))
            (setf (gethash (car pair) (%store-search-cache store))
                  (make-akiba-search-result
                   :query-en (getf pl :query-en)
                   :query-jp (getf pl :query-jp)
                   :jp-variants (getf pl :jp-variants)
                   :page (or (getf pl :page) 1)
                   :has-next-p (getf pl :has-next-p)
                   :fetched-at (or (getf pl :fetched-at) 0)
                   :from-cache-p t
                   :translated-p (getf pl :translated-p)
                   :items (remove nil (mapcar (lambda (ipl) (%plist->item ipl :from-cache-p t))
                                              (getf pl :items)))))))))
    (when (and (listp lib) (eq (getf lib :schema) :akiba-library))
      (when (realp (getf lib :shipping-usd))
        (setf (akiba-store-shipping-usd store) (float (getf lib :shipping-usd) 1.0d0)))
      (when (realp (getf lib :duty-pct))
        (setf (akiba-store-duty-pct store) (float (getf lib :duty-pct) 1.0d0)))
      (setf (akiba-store-watchlist store)
            (loop for w in (getf lib :watchlist)
                  when (and (listp w) (stringp (getf w :asin)))
                    collect (make-akiba-watchlist-entry
                             (getf w :asin)
                             :added-at (or (getf w :added-at) 0)
                             :last-jpy (getf w :last-jpy)
                             :last-usd (getf w :last-usd)
                             :price-history (getf w :price-history)
                             :item (%plist->item (getf w :item) :from-cache-p t))))
      (setf (akiba-store-saved-searches store)
            (loop for s in (getf lib :saved-searches)
                  when (and (listp s) (stringp (getf s :query-jp)))
                    collect (make-akiba-saved-search
                             (getf s :query-en) (getf s :query-jp)
                             :label (getf s :label)
                             :saved-at (or (getf s :saved-at) 0))))
      (setf (akiba-store-basket store)
            (loop for b in (getf lib :basket)
                  when (and (listp b) (stringp (getf b :asin)))
                    collect (make-akiba-basket-entry
                             (getf b :asin)
                             :qty (or (getf b :qty) 1)
                             :item (%plist->item (getf b :item) :from-cache-p t)))))
    store))

(defun akiba-ensure-store ()
  "Return the active AKIBA-STORE, lazily loading it from disk."
  (unless *akiba-store*
    (setf *akiba-store* (akiba-load-store (make-akiba-store))))
  *akiba-store*)

(defun %akiba-active-backend (&optional backend)
  (or backend *akiba-backend* (setf *akiba-backend* (make-instance 'live-akiba-backend))))

;;; ---------------------------------------------------------------------------
;;; 3. Cached Operations (FX, Translation, Search, Lazy Product, Vision OCR)
;;; ---------------------------------------------------------------------------

(defun %ensure-fresh-fx (store backend &key force)
  (let ((now (get-universal-time)))
    (when (or force (> (- now (akiba-store-fx-fetched-at store)) +akiba-fx-ttl-s+))
      (multiple-value-bind (rate src) (akiba-fetch-fx backend)
        (when (and (realp rate) (plusp rate))
          (setf (akiba-store-fx-rate store) (float rate 1.0d0)
                (akiba-store-fx-source store) (or src "FX")
                (akiba-store-fx-fetched-at store) now)))))
  (akiba-store-fx-rate store))

(defun %translate-with-cache (store backend texts)
  "Translate Japanese strings in TEXTS using STORE's permanent text cache + BACKEND for misses."
  (let ((cache (%store-translation-cache store))
        (misses nil)
        (avalon-ok t))
    (dolist (s texts)
      (when (and (stringp s) (plusp (length s))
                 (contains-japanese-p s)
                 (not (gethash s cache)))
        (pushnew s misses :test #'string=)))
    (setf misses (nreverse misses))
    (when misses
      (multiple-value-bind (translated ok) (akiba-translate-texts backend misses)
        (setf avalon-ok ok
              (%store-avalon-ok-p store) ok)
        (when (and ok (= (length translated) (length misses)))
          (loop for src in misses for dst in translated do
            (when (and (stringp dst) (plusp (length dst)))
              (setf (gethash src cache) dst))))))
    (values (mapcar (lambda (s)
                      (if (and (stringp s) (contains-japanese-p s))
                          (or (gethash s cache) "")
                          (or s "")))
                    texts)
            avalon-ok)))

(defun %record-watchlist-price (store item)
  "Passively log a fresh price point if ITEM is on the user's watchlist."
  (let* ((asin (item-asin item))
         (w (find asin (akiba-store-watchlist store) :key #'watch-entry-asin :test #'string-equal)))
    (when w
      (setf (watch-entry-item w) item)
      (when (realp (item-jpy-price item))
        (let* ((jpy (round (item-jpy-price item)))
               (usd (jpy-to-usd jpy (akiba-store-fx-rate store)))
               (now (get-universal-time)))
          (setf (watch-entry-last-jpy w) jpy
                (watch-entry-last-usd w) usd)
          (unless (and (watch-entry-price-history w)
                       (eql (second (first (watch-entry-price-history w))) jpy))
            (push (list now jpy usd) (watch-entry-price-history w))
            (when (> (length (watch-entry-price-history w)) 64)
              (setf (watch-entry-price-history w) (subseq (watch-entry-price-history w) 0 64)))))))))

(defun %refresh-basket-snapshot (store item)
  (let ((b (find (item-asin item) (akiba-store-basket store)
                 :key #'basket-entry-asin :test #'string-equal)))
    (when b
      (setf (basket-entry-item b) item))))

(defun akiba-run-search (store query &key backend modifiers (page 1) force raw-jp-p
                                       on-progress on-raw-results on-chunk)
  "Expand QUERY via Avalon (unless RAW-JP-P), check 24h disk cache, fetch Canopy JP if needed,
batch-translate visible titles (emitting progressive callbacks when supplied), and return AKIBA-SEARCH-RESULT."
  (let* ((bk (%akiba-active-backend backend))
         (now (get-universal-time))
         (trimmed (string-trim '(#\Space #\Tab #\Newline) (or query ""))))
    (%ensure-fresh-fx store bk :force nil)
    (when on-progress
      (funcall on-progress (if raw-jp-p
                               (format nil "Searching JP query ~A..." trimmed)
                               (format nil "Expanding ~S -> JP via Avalon..." trimmed))))
    (multiple-value-bind (primary-jp variants exp-ok)
        (if raw-jp-p
            (let ((q (%append-modifiers trimmed modifiers)))
              (values q (list q) t))
            (akiba-expand-query bk trimmed :modifiers modifiers))
      (setf (%store-avalon-ok-p store) exp-ok)
      (let* ((ckey (format nil "~A::p~D" primary-jp (max 1 (or page 1))))
             (cached (unless force (gethash ckey (%store-search-cache store))))
             (fresh-p (and cached (<= (- now (search-fetched-at cached)) +akiba-search-ttl-s+)))
             (res (if fresh-p
                      (progn
                        (setf (%store-last-cache-hit-p store) t
                              (search-from-cache-p cached) t)
                        cached)
                      (progn
                        (when on-progress
                          (funcall on-progress (format nil "Fetching Canopy JP for ~A..." primary-jp)))
                        (let ((live (akiba-search-items bk primary-jp :page page)))
                          (%inc-monthly-calls store 1)
                          (setf (search-query-en live) trimmed
                                (search-query-jp live) primary-jp
                                (search-jp-variants live) (or variants (list primary-jp))
                                (search-fetched-at live) now
                                (search-from-cache-p live) nil
                                (%store-last-cache-hit-p store) nil)
                          (setf (gethash ckey (%store-search-cache store)) live)
                          live)))))
        ;; Merge already-cached product details & cached translations immediately so UI can render rows right away
        (let ((tcache (%store-translation-cache store))
              (items (search-items res)))
          (dolist (it items)
            (let ((cached-en (gethash (item-jp-title it) tcache)))
              (when (and (stringp cached-en) (plusp (length cached-en)))
                (setf (item-en-title it) cached-en)))
            (let ((pdet (gethash (item-asin it) (%store-product-cache store))))
              (when (and pdet (item-detail-loaded-p pdet))
                (setf (item-detail-loaded-p it) t
                      (item-rating it) (or (item-rating pdet) (item-rating it))
                      (item-ratings-total it) (if (plusp (item-ratings-total pdet))
                                                  (item-ratings-total pdet)
                                                  (item-ratings-total it))
                      (item-image-urls it) (or (item-image-urls pdet) (item-image-urls it))
                      (item-jp-bullets it) (item-jp-bullets pdet)
                      (item-en-bullets it) (item-en-bullets pdet)
                      (item-jp-specs it) (item-jp-specs pdet)
                      (item-en-specs it) (item-en-specs pdet)
                      (item-ocr-notes it) (item-ocr-notes pdet)
                      (item-seller it) (if (plusp (length (item-seller pdet)))
                                           (item-seller pdet)
                                           (item-seller it)))))
            (%record-watchlist-price store it)
            (%refresh-basket-snapshot store it))
          ;; Notify UI immediately with raw/cached rows before translating misses!
          (when on-raw-results
            (funcall on-raw-results res))
          ;; Incrementally translate uncached titles in small chunks of 8
          (let* ((misses (loop for item in items
                               for jp = (item-jp-title item)
                               when (and (contains-japanese-p jp)
                                         (not (gethash jp tcache)))
                                 collect item))
                 (total-misses (length misses))
                 (done 0)
                 (all-ok t))
            (if (zerop total-misses)
                (setf (search-translated-p res) t)
                (loop for tail on misses by (lambda (l) (nthcdr 8 l))
                      for chunk = (subseq tail 0 (min 8 (length tail))) do
                        (when on-progress
                          (funcall on-progress
                                   (format nil "Translating titles (~D/~D) via Avalon..."
                                           done total-misses)))
                        (multiple-value-bind (en-list ok)
                            (%translate-with-cache store bk (mapcar #'item-jp-title chunk))
                          (unless ok (setf all-ok nil))
                          (loop for it in chunk for en in en-list do
                            (when (and (stringp en) (plusp (length en)))
                              (setf (item-en-title it) en)))
                          (incf done (length chunk))
                          (setf (search-translated-p res) all-ok)
                          (when on-chunk
                            (funcall on-chunk res done total-misses)))))))
        (akiba-save-store store)
        res))))

(defun akiba-ensure-product (store asin &key backend force on-progress)
  "Return detailed AKIBA-ITEM for ASIN from 7d disk cache or lazily via Canopy /product,
translating title, feature bullets, and specs via Avalon."
  (let* ((bk (%akiba-active-backend backend))
         (now (get-universal-time))
         (cached (unless force (gethash asin (%store-product-cache store))))
         (fresh-p (and cached (item-detail-loaded-p cached)
                       (<= (- now (item-fetched-at cached)) +akiba-product-ttl-s+))))
    (%ensure-fresh-fx store bk :force nil)
    (let ((item (if fresh-p
                    (progn
                      (setf (%store-last-cache-hit-p store) t
                            (item-from-cache-p cached) t)
                      cached)
                    (progn
                      (when on-progress
                        (funcall on-progress (format nil "Fetching Canopy /product for ~A..." asin)))
                      (let ((live (akiba-fetch-product bk asin)))
                        (%inc-monthly-calls store 1)
                        (setf (item-fetched-at live) now
                              (item-from-cache-p live) nil
                              (%store-last-cache-hit-p store) nil)
                        (when (and cached (item-ocr-notes cached))
                          (setf (item-ocr-notes live) (item-ocr-notes cached)))
                        (setf (gethash asin (%store-product-cache store)) live)
                        live)))))
      ;; Batch-translate title + bullets + spec keys/values in one shot
      (let* ((spec-keys (mapcar #'car (item-jp-specs item)))
             (spec-vals (mapcar #'cdr (item-jp-specs item)))
             (all-texts (append (list (item-jp-title item))
                                (item-jp-bullets item)
                                spec-keys
                                spec-vals)))
        (when (and on-progress
                   (some (lambda (s) (and (contains-japanese-p s)
                                          (not (gethash s (%store-translation-cache store)))))
                         all-texts))
          (funcall on-progress (format nil "Translating ~A highlights & specs via Avalon..." asin)))
        (multiple-value-bind (translated ok) (%translate-with-cache store bk all-texts)
          (declare (ignore ok))
          (let* ((en-title (first translated))
                 (nb (length (item-jp-bullets item)))
                 (ns (length (item-jp-specs item)))
                 (en-bul (subseq translated 1 (+ 1 nb)))
                 (en-sk (subseq translated (+ 1 nb) (+ 1 nb ns)))
                 (en-sv (subseq translated (+ 1 nb ns))))
            (when (and (stringp en-title) (plusp (length en-title)))
              (setf (item-en-title item) en-title))
            (setf (item-en-bullets item)
                  (loop for jp in (item-jp-bullets item)
                        for en in en-bul
                        collect (if (plusp (length en)) en jp)))
            (setf (item-en-specs item)
                  (loop for (jk . jv) in (item-jp-specs item)
                        for ek in en-sk
                        for ev in en-sv
                        collect (cons (if (plusp (length ek)) ek jk)
                                      (if (plusp (length ev)) ev jv)))))))
      (%record-watchlist-price store item)
      (%refresh-basket-snapshot store item)
      (akiba-save-store store)
      item)))

(defun akiba-run-vision-ocr (store item image-index &key backend force)
  "Run Qwen4 Vision OCR on IMAGE-INDEX of ITEM (cached on ITEM-OCR-NOTES unless FORCE)."
  (let* ((bk (%akiba-active-backend backend))
         (urls (item-image-urls item))
         (idx (max 0 (min (max 0 (1- (length urls))) (or image-index 0))))
         (url (nth idx urls))
         (existing (and (not force) (cdr (assoc idx (item-ocr-notes item))))))
    (when (and existing (plusp (length existing)))
      (return-from akiba-run-vision-ocr (values existing t)))
    (unless url
      (return-from akiba-run-vision-ocr (values "No gallery image available for Vision OCR." nil)))
    (multiple-value-bind (text ok) (akiba-vision-ocr bk url)
      (when (and (stringp text) (plusp (length text)))
        (setf (item-ocr-notes item)
              (acons idx text (remove idx (item-ocr-notes item) :key #'car)))
        (setf (gethash (item-asin item) (%store-product-cache store)) item)
        (akiba-save-store store))
      (values text ok))))

;;; ---------------------------------------------------------------------------
;;; 4. Watchlist, Saved Searches & Japan Rabbit Basket Mutators
;;; ---------------------------------------------------------------------------

(defun akiba-watched-p (store asin)
  "Return non-NIL if ASIN is currently in STORE's watchlist."
  (not (null (find asin (akiba-store-watchlist store) :key #'watch-entry-asin :test #'string-equal))))

(defun akiba-watch-toggle (store item)
  "Toggle ITEM in STORE's watchlist. Returns T if now watched, NIL if removed."
  (let* ((asin (item-asin item))
         (existing (find asin (akiba-store-watchlist store)
                         :key #'watch-entry-asin :test #'string-equal)))
    (if existing
        (progn
          (setf (akiba-store-watchlist store)
                (remove asin (akiba-store-watchlist store)
                        :key #'watch-entry-asin :test #'string-equal))
          (akiba-save-store store)
          nil)
        (let* ((jpy (item-jpy-price item))
               (usd (and (realp jpy) (jpy-to-usd jpy (akiba-store-fx-rate store))))
               (now (get-universal-time))
               (hist (when (realp jpy) (list (list now (round jpy) usd)))))
          (push (make-akiba-watchlist-entry asin :added-at now
                                                 :last-jpy (and (realp jpy) (round jpy))
                                                 :last-usd usd
                                                 :price-history hist
                                                 :item item)
                (akiba-store-watchlist store))
          (akiba-save-store store)
          t))))

(defun akiba-save-search (store query-en query-jp &key label)
  "Save a bilingual search preset into STORE (deduplicated by JP query)."
  (let ((clean-jp (string-trim '(#\Space #\Tab) (or query-jp ""))))
    (when (plusp (length clean-jp))
      (setf (akiba-store-saved-searches store)
            (cons (make-akiba-saved-search query-en clean-jp :label label)
                  (remove clean-jp (akiba-store-saved-searches store)
                          :key #'saved-search-query-jp :test #'string=)))
      (akiba-save-store store)
      (first (akiba-store-saved-searches store)))))

(defun akiba-basket-in-p (store asin)
  "Return non-NIL if ASIN is currently in STORE's Japan Rabbit basket."
  (not (null (find asin (akiba-store-basket store) :key #'basket-entry-asin :test #'string-equal))))

(defun akiba-basket-add (store item &key (qty 1))
  "Add ITEM (or increment its quantity by QTY) in STORE's Japan Rabbit basket."
  (let* ((asin (item-asin item))
         (hit (find asin (akiba-store-basket store)
                    :key #'basket-entry-asin :test #'string-equal)))
    (if hit
        (progn
          (incf (basket-entry-qty hit) (max 1 qty))
          (setf (basket-entry-item hit) item))
        (setf (akiba-store-basket store)
              (append (akiba-store-basket store)
                      (list (make-akiba-basket-entry asin :qty (max 1 qty) :item item)))))
    (akiba-save-store store)
    (akiba-store-basket store)))

(defun akiba-basket-remove (store asin)
  "Remove ASIN from STORE's Japan Rabbit basket."
  (setf (akiba-store-basket store)
        (remove asin (akiba-store-basket store) :key #'basket-entry-asin :test #'string-equal))
  (akiba-save-store store)
  (akiba-store-basket store))

(defun akiba-basket-set-qty (store asin qty)
  "Set quantity for ASIN in STORE's Japan Rabbit basket (removes when QTY <= 0)."
  (if (<= qty 0)
      (akiba-basket-remove store asin)
      (let ((hit (find asin (akiba-store-basket store)
                       :key #'basket-entry-asin :test #'string-equal)))
        (when hit
          (setf (basket-entry-qty hit) qty)
          (akiba-save-store store))
        (akiba-store-basket store))))

(defun akiba-basket-total-qty (store)
  "Return total item count across all entries in STORE's Japan Rabbit basket."
  (loop for b in (akiba-store-basket store) sum (basket-entry-qty b)))

(defun akiba-basket-dp-urls (store)
  "Return a newline-joined string of clean Amazon Japan DP URLs for all basketed items."
  (format nil "~{~A~^~%~}"
          (mapcar (lambda (b) (clean-amazon-jp-url (basket-entry-asin b)))
                  (akiba-store-basket store))))

;;; ---------------------------------------------------------------------------
;;; 5. Optional Runtime CJK Font Fallback Attachment (Pure Tier 2 Safe)
;;; ---------------------------------------------------------------------------

(defvar *%akiba-cjk-registered-p* nil)

(defparameter *%akiba-cjk-font-candidates*
  '("/usr/share/fonts/noto-cjk/NotoSansCJK-Regular.ttc"
    "/usr/share/fonts/noto-cjk/NotoSansCJK-Light.ttc"
    "/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc"
    "/usr/share/fonts/google-noto-cjk/NotoSansCJK-Regular.ttc"
    "/usr/share/fonts/adobe-source-han-sans/SourceHanSansJP-Regular.otf"
    "/usr/share/fonts/OTF/ipagp.ttf"
    "/usr/share/fonts/OTF/ipag.ttf"))

(defun akiba-ensure-cjk-font-fallback ()
  "Lazily register an installed Japanese/CJK font face onto Generix's *FONT-FALLBACKS* list,
all 7 base font handles, and all cached HiDPI/scaled font handles without modifying core lisp/canvas.lisp.
Safe no-op when headless or no CJK font exists."
  (let* ((add-fn (find-symbol "%FT-ADD-FALLBACK" :generix.canvas))
         (avail-fn (find-symbol "%UNICODE-FONT-AVAILABLE-P" :generix.canvas))
         (fb-sym (find-symbol "*FONT-FALLBACKS*" :generix.canvas))
         (cjk-path (find-if #'probe-file *%akiba-cjk-font-candidates*)))
    (when (and cjk-path add-fn (fboundp add-fn)
               (or (not avail-fn) (not (fboundp avail-fn)) (ignore-errors (funcall avail-fn))))
      (let* ((true-p (truename cjk-path))
             (native (uiop:native-namestring true-p))
             (already-in-list (and fb-sym (boundp fb-sym)
                                   (member true-p (symbol-value fb-sym) :test #'equal))))
        (when (and *%akiba-cjk-registered-p* already-in-list)
          (return-from akiba-ensure-cjk-font-fallback t))
        ;; 1. Ensure future scaled/resized fonts automatically receive this CJK fallback
        (when (and fb-sym (boundp fb-sym) (not already-in-list))
          (setf (symbol-value fb-sym) (append (symbol-value fb-sym) (list true-p))))
        ;; 2. Patch the 7 base 1x handles
        (dolist (sym-name '("*FONT-REGULAR*" "*FONT-LARGE*" "*FONT-MONO-SMALL*"
                            "*FONT-MONO-BOLD*" "*FONT-UI-REGULAR*" "*FONT-UI-BOLD*"
                            "*FONT-UI-SMALL*"))
          (let ((sym (find-symbol sym-name :generix.canvas)))
            (when (and sym (boundp sym) (symbol-value sym))
              (ignore-errors (funcall add-fn (symbol-value sym) native)))))
        ;; 3. Patch all already-opened HiDPI and per-size cached handles (*SCALED-FONTS*, etc.)
        (dolist (ht-name '("*SCALED-FONTS*" "*UI-FONTS-BY-SIZE*" "*MONO-FONTS-BY-SIZE*"
                           "*UI-BOLD-FONTS-BY-SIZE*" "*MONO-BOLD-FONTS-BY-SIZE*"))
          (let ((sym (find-symbol ht-name :generix.canvas)))
            (when (and sym (boundp sym) (hash-table-p (symbol-value sym)))
              (maphash (lambda (_k handle)
                         (declare (ignore _k))
                         (when handle
                           (ignore-errors (funcall add-fn handle native))))
                       (symbol-value sym)))))
        (setf *%akiba-cjk-registered-p* t)
        t))))
