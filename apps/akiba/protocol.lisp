;;;; Akiba — Native Generix Amazon Japan (amazon.co.jp) browser protocol,
;;;; CLOS domain models, Japan Rabbit fee schedule, and USD/JPY conversion math.

(defpackage #:generix.akiba
  (:nicknames #:akiba)
  (:use #:cl)
  (:local-nicknames
   (#:async #:generix.async)
   (#:canvas #:generix.canvas)
   (#:hal #:generix.hal)
   (#:img #:generix.image)
   (#:json #:generix.json)
   (#:proto #:generix.protocol)
   (#:sess #:generix.session)
   (#:settings #:generix.settings)
   (#:theme #:generix.theme)
   (#:ui #:generix.ui)
   (#:win #:generix.windows))
  (:export
   ;; Package & Tier 2 metadata
   #:akiba-package-version
   #:akiba-package-self-check
   ;; Configuration specials
   #:*akiba-backend*
   #:*akiba-avalon-url*
   #:*akiba-avalon-model*
   #:*akiba-translate-url*
   #:*akiba-translate-model*
   #:*akiba-api-key-paths*
   #:*akiba-open-url-fn*
   #:*akiba-monthly-free-limit*
   #:*akiba-glossary*
   #:+akiba-condition-chips+
   ;; Domain models
   #:akiba-item
   #:make-akiba-item
   #:item-asin
   #:item-jp-title
   #:item-en-title
   #:item-display-title
   #:item-jpy-price
   #:item-currency
   #:item-price-display
   #:item-rating
   #:item-ratings-total
   #:item-is-prime
   #:item-sponsored-p
   #:item-is-new
   #:item-is-in-stock
   #:item-url
   #:item-main-image-url
   #:item-image-urls
   #:item-seller
   #:item-jp-bullets
   #:item-en-bullets
   #:item-jp-specs
   #:item-en-specs
   #:item-detail-loaded-p
   #:item-ocr-notes
   #:item-fetched-at
   #:item-from-cache-p
   #:akiba-search-result
   #:make-akiba-search-result
   #:search-query-en
   #:search-query-jp
   #:search-jp-variants
   #:search-items
   #:search-page
   #:search-has-next-p
   #:search-fetched-at
   #:search-from-cache-p
   #:search-translated-p
   #:akiba-basket-entry
   #:make-akiba-basket-entry
   #:basket-entry-asin
   #:basket-entry-qty
   #:basket-entry-item
   #:akiba-watchlist-entry
   #:make-akiba-watchlist-entry
   #:watch-entry-asin
   #:watch-entry-added-at
   #:watch-entry-last-jpy
   #:watch-entry-last-usd
   #:watch-entry-price-history
   #:watch-entry-item
   #:akiba-saved-search
   #:make-akiba-saved-search
   #:saved-search-label
   #:saved-search-query-en
   #:saved-search-query-jp
   #:saved-search-saved-at
   ;; FX, URL & Japan Rabbit math
   #:clean-amazon-jp-url
   #:japan-rabbit-home-url
   #:jpy-to-usd
   #:format-usd
   #:format-jpy
   #:japan-rabbit-tier
   #:japan-rabbit-estimate
   #:basket-japan-rabbit-summary
   #:contains-japanese-p
   ;; Backend protocol
   #:akiba-backend
   #:live-akiba-backend
   #:mock-akiba-backend
   #:mock-avalon-online-p
   #:mock-canopy-call-count
   #:akiba-fetch-fx
   #:akiba-expand-query
   #:akiba-search-items
   #:akiba-fetch-product
   #:akiba-translate-texts
   #:akiba-vision-ocr
   #:akiba-fetch-image
   #:akiba-read-api-key
   ;; State, cache & persistence
   #:akiba-store
   #:make-akiba-store
   #:*akiba-store*
   #:akiba-ensure-store
   #:akiba-store-fx-rate
   #:akiba-store-fx-source
   #:akiba-store-monthly-calls
   #:akiba-store-watchlist
   #:akiba-store-saved-searches
   #:akiba-store-basket
   #:akiba-store-shipping-usd
   #:akiba-store-duty-pct
   #:akiba-load-store
   #:akiba-save-store
   #:akiba-run-search
   #:akiba-ensure-product
   #:akiba-run-vision-ocr
   #:akiba-watch-toggle
   #:akiba-watched-p
   #:akiba-save-search
   #:akiba-basket-add
   #:akiba-basket-remove
   #:akiba-basket-set-qty
   #:akiba-basket-in-p
   #:akiba-basket-total-qty
   #:akiba-basket-dp-urls
   #:akiba-ensure-cjk-font-fallback
   ;; Application, commands & MCP
   #:akiba
   #:akiba-app
   #:*akiba-window*
   #:launch-akiba
   #:open-akiba
   #:toggle-akiba
   #:poll-akiba
   #:akiba-app-store
   #:akiba-app-mode
   #:akiba-app-selected-item
   #:akiba-app-visible-items
   #:akiba-app-hide-sponsored-p
   #:akiba-app-set-mode
   #:akiba-app-submit-search
   #:akiba-app-select-asin
   #:akiba-app-toggle-watch
   #:akiba-app-toggle-basket
   #:akiba-app-run-ocr
   #:akiba-mcp-search
   #:akiba-mcp-product
   #:akiba-mcp-watchlist
   #:akiba-mcp-basket))

(in-package #:generix.akiba)

;;; ---------------------------------------------------------------------------
;;; 1. Version & Defaults
;;; ---------------------------------------------------------------------------

(defun akiba-package-version ()
  "Return the SemVer string for the Akiba Tier 2 live package."
  "0.1.3")

(defvar *akiba-backend* nil
  "Active AKIBA-BACKEND instance (defaults lazily to LIVE-AKIBA-BACKEND).")

(defvar *akiba-avalon-url* "http://192.168.1.104:18190/v1/chat/completions"
  "OpenAI-compatible chat completions endpoint used for Vision OCR and default EN<->JP translation.")

(defvar *akiba-avalon-model* nil
  "Optional override LLM model tag on Avalon. When NIL, auto-discovers the active model from /v1/models.")

(defvar *akiba-translate-url* "http://192.168.1.120:18191/v1/chat/completions"
  "Dedicated fast translation OpenAI-compatible endpoint (Qwen3-4B-Instruct-2507 Vulkan on chungus1). Automatically falls back to *AKIBA-AVALON-URL* if unreachable or NIL.")

(defvar *akiba-translate-model* nil
  "Optional override model tag for *AKIBA-TRANSLATE-URL*. Auto-discovers from /v1/models when NIL.")

(defvar *akiba-api-key-paths*
  (list ".config/generix/canopy-api-key" ".canopy-api")
  "Relative paths under HOME checked in order for the Canopy API key file.")

(defvar *akiba-open-url-fn* nil
  "Optional override hook (URL &KEY TARGET) invoked when opening Amazon JP or Japan Rabbit URLs.")

(defvar *akiba-monthly-free-limit* 100
  "Monthly free Canopy Hobby request allowance displayed in the Akiba credit meter.")

(defparameter +akiba-condition-chips+
  '(("箱説あり" . "Box+Manual")
    ("中古" . "Used")
    ("動作確認済" . "Tested")
    ("ジャンク" . "Junk"))
  "Quick Japanese condition/collector search modifier chips: alist of (JP-TOKEN . EN-LABEL).")

(defvar *akiba-glossary*
  '(("game boy color" . "ゲームボーイカラー")
    ("gameboy color" . "ゲームボーイカラー")
    ("game boy advance sp" . "ゲームボーイアドバンスSP")
    ("game boy advance" . "ゲームボーイアドバンス")
    ("game boy pocket" . "ゲームボーイポケット")
    ("game boy" . "ゲームボーイ")
    ("super famicom" . "スーパーファミコン")
    ("famicom" . "ファミコン")
    ("nintendo 64" . "ニンテンドウ64")
    ("pc engine" . "PCエンジン")
    ("sega saturn" . "セガサターン")
    ("dreamcast" . "ドリームキャスト")
    ("neo geo" . "ネオジオ")
    ("wonderswan" . "ワンダースワン")
    ("boxed" . "箱説あり")
    ("complete in box" . "箱説あり")
    ("cib" . "箱説あり")
    ("used" . "中古")
    ("tested" . "動作確認済")
    ("working" . "動作確認済")
    ("junk" . "ジャンク")
    ("for parts" . "ジャンク")
    ("artbook" . "画集")
    ("art book" . "画集")
    ("guidebook" . "攻略本")
    ("blue" . "ブルー")
    ("red" . "レッド")
    ("purple" . "パープル")
    ("clear" . "クリア"))
  "Editable English-to-Japanese hobby/retro glossary applied before/with Avalon query expansion.")

;;; ---------------------------------------------------------------------------
;;; 2. Domain Models
;;; ---------------------------------------------------------------------------

(defclass akiba-item ()
  ((asin :initarg :asin :initform "" :accessor item-asin
         :documentation "Amazon Standard Identification Number (e.g. B000034DN7).")
   (jp-title :initarg :jp-title :initform "" :accessor item-jp-title
             :documentation "Original Japanese product title from Amazon Japan.")
   (en-title :initarg :en-title :initform "" :accessor item-en-title
             :documentation "English translated product title (empty if untranslated).")
   (jpy-price :initarg :jpy-price :initform nil :accessor item-jpy-price
              :documentation "Integer or numeric JPY price, or NIL if unavailable.")
   (currency :initarg :currency :initform "JPY" :accessor item-currency
             :documentation "Currency code returned by Canopy (normally JPY).")
   (price-display :initarg :price-display :initform "" :accessor item-price-display
                  :documentation "Raw formatted price string returned by Canopy.")
   (rating :initarg :rating :initform nil :accessor item-rating
           :documentation "Average star rating float (0.0..5.0) or NIL.")
   (ratings-total :initarg :ratings-total :initform 0 :accessor item-ratings-total
                  :documentation "Total customer review count.")
   (is-prime :initarg :is-prime :initform nil :accessor item-is-prime
             :documentation "Non-NIL when Amazon Japan Prime eligible.")
   (sponsored-p :initarg :sponsored-p :initform nil :accessor item-sponsored-p
                :documentation "Non-NIL when listing is a sponsored ad.")
   (is-new :initarg :is-new :initform nil :accessor item-is-new
           :documentation "Non-NIL when primary offer is New.")
   (is-in-stock :initarg :is-in-stock :initform t :accessor item-is-in-stock
                :documentation "Non-NIL when item is currently in stock.")
   (url :initarg :url :initform "" :accessor item-url
        :documentation "Canonical Amazon Japan DP product URL.")
   (main-image-url :initarg :main-image-url :initform "" :accessor item-main-image-url
                   :documentation "Primary product image URL.")
   (image-urls :initarg :image-urls :initform nil :accessor item-image-urls
               :documentation "List of gallery image URLs.")
   (seller :initarg :seller :initform "" :accessor item-seller
           :documentation "Merchant or seller display name.")
   (jp-bullets :initarg :jp-bullets :initform nil :accessor item-jp-bullets
               :documentation "Original Japanese feature bullet strings.")
   (en-bullets :initarg :en-bullets :initform nil :accessor item-en-bullets
               :documentation "Translated English feature bullet strings.")
   (jp-specs :initarg :jp-specs :initform nil :accessor item-jp-specs
             :documentation "Original Japanese technical specification (KEY . VALUE) pairs.")
   (en-specs :initarg :en-specs :initform nil :accessor item-en-specs
             :documentation "Translated English technical specification (KEY . VALUE) pairs.")
   (detail-loaded-p :initarg :detail-loaded-p :initform nil :accessor item-detail-loaded-p
                    :documentation "Non-NIL once lazy /product detail has been populated.")
   (ocr-notes :initarg :ocr-notes :initform nil :accessor item-ocr-notes
              :documentation "Alist of (IMAGE-INDEX . TRANSLATED-OCR-TEXT) from Vision OCR.")
   (fetched-at :initarg :fetched-at :initform 0 :accessor item-fetched-at
               :documentation "Universal time timestamp when this item was fetched.")
   (from-cache-p :initarg :from-cache-p :initform nil :accessor item-from-cache-p
                 :documentation "Non-NIL when served from the local disk cache."))
  (:documentation "Normalized Amazon Japan product record for Akiba."))

(defun make-akiba-item (&key (asin "") (jp-title "") (en-title "") jpy-price
                          (currency "JPY") (price-display "") rating (ratings-total 0)
                          is-prime sponsored-p is-new (is-in-stock t) url
                          (main-image-url "") image-urls (seller "")
                          jp-bullets en-bullets jp-specs en-specs
                          detail-loaded-p ocr-notes (fetched-at (get-universal-time))
                          from-cache-p)
  "Construct an AKIBA-ITEM with normalized canonical DP URL and gallery list."
  (let* ((clean-asin (string-trim '(#\Space #\Tab #\Newline #\Return) (or asin "")))
         (canon-url (if (and (stringp url) (plusp (length url)))
                        url
                        (if (plusp (length clean-asin))
                            (clean-amazon-jp-url clean-asin)
                            "")))
         (imgs (cond
                 (image-urls image-urls)
                 ((and (stringp main-image-url) (plusp (length main-image-url)))
                  (list main-image-url))
                 (t nil))))
    (make-instance 'akiba-item
                   :asin clean-asin
                   :jp-title (or jp-title "")
                   :en-title (or en-title "")
                   :jpy-price jpy-price
                   :currency (or currency "JPY")
                   :price-display (or price-display "")
                   :rating rating
                   :ratings-total (or ratings-total 0)
                   :is-prime (not (null is-prime))
                   :sponsored-p (not (null sponsored-p))
                   :is-new (not (null is-new))
                   :is-in-stock (not (null is-in-stock))
                   :url canon-url
                   :main-image-url (or main-image-url (first imgs) "")
                   :image-urls imgs
                   :seller (or seller "")
                   :jp-bullets jp-bullets
                   :en-bullets en-bullets
                   :jp-specs jp-specs
                   :en-specs en-specs
                   :detail-loaded-p (not (null detail-loaded-p))
                   :ocr-notes ocr-notes
                   :fetched-at fetched-at
                   :from-cache-p (not (null from-cache-p)))))

(defun item-display-title (item)
  "Return English translated title for ITEM when available, else its Japanese title."
  (let ((en (item-en-title item)))
    (if (and (stringp en) (plusp (length en)))
        en
        (item-jp-title item))))

(defclass akiba-search-result ()
  ((query-en :initarg :query-en :initform "" :accessor search-query-en
             :documentation "Original user search string.")
   (query-jp :initarg :query-jp :initform "" :accessor search-query-jp
             :documentation "Japanese query sent to Canopy.")
   (jp-variants :initarg :jp-variants :initform nil :accessor search-jp-variants
                :documentation "List of 1..4 candidate Japanese queries for chip switching.")
   (items :initarg :items :initform nil :accessor search-items
          :documentation "List of AKIBA-ITEM results.")
   (page :initarg :page :initform 1 :accessor search-page
         :documentation "1-based pagination index.")
   (has-next-p :initarg :has-next-p :initform nil :accessor search-has-next-p
               :documentation "Non-NIL when another results page is available.")
   (fetched-at :initarg :fetched-at :initform 0 :accessor search-fetched-at
               :documentation "Universal time timestamp when this search ran.")
   (from-cache-p :initarg :from-cache-p :initform nil :accessor search-from-cache-p
                 :documentation "Non-NIL when served from disk cache.")
   (translated-p :initarg :translated-p :initform nil :accessor search-translated-p
                 :documentation "Non-NIL when titles were translated via Avalon."))
  (:documentation "Search response bundle pairing English/Japanese queries with AKIBA-ITEMs."))

(defun make-akiba-search-result (&key (query-en "") (query-jp "") jp-variants items
                                   (page 1) has-next-p
                                   (fetched-at (get-universal-time))
                                   from-cache-p translated-p)
  "Construct an AKIBA-SEARCH-RESULT."
  (make-instance 'akiba-search-result
                 :query-en (or query-en "")
                 :query-jp (or query-jp "")
                 :jp-variants jp-variants
                 :items items
                 :page (max 1 (or page 1))
                 :has-next-p (not (null has-next-p))
                 :fetched-at fetched-at
                 :from-cache-p (not (null from-cache-p))
                 :translated-p (not (null translated-p))))

(defclass akiba-basket-entry ()
  ((asin :initarg :asin :initform "" :accessor basket-entry-asin
         :documentation "ASIN of the basketed item.")
   (qty :initarg :qty :initform 1 :accessor basket-entry-qty
        :documentation "Positive integer quantity.")
   (item :initarg :item :initform nil :accessor basket-entry-item
         :documentation "Cached AKIBA-ITEM snapshot."))
  (:documentation "One line item in the local Japan Rabbit consolidated basket."))

(defun make-akiba-basket-entry (asin &key (qty 1) item)
  "Construct an AKIBA-BASKET-ENTRY for ASIN."
  (make-instance 'akiba-basket-entry
                 :asin asin :qty (max 1 qty) :item item))

(defclass akiba-watchlist-entry ()
  ((asin :initarg :asin :initform "" :accessor watch-entry-asin
         :documentation "Watched ASIN.")
   (added-at :initarg :added-at :initform 0 :accessor watch-entry-added-at
             :documentation "Universal time when first added.")
   (last-jpy :initarg :last-jpy :initform nil :accessor watch-entry-last-jpy
             :documentation "Most recently observed JPY price.")
   (last-usd :initarg :last-usd :initform nil :accessor watch-entry-last-usd
             :documentation "Most recently observed USD price.")
   (price-history :initarg :price-history :initform nil :accessor watch-entry-price-history
                  :documentation "List of (TIMESTAMP JPY USD) snapshots, newest first.")
   (item :initarg :item :initform nil :accessor watch-entry-item
         :documentation "Cached AKIBA-ITEM snapshot."))
  (:documentation "Bookmarked Amazon Japan item with passive price history."))

(defun make-akiba-watchlist-entry (asin &key (added-at (get-universal-time))
                                          last-jpy last-usd price-history item)
  "Construct an AKIBA-WATCHLIST-ENTRY for ASIN."
  (make-instance 'akiba-watchlist-entry
                 :asin asin :added-at added-at
                 :last-jpy last-jpy :last-usd last-usd
                 :price-history price-history :item item))

(defclass akiba-saved-search ()
  ((label :initarg :label :initform "" :accessor saved-search-label
          :documentation "Human-readable saved search label.")
   (query-en :initarg :query-en :initform "" :accessor saved-search-query-en
             :documentation "English query text.")
   (query-jp :initarg :query-jp :initform "" :accessor saved-search-query-jp
             :documentation "Japanese query text.")
   (saved-at :initarg :saved-at :initform 0 :accessor saved-search-saved-at
             :documentation "Universal time timestamp when saved."))
  (:documentation "Saved bilingual search preset in Akiba."))

(defun make-akiba-saved-search (query-en query-jp &key label (saved-at (get-universal-time)))
  "Construct an AKIBA-SAVED-SEARCH."
  (make-instance 'akiba-saved-search
                 :label (or label (if (plusp (length query-en)) query-en query-jp))
                 :query-en (or query-en "")
                 :query-jp (or query-jp "")
                 :saved-at saved-at))

;;; ---------------------------------------------------------------------------
;;; 3. URL, FX & Japan Rabbit Sliding-Tier Math
;;; ---------------------------------------------------------------------------

(defun clean-amazon-jp-url (asin)
  "Return the clean canonical https://www.amazon.co.jp/dp/ASIN product URL."
  (format nil "https://www.amazon.co.jp/dp/~A"
          (string-trim '(#\Space #\Tab #\Newline #\Return) (or asin ""))))

(defun japan-rabbit-home-url ()
  "Return the official Japan Rabbit web dashboard URL."
  "https://japanrabbit.com/")

(defun contains-japanese-p (text)
  "Return T if TEXT contains any Hiragana, Katakana, or CJK Ideograph character."
  (and (stringp text)
       (loop for ch across text
             for code = (char-code ch)
             thereis (or (<= #x3040 code #x309F)   ; Hiragana
                         (<= #x30A0 code #x30FF)   ; Katakana
                         (<= #x4E00 code #x9FFF)   ; CJK Unified Ideographs
                         (<= #xFF66 code #xFF9F))))) ; Halfwidth Katakana

(defun jpy-to-usd (jpy fx-rate &key (markup 0.0d0))
  "Convert JPY amount to USD double-float using FX-RATE (JPY per 1 USD) and optional MARKUP fraction."
  (when (and (realp jpy) (realp fx-rate) (plusp fx-rate))
    (* (/ (float jpy 1.0d0) (float fx-rate 1.0d0))
       (+ 1.0d0 (float (or markup 0.0d0) 1.0d0)))))

(defun format-usd (amount)
  "Format numeric USD AMOUNT cleanly as \"$12.34\", or \"--\" when NIL."
  (if (realp amount)
      (format nil "$~,2F" (float amount 1.0d0))
      "--"))

(defun format-jpy (amount)
  "Format numeric JPY AMOUNT with comma separators as \"JPY 13,180\", or \"--\" when NIL."
  (if (realp amount)
      (format nil "JPY ~:D" (round amount))
      "--"))

(defun japan-rabbit-tier (subtotal-usd)
  "Return (VALUES RATE-FRACTION TIER-LABEL NEXT-THRESHOLD-USD NEXT-TIER-LABEL)
matching Japan Rabbit's published sliding order service fee schedule."
  (let ((sub (float (max 0.0d0 (or subtotal-usd 0.0d0)) 1.0d0)))
    (cond
      ((< sub 80.0d0)
       (values 0.099d0 "9.9% (<$80)" 80.0d0 "6.9% at $80"))
      ((< sub 128.0d0)
       (values 0.069d0 "6.9% ($80-$128)" 128.0d0 "4.8% at $128"))
      ((< sub 208.0d0)
       (values 0.048d0 "4.8% ($128-$208)" 208.0d0 "3.4% at $208"))
      ((< sub 336.0d0)
       (values 0.034d0 "3.4% ($208-$336)" 336.0d0 "2.4% at $336"))
      (t
       (values 0.024d0 "2.4% ($336+)" nil "Lowest tier reached")))))

(defun japan-rabbit-estimate (subtotal-usd item-count &key (shipping-usd 26.0d0) (duty-pct 15.0d0))
  "Compute a detailed Japan Rabbit landed USD cost breakdown plist for SUBTOTAL-USD across ITEM-COUNT items.
Includes sliding service fee ($5 minimum), $1/item fee, ~3.6% payment processing, shipping, and US duty."
  (let* ((sub (float (max 0.0d0 (or subtotal-usd 0.0d0)) 1.0d0))
         (cnt (max 0 (or item-count 0)))
         (ship (if (plusp cnt) (float (max 0.0d0 (or shipping-usd 0.0d0)) 1.0d0) 0.0d0))
         (dpct (float (max 0.0d0 (or duty-pct 0.0d0)) 1.0d0)))
    (multiple-value-bind (rate label next-usd next-label) (japan-rabbit-tier sub)
      (let* ((service-fee (if (plusp sub) (max 5.0d0 (* sub rate)) 0.0d0))
             (per-item-fee (* cnt 1.0d0))
             (pre-tx (+ sub service-fee per-item-fee))
             (tx-fee (* pre-tx 0.036d0))
             (duty-usd (* sub (/ dpct 100.0d0)))
             (total (+ pre-tx tx-fee duty-usd ship)))
        (list :subtotal-usd sub
              :item-count cnt
              :tier-rate rate
              :tier-label label
              :next-tier-usd next-usd
              :next-tier-label next-label
              :service-fee service-fee
              :per-item-fee per-item-fee
              :tx-fee tx-fee
              :duty-usd duty-usd
              :shipping-usd ship
              :total-usd total)))))

(defun basket-japan-rabbit-summary (entries fx-rate &key (shipping-usd 26.0d0) (duty-pct 15.0d0))
  "Compute combined Japan Rabbit cost summary and bundle savings versus ordering each entry solo."
  (let ((sub-jpy 0)
        (total-qty 0)
        (solo-sum 0.0d0))
    (dolist (e entries)
      (let* ((qty (max 1 (basket-entry-qty e)))
             (it (basket-entry-item e))
             (jpy (and it (item-jpy-price it))))
        (incf total-qty qty)
        (when (realp jpy)
          (incf sub-jpy (* (round jpy) qty))
          (let* ((unit-usd (jpy-to-usd jpy fx-rate))
                 (solo (japan-rabbit-estimate unit-usd 1
                                              :shipping-usd shipping-usd
                                              :duty-pct duty-pct)))
            (incf solo-sum (* (getf solo :total-usd) qty))))))
    (let* ((sub-usd (or (jpy-to-usd sub-jpy fx-rate) 0.0d0))
           (combined (japan-rabbit-estimate sub-usd total-qty
                                            :shipping-usd shipping-usd
                                            :duty-pct duty-pct))
           (savings (max 0.0d0 (- solo-sum (getf combined :total-usd)))))
      (append (list :subtotal-jpy sub-jpy
                    :solo-total-usd solo-sum
                    :bundle-savings-usd savings)
              combined))))

;;; ---------------------------------------------------------------------------
;;; 4. Backend CLOS Protocol
;;; ---------------------------------------------------------------------------

(defclass akiba-backend () ()
  (:documentation "Abstract backend protocol for Akiba (Canopy API, Frankfurter FX, Avalon LLM, Images)."))

(defgeneric akiba-fetch-fx (backend)
  (:documentation "Fetch live JPY-per-1-USD exchange rate. Returns (VALUES RATE SOURCE-LABEL)."))

(defgeneric akiba-expand-query (backend english-query &key modifiers)
  (:documentation "Expand ENGLISH-QUERY (+ optional JP MODIFIERS) into Japanese search terms.
Returns (VALUES PRIMARY-JP VARIANTS-LIST AVALON-OK-P)."))

(defgeneric akiba-search-items (backend jp-query &key page)
  (:documentation "Query Amazon Japan search for JP-QUERY at 1-based PAGE. Returns AKIBA-SEARCH-RESULT."))

(defgeneric akiba-fetch-product (backend asin)
  (:documentation "Fetch detailed product info for ASIN on Amazon Japan. Returns AKIBA-ITEM."))

(defgeneric akiba-translate-texts (backend texts)
  (:documentation "Batch-translate list of Japanese strings TEXTS to English.
Returns (VALUES TRANSLATED-LIST AVALON-OK-P)."))

(defgeneric akiba-vision-ocr (backend image-url &key image-path)
  (:documentation "Extract translated English specs from a Japanese product image via Vision LLM.
Returns (VALUES OCR-TEXT AVALON-OK-P)."))

(defgeneric akiba-fetch-image (backend url cache-dir)
  (:documentation "Download or synthesize image for URL into CACHE-DIR and return a GENERIX-IMAGE or NIL."))
