;;;; Akiba — Native Generix Motif/Litho Amazon Japan Browser Application,
;;;; Custom Zero-Alloc Gallery & Tier-Bar Widgets, Presentations, MCP Tools,
;;;; Desktop Commands, and Tier 2 Package Self-Check.

(in-package #:generix.akiba)

;;; ---------------------------------------------------------------------------
;;; 1. Browser Launch & Clipboard Helpers
;;; ---------------------------------------------------------------------------

(defun %akiba-try-firefox-bridge (url)
  (let* ((pref (proto:default-browser-preference))
         (pkg (and (or (string= pref "firefox") (string= pref ""))
                   (find-package :generix.firefox-bridge)))
         (open-fn (and pkg (find-symbol "FIREFOX-OPEN-URL" pkg))))
    (when (and open-fn (fboundp open-fn))
      (ignore-errors (funcall open-fn url)))))

(defun %akiba-launch-browser (backend url)
  "Launch URL in Generix's default browser (Firefox by default) without blocking the compositor."
  (multiple-value-bind (argv label) (proto:browser-command-argv url)
    (declare (ignore label))
    (when argv
      (sb-ext:run-program
       "/usr/bin/env"
       (generix.palette:build-desktop-env-args
        (and backend (hal:backend-display-name backend))
        (and backend (hal:backend-xwayland-display backend))
        argv)
       :wait nil :input nil :output nil :error nil))))

(defun %akiba-open-url (url &key (target :amazon))
  "Open a validated HTTPS URL via *AKIBA-OPEN-URL-FN*, desktop browser, or clipboard fallback."
  (unless (and (stringp url) (> (length url) 8)
               (string-equal "https://" url :end2 8)
               (not (some (lambda (ch) (< (char-code ch) 32)) url)))
    (return-from %akiba-open-url (values nil "Invalid HTTPS URL")))
  (let ((backend (and sess:*active-session* (sess:session-backend sess:*active-session*))))
    (cond
      (*akiba-open-url-fn*
       (funcall *akiba-open-url-fn* url :target target)
       (values t "Opened URL"))
      ((and settings:*auto-save-config-p*
            (or (%akiba-try-firefox-bridge url)
                (ignore-errors (%akiba-launch-browser backend url))))
       (values t "Opening in browser"))
      ((and backend (hal:copy-clipboard-text backend url))
       (values nil "Browser unavailable - URL copied to clipboard"))
      (t (values nil "Copied/ready (no desktop browser attached)")))))

(defun %akiba-copy-text (text)
  "Copy TEXT to the active Wayland clipboard when a live session backend exists."
  (let ((backend (and sess:*active-session* (sess:session-backend sess:*active-session*))))
    (if (and backend (hal:copy-clipboard-text backend text))
        t
        nil)))

;;; ---------------------------------------------------------------------------
;;; 2. Custom Zero-Alloc Widgets (Product Image Gallery Box & JR Tier Bar)
;;; ---------------------------------------------------------------------------

(defclass akiba-image-card (ui:ui-node)
  ((image :initarg :image :initform nil :accessor %ic-image)
   (placeholder :initarg :placeholder :initform "No image" :accessor %ic-placeholder))
  (:default-initargs :min-w 152 :min-h 152)
  (:documentation "Zero-allocation sunken Motif image preview card for product thumbnails/gallery."))

(defmethod ui:ui-measure ((n akiba-image-card) w h)
  (declare (ignore w h))
  (values (ui:ui-min-w n) (ui:ui-min-h n)))

(defun %ak-wake-session ()
  "Wake the active desktop session event loop from a background worker thread."
  (let ((s sess:*active-session*))
    (when (and s (sess:session-backend s))
      (hal:hal-wake (sess:session-backend s)))))

(defmethod ui:ui-render ((n akiba-image-card) c th root)
  (let ((x (ui:ui-draw-x n root)) (y (ui:ui-draw-y n root))
        (w (ui:ui-w n)) (h (ui:ui-h n))
        (im (%ic-image n))
        (r (theme:theme-chrome-ramp th)))
    (when (and (> w 4) (> h 4))
      (ui:paint-bevel c x y w h (theme:theme-well-base th)
                      (theme:bevel-ramp-hi r) (theme:bevel-ramp-lo r)
                      :bevel 2 :sunken-p t)
      (ui:with-widget-clip (c (+ x 2) (+ y 2) (- w 4) (- h 4))
        (if (and im (typep im 'img:generix-image)
                 (plusp (img:image-width im)) (plusp (img:image-height im)))
            (let* ((pad 6)
                   (aw (max 8 (- w (* 2 pad))))
                   (ah (max 8 (- h (* 2 pad))))
                   (iw (img:image-width im))
                   (ih (img:image-height im))
                   (scale (min (/ (float aw 1.0f0) (float iw 1.0f0))
                               (/ (float ah 1.0f0) (float ih 1.0f0))))
                   (dw (max 4 (round (* iw scale))))
                   (dh (max 4 (round (* ih scale))))
                   (dx (+ x (floor (- w dw) 2)))
                   (dy (+ y (floor (- h dh) 2))))
              (generix.ui::vp-blit-image c im dx dy dw dh
                                         (+ x 2) (+ y 2) (+ x w -2) (+ y h -2)))
            (let ((fg (theme:theme-semantic-fg th :muted :surface :well))
                  (lbl (%ic-placeholder n)))
              (canvas:canvas-draw-text c lbl
                                       (+ x 10) (+ y (floor h 2) -6)
                                       fg :font :mono-small)))))))

(defclass akiba-tier-bar (ui:ui-node)
  ((ratio :initarg :ratio :initform 0.0f0 :accessor %tb-ratio)
   (caption :initarg :caption :initform "" :accessor %tb-caption))
  (:default-initargs :min-w 120 :min-h 22)
  (:documentation "Zero-allocation Japan Rabbit sliding-fee tier progress bar."))

(defmethod ui:ui-measure ((n akiba-tier-bar) w h)
  (declare (ignore w h))
  (values (ui:ui-min-w n) (ui:ui-min-h n)))

(defmethod ui:ui-render ((n akiba-tier-bar) c th root)
  (let ((x (ui:ui-draw-x n root)) (y (ui:ui-draw-y n root))
        (w (ui:ui-w n)) (h (ui:ui-h n))
        (ramp (theme:theme-chrome-ramp th)))
    (when (and (> w 8) (> h 6))
      (ui:paint-bevel c x y w h (theme:theme-well-dim-bg th)
                      (theme:bevel-ramp-hi ramp) (theme:bevel-ramp-lo ramp)
                      :bevel 1 :sunken-p t)
      (let* ((r (max 0.0f0 (min 1.0f0 (float (%tb-ratio n) 1.0f0))))
             (inner-w (max 0 (- w 4)))
             (fill-w (round (* inner-w r))))
        (when (plusp fill-w)
          (canvas:canvas-fill-rect c (+ x 2) (+ y 2) fill-w (- h 4) (theme:theme-ok-bg th))
          (canvas:canvas-fill-rect c (+ x 2 (max 0 (- fill-w 2))) (+ y 2) (min 2 fill-w) (- h 4)
                                   (theme:theme-ok-fg th)))
        (let ((cap (%tb-caption n)))
          (when (and (stringp cap) (plusp (length cap)))
            (ui:with-widget-clip (c (+ x 4) y (max 0 (- w 8)) h)
              (canvas:canvas-draw-text c cap (+ x 6) (+ y (floor (- h 11) 2))
                                       (theme:theme-semantic-fg th :fg :surface :well)
                                       :font :mono-small))))))))

(defclass akiba-hero-row (ui:ui-hstack)
  ((hero-gap :initarg :gap :initform 10 :reader %hero-gap))
  (:default-initargs :gap 10 :padding 0)
  (:documentation "Two-column hero row that measures the right wrapped-text column using the remaining width after the fixed gallery column."))

(defmethod ui:ui-measure ((n akiba-hero-row) w h)
  (let* ((kids (ui:ui-active-children n))
         (left (first kids))
         (right (second kids))
         (gap (%hero-gap n)))
    (if (and left right)
        (multiple-value-bind (lw lh) (ui:ui-measure left w h)
          (let ((rw-avail (max 120 (- w lw gap))))
            (multiple-value-bind (rw rh) (ui:ui-measure right rw-avail h)
              (values (+ lw gap rw) (max lh rh)))))
        (call-next-method))))

;;; ---------------------------------------------------------------------------
;;; 3. Akiba Desktop Application (Master-Detail Split + Browse/Watchlist/Basket)
;;; ---------------------------------------------------------------------------

(defvar *akiba-window* nil
  "Active native Generix window hosting the Akiba application, or NIL.")

(defvar *active-akiba-apps* nil
  "List of currently open AKIBA-APP instances polled by POLL-AKIBA.")

(defvar *initial-akiba-backend* nil)
(defvar *initial-akiba-store* nil)

(defclass akiba-app (ui:ui-window-app)
  ((backend :initarg :backend :initform nil :accessor %ak-backend)
   (store :initarg :store :initform nil :accessor akiba-app-store
          :documentation "Backing AKIBA-STORE holding cache, watchlist, saved searches, and basket.")
   (channel :initform (async:make-async-channel) :reader %ak-channel)
   (mode :initarg :mode :initform :browse :accessor akiba-app-mode
         :documentation "Active top mode (:BROWSE, :WATCHLIST, or :BASKET).")
   (hide-sponsored-p :initarg :hide-sponsored-p :initform t :accessor akiba-app-hide-sponsored-p
                     :documentation "When T, filter out sponsored:true listings from Browse results.")
   (active-modifiers :initform nil :accessor %ak-modifiers)
   (last-search :initform nil :accessor %ak-last-search)
   (selected-asin :initform nil :accessor %ak-selected-asin)
   (gallery-index :initform 0 :accessor %ak-gallery-index)
   (status-text :initform "Ready - type an English or Japanese query" :accessor %ak-status-text)
   (busy-p :initform nil :accessor %ak-busy-p)
   (busy-label :initform "" :accessor %ak-busy-label)
   (busy-started-rt :initform 0 :accessor %ak-busy-started-rt)
   (spinner-idx :initform 0 :accessor %ak-spinner-idx)
   (spinner-next-rt :initform 0 :accessor %ak-spinner-next-rt)
   (sync-p :initarg :sync-p :initform nil :accessor %ak-sync-p)
   ;; Widget refs
   (mode-bar :initform nil :accessor %w-mode-bar)
   (search-input :initform nil :accessor %w-search-input)
   (hide-ads-btn :initform nil :accessor %w-hide-ads-btn)
   (chip-bar :initform nil :accessor %w-chip-bar)
   (variant-btns :initform nil :accessor %w-variant-btns)
   (mod-btns :initform nil :accessor %w-mod-btns)
   (master-deck :initform nil :accessor %w-master-deck)
   (browse-table :initform nil :accessor %w-browse-table)
   (watch-table :initform nil :accessor %w-watch-table)
   (saved-table :initform nil :accessor %w-saved-table)
   (basket-table :initform nil :accessor %w-basket-table)
   ;; Right detail widgets
   (basket-card :initform nil :accessor %w-basket-card)
   (tier-bar :initform nil :accessor %w-tier-bar)
   (basket-summary-lbl :initform nil :accessor %w-basket-summary-lbl)
   (basket-breakdown-lbl :initform nil :accessor %w-basket-breakdown-lbl)
   (image-card :initform nil :accessor %w-image-card)
   (gallery-lbl :initform nil :accessor %w-gallery-lbl)
   (en-title-lbl :initform nil :accessor %w-en-title-lbl)
   (jp-title-lbl :initform nil :accessor %w-jp-title-lbl)
   (price-badge :initform nil :accessor %w-price-badge)
   (jpy-badge :initform nil :accessor %w-jpy-badge)
   (jr-badge :initform nil :accessor %w-jr-badge)
   (amz-badge :initform nil :accessor %w-amz-badge)
   (meta-lbl :initform nil :accessor %w-meta-lbl)
   (basket-btn :initform nil :accessor %w-basket-btn)
   (watch-btn :initform nil :accessor %w-watch-btn)
   (ocr-card :initform nil :accessor %w-ocr-card)
   (ocr-lbl :initform nil :accessor %w-ocr-lbl)
   (bullets-lbl :initform nil :accessor %w-bullets-lbl)
   (specs-lbl :initform nil :accessor %w-specs-lbl)
   ;; Bottom readout badges (pre-formatted strings for 0 B steady-state render)
   (status-led :initform nil :accessor %w-status-led)
   (fx-badge :initform nil :accessor %w-fx-badge)
   (avalon-badge :initform nil :accessor %w-avalon-badge)
   (canopy-badge :initform nil :accessor %w-canopy-badge)
   (status-lbl :initform nil :accessor %w-status-lbl))
  (:default-initargs :title "Akiba - Amazon Japan Browser")
  (:documentation "Native Generix Motif desktop browser for Amazon Japan with English translation, USD conversion, and Japan Rabbit basket estimator."))

(defparameter +%ak-spinner-frames+ #("|" "/" "-" "\\")
  "Pre-allocated ASCII spinner frames for busy status animation.")

(defun %ak-set-status (app fmt &rest args)
  (let ((msg (if args (apply #'format nil fmt args) fmt)))
    (setf (%ak-status-text app) msg)
    (when (%w-status-lbl app)
      (setf (ui:ui-label-text (%w-status-lbl app)) msg))
    (when (%w-status-led app)
      (setf (ui:led-state (%w-status-led app))
            (if (%ak-busy-p app) :accent :ok)))
    msg))

(defun %ak-start-busy (app label)
  (let ((now (get-internal-real-time)))
    (setf (%ak-busy-p app) t
          (%ak-busy-label app) label
          (%ak-busy-started-rt app) now
          (%ak-spinner-idx app) 0
          (%ak-spinner-next-rt app) (+ now (floor internal-time-units-per-second 6)))
    (%ak-set-status app "[| 0.0s] ~A" label)))

(defun %ak-elapsed-sec (app)
  (/ (float (max 0 (- (get-internal-real-time) (%ak-busy-started-rt app))) 1.0f0)
     (float internal-time-units-per-second 1.0f0)))

(defun %ak-tick-spinner (app)
  "Advance ASCII spinner and elapsed seconds ONLY while BUSY-P is T (strictly 0 B when idle)."
  (when (%ak-busy-p app)
    (let ((now (get-internal-real-time)))
      (when (>= now (%ak-spinner-next-rt app))
        (setf (%ak-spinner-idx app) (mod (1+ (%ak-spinner-idx app)) 4)
              (%ak-spinner-next-rt app) (+ now (floor internal-time-units-per-second 6)))
        (%ak-set-status app "[~A ~,1Fs] ~A"
                        (svref +%ak-spinner-frames+ (%ak-spinner-idx app))
                        (%ak-elapsed-sec app)
                        (%ak-busy-label app))
        t))))

(defun %ak-find-item-by-asin (app asin)
  (when (and (stringp asin) (plusp (length asin)))
    (let ((store (akiba-app-store app)))
      (or (gethash asin (%store-product-cache store))
          (and (%ak-last-search app)
               (find asin (search-items (%ak-last-search app))
                     :key #'item-asin :test #'string-equal))
          (let ((w (find asin (akiba-store-watchlist store)
                         :key #'watch-entry-asin :test #'string-equal)))
            (and w (watch-entry-item w)))
          (let ((b (find asin (akiba-store-basket store)
                         :key #'basket-entry-asin :test #'string-equal)))
            (and b (basket-entry-item b)))))))

(defun akiba-app-visible-items (app)
  "Return the currently visible list of AKIBA-ITEMs for APP's active mode."
  (let ((store (akiba-app-store app)))
    (case (akiba-app-mode app)
      (:watchlist
       (remove nil (mapcar #'watch-entry-item (akiba-store-watchlist store))))
      (:basket
       (remove nil (mapcar #'basket-entry-item (akiba-store-basket store))))
      (otherwise
       (let ((items (and (%ak-last-search app) (search-items (%ak-last-search app)))))
         (if (akiba-app-hide-sponsored-p app)
             (remove-if #'item-sponsored-p items)
             items))))))

(defun akiba-app-selected-item (app)
  "Return the currently selected AKIBA-ITEM in APP, or NIL."
  (or (%ak-find-item-by-asin app (%ak-selected-asin app))
      (first (akiba-app-visible-items app))))

(defun %truncate-str (s max-len)
  (let ((str (or s "")))
    (if (> (length str) max-len)
        (concatenate 'string (subseq str 0 (max 1 (- max-len 3))) "...")
        str)))

(defun %ak-update-mode-bar (app)
  (let* ((store (akiba-app-store app))
         (w-cnt (length (akiba-store-watchlist store)))
         (b-cnt (akiba-basket-total-qty store))
         (bar (%w-mode-bar app)))
    (when bar
      (setf (ui:segmented-options bar)
            (list (cons :browse "Browse")
                  (cons :watchlist (format nil "Watch (~D)" w-cnt))
                  (cons :basket (format nil "Basket (~D)" b-cnt)))
            (ui:ui-value bar) (akiba-app-mode app)))
    (when (%w-master-deck app)
      (setf (ui:ui-selected-index (%w-master-deck app))
            (case (akiba-app-mode app)
              (:browse 0)
              (:watchlist 1)
              (:basket 2)
              (otherwise 0))))
    (when (%w-chip-bar app)
      (setf (ui:ui-visible-p (%w-chip-bar app)) (eq (akiba-app-mode app) :browse)))
    (when (%w-basket-card app)
      (setf (ui:ui-visible-p (%w-basket-card app)) (eq (akiba-app-mode app) :basket)))))

(defun %ak-update-readout (app)
  (let ((store (akiba-app-store app)))
    (when (%w-fx-badge app)
      (setf (ui:ui-badge-caption (%w-fx-badge app))
            (format nil "FX ~,1F JPY/$ (~A)"
                    (akiba-store-fx-rate store) (akiba-store-fx-source store))))
    (when (%w-avalon-badge app)
      (setf (ui:ui-badge-caption (%w-avalon-badge app))
            (if (%store-avalon-ok-p store) "Avalon: OK" "Avalon: OFFLINE [t retry]")
            (ui:ui-badge-color-role (%w-avalon-badge app))
            (if (%store-avalon-ok-p store) :ok :warn)))
    (when (%w-canopy-badge app)
      (let ((calls (akiba-store-monthly-calls store)))
        (setf (ui:ui-badge-caption (%w-canopy-badge app))
              (format nil "Canopy: ~D/~D mo | ~A"
                      calls *akiba-monthly-free-limit*
                      (if (%store-last-cache-hit-p store) "CACHE" "LIVE"))
              (ui:ui-badge-color-role (%w-canopy-badge app))
              (cond ((>= calls *akiba-monthly-free-limit*) :warn)
                    ((%store-last-cache-hit-p store) :ok)
                    (t :accent)))))))

(defun %ak-update-variant-chips (app)
  (let* ((sr (%ak-last-search app))
         (variants (and sr (search-jp-variants sr)))
         (cur-jp (and sr (search-query-jp sr))))
    (loop for btn in (%w-variant-btns app)
          for idx from 0
          for v = (nth idx variants) do
            (if (and (stringp v) (plusp (length v)))
                (setf (ui:ui-visible-p btn) t
                      (ui:ui-label-text btn) (%truncate-str v 28)
                      (ui:ui-button-latched-p btn) (string= v (or cur-jp "")))
                (setf (ui:ui-visible-p btn) nil))))
  (loop for pair in +akiba-condition-chips+
        for btn in (%w-mod-btns app)
        for jp = (car pair) do
          (setf (ui:ui-button-latched-p btn)
                (not (null (member jp (%ak-modifiers app) :test #'string=))))))

(defun %ak-update-tables (app)
  (let* ((store (akiba-app-store app))
         (fx (akiba-store-fx-rate store)))
    ;; Browse table
    (when (%w-browse-table app)
      (let* ((items (let ((raw (and (%ak-last-search app) (search-items (%ak-last-search app)))))
                      (if (akiba-app-hide-sponsored-p app)
                          (remove-if #'item-sponsored-p raw)
                          raw)))
             (rows (loop for it in items
                         for usd = (jpy-to-usd (item-jpy-price it) fx)
                         for flags = (with-output-to-string (s)
                                       (when (item-is-prime it) (write-string "P " s))
                                       (when (item-sponsored-p it) (write-string "AD " s))
                                       (when (akiba-watched-p store (item-asin it)) (write-string "*W " s))
                                       (when (akiba-basket-in-p store (item-asin it)) (write-string "+B" s)))
                         collect (list it
                                       (%truncate-str (item-display-title it) 44)
                                       (format-usd usd)
                                       (format-jpy (item-jpy-price it))
                                       (if (item-rating it)
                                           (format nil "~,1F (~D)" (item-rating it) (item-ratings-total it))
                                           "--")
                                       (string-trim '(#\Space) flags)))))
        (setf (ui:ui-rows (%w-browse-table app)) rows)))
    ;; Watchlist table
    (when (%w-watch-table app)
      (setf (ui:ui-rows (%w-watch-table app))
            (loop for w in (akiba-store-watchlist store)
                  for it = (watch-entry-item w)
                  when it
                    collect (list it
                                  (%truncate-str (item-display-title it) 42)
                                  (format-usd (or (watch-entry-last-usd w)
                                                  (jpy-to-usd (item-jpy-price it) fx)))
                                  (format-jpy (or (watch-entry-last-jpy w) (item-jpy-price it)))
                                  (format nil "~D" (max 1 (length (watch-entry-price-history w))))))))
    ;; Saved searches table
    (when (%w-saved-table app)
      (setf (ui:ui-rows (%w-saved-table app))
            (loop for s in (akiba-store-saved-searches store)
                  collect (list s
                                (%truncate-str (saved-search-label s) 28)
                                (%truncate-str (saved-search-query-jp s) 28)))))
    ;; Basket table
    (when (%w-basket-table app)
      (setf (ui:ui-rows (%w-basket-table app))
            (loop for b in (akiba-store-basket store)
                  for it = (basket-entry-item b)
                  for qty = (basket-entry-qty b)
                  for unit = (and it (jpy-to-usd (item-jpy-price it) fx))
                  for line = (and unit (* unit qty))
                  when it
                    collect (list b
                                  (%truncate-str (item-display-title it) 38)
                                  (format nil "x~D" qty)
                                  (format-usd unit)
                                  (format-usd line)))))))

(defun %ak-update-basket-card (app)
  (let* ((store (akiba-app-store app))
         (entries (akiba-store-basket store))
         (sum (basket-japan-rabbit-summary entries (akiba-store-fx-rate store)
                                           :shipping-usd (akiba-store-shipping-usd store)
                                           :duty-pct (akiba-store-duty-pct store)))
         (sub-usd (getf sum :subtotal-usd))
         (sub-jpy (getf sum :subtotal-jpy))
         (next-usd (getf sum :next-tier-usd))
         (ratio (cond ((null next-usd) 1.0f0)
                      ((plusp next-usd) (min 1.0f0 (float (/ sub-usd next-usd) 1.0f0)))
                      (t 0.0f0))))
    (when (%w-tier-bar app)
      (setf (%tb-ratio (%w-tier-bar app)) ratio
            (%tb-caption (%w-tier-bar app))
            (if next-usd
                (format nil "Tier ~A  |  Add ~A for ~A"
                        (getf sum :tier-label)
                        (format-usd (max 0.0d0 (- next-usd sub-usd)))
                        (getf sum :next-tier-label))
                (format nil "Tier ~A  |  Best tier unlocked!" (getf sum :tier-label))))
      (ui:ui-invalidate (%w-tier-bar app)))
    (when (%w-basket-summary-lbl app)
      (setf (ui:ui-label-text (%w-basket-summary-lbl app))
            (format nil "Items: ~D  |  Subtotal: ~A (~A)  |  Est. Combined Landed: ~A"
                    (getf sum :item-count)
                    (format-usd sub-usd)
                    (format-jpy sub-jpy)
                    (format-usd (getf sum :total-usd)))))
    (when (%w-basket-breakdown-lbl app)
      (setf (ui:ui-label-text (%w-basket-breakdown-lbl app))
            (format nil "JR Service: ~A + Per-Item: ~A + Tx 3.6%: ~A + Duty (~D%): ~A + Ship: ~A  |  Bundle saves ~A vs solo"
                    (format-usd (getf sum :service-fee))
                    (format-usd (getf sum :per-item-fee))
                    (format-usd (getf sum :tx-fee))
                    (round (akiba-store-duty-pct store))
                    (format-usd (getf sum :duty-usd))
                    (format-usd (getf sum :shipping-usd))
                    (format-usd (getf sum :bundle-savings-usd)))))))

(defun %ak-dispatch-async (app fn)
  "Run FN synchronously in mock/sync mode, or on a background worker thread in live sessions."
  (if (or (%ak-sync-p app) (typep (%ak-backend app) 'mock-akiba-backend))
      (funcall fn)
      (let ((ch (%ak-channel app)))
        (sb-thread:make-thread
         (lambda ()
           (handler-case (funcall fn)
             (error (e)
               (async:channel-post ch (list :error (princ-to-string e)))
               (%ak-wake-session))))
         :name "akiba-worker"))))

(defun %ak-request-image (app url)
  "Load cached GENERIX-IMAGE for URL or trigger a background fetch."
  (when (and (stringp url) (plusp (length url)))
    (let* ((store (akiba-app-store app))
           (hit (gethash url (%store-image-cache store))))
      (if hit
          hit
          (progn
            (%ak-dispatch-async
             app
             (lambda ()
               (let ((im (akiba-fetch-image (%ak-backend app) url
                                            (merge-pathnames "images/" (akiba-store-cache-dir store)))))
                 (when im
                   (setf (gethash url (%store-image-cache store)) im)
                   (async:channel-post (%ak-channel app) (list :image url im))
                   (%ak-wake-session)))))
            (gethash url (%store-image-cache store)))))))

(defun %ak-update-detail (app)
  (let* ((store (akiba-app-store app))
         (fx (akiba-store-fx-rate store))
         (item (akiba-app-selected-item app)))
    (%ak-update-basket-card app)
    (unless item
      (when (%w-en-title-lbl app)
        (setf (ui:ui-label-text (%w-en-title-lbl app)) "Select an item or enter a search query above."))
      (when (%w-jp-title-lbl app) (setf (ui:ui-label-text (%w-jp-title-lbl app)) ""))
      (when (%w-image-card app)
        (setf (%ic-image (%w-image-card app)) nil
              (%ic-placeholder (%w-image-card app)) "No selection")
        (ui:ui-invalidate (%w-image-card app)))
      (when (%w-ocr-card app) (setf (ui:ui-visible-p (%w-ocr-card app)) nil))
      (when (%w-bullets-lbl app) (setf (ui:ui-label-text (%w-bullets-lbl app)) ""))
      (when (%w-specs-lbl app) (setf (ui:ui-label-text (%w-specs-lbl app)) ""))
      (return-from %ak-update-detail nil))
    (setf (%ak-selected-asin app) (item-asin item))
    (let* ((urls (or (item-image-urls item)
                     (when (plusp (length (item-main-image-url item)))
                       (list (item-main-image-url item)))))
           (img-cnt (max 1 (length urls)))
           (gidx (max 0 (min (1- img-cnt) (%ak-gallery-index app))))
           (cur-url (nth gidx urls))
           (loaded-img (and cur-url (%ak-request-image app cur-url)))
           (usd (jpy-to-usd (item-jpy-price item) fx))
           (card-usd (jpy-to-usd (item-jpy-price item) fx :markup 0.004d0))
           (amz-usd (jpy-to-usd (item-jpy-price item) fx :markup 0.035d0))
           (jr-solo (and usd (japan-rabbit-estimate usd 1
                                                    :shipping-usd (akiba-store-shipping-usd store)
                                                    :duty-pct (akiba-store-duty-pct store))))
           (ocr (cdr (assoc gidx (item-ocr-notes item)))))
      (setf (%ak-gallery-index app) gidx)
      (when (%w-image-card app)
        (setf (%ic-image (%w-image-card app)) loaded-img
              (%ic-placeholder (%w-image-card app)) (if cur-url "Loading..." "No image"))
        (ui:ui-invalidate (%w-image-card app)))
      (when (%w-gallery-lbl app)
        (setf (ui:ui-label-text (%w-gallery-lbl app))
              (format nil "Image ~D / ~D" (1+ gidx) (length urls))))
      (when (%w-en-title-lbl app)
        (setf (ui:ui-label-text (%w-en-title-lbl app)) (item-display-title item)))
      (when (%w-jp-title-lbl app)
        (let* ((disp (item-display-title item))
               (jp (item-jp-title item))
               (show-jp (and (stringp jp) (plusp (length jp)) (not (string= disp jp)))))
          (setf (ui:ui-visible-p (%w-jp-title-lbl app)) show-jp
                (ui:ui-label-text (%w-jp-title-lbl app)) (if show-jp jp ""))))
      (when (%w-price-badge app)
        (setf (ui:ui-badge-caption (%w-price-badge app))
              (format nil "Card ~A (pay JPY)" (format-usd card-usd))))
      (when (%w-jpy-badge app)
        (setf (ui:ui-badge-caption (%w-jpy-badge app)) (format-jpy (item-jpy-price item))))
      (when (%w-jr-badge app)
        (setf (ui:ui-badge-caption (%w-jr-badge app))
              (format nil "JR Solo ~A" (format-usd (and jr-solo (getf jr-solo :total-usd))))))
      (when (%w-amz-badge app)
        (setf (ui:ui-badge-caption (%w-amz-badge app))
              (format nil "Amz FX ~A (~A)"
                      (format-usd amz-usd)
                      (if (and usd amz-usd)
                          (format nil "+~A" (format-usd (- amz-usd card-usd)))
                          "--"))))
      (when (%w-meta-lbl app)
        (setf (ui:ui-label-text (%w-meta-lbl app))
              (format nil "ASIN: ~A  |  Rating: ~A (~D)  |  Seller: ~A  |  ~A"
                      (item-asin item)
                      (if (item-rating item) (format nil "~,1F" (item-rating item)) "--")
                      (item-ratings-total item)
                      (if (plusp (length (item-seller item))) (item-seller item) "Amazon JP")
                      (cond ((item-detail-loaded-p item) "Detail Loaded")
                            (t "Press Enter for full specs & gallery")))))
      (when (%w-basket-btn app)
        (let ((in-b (akiba-basket-in-p store (item-asin item))))
          (setf (ui:ui-label-text (%w-basket-btn app))
                (if in-b "- Basket [b]" "+ Basket [b]")
                (ui:ui-button-latched-p (%w-basket-btn app)) in-b)))
      (when (%w-watch-btn app)
        (let ((in-w (akiba-watched-p store (item-asin item))))
          (setf (ui:ui-label-text (%w-watch-btn app))
                (if in-w "* Watch [w]" "Watch [w]")
                (ui:ui-button-latched-p (%w-watch-btn app)) in-w)))
      (when (%w-ocr-card app)
        (setf (ui:ui-visible-p (%w-ocr-card app)) (and (stringp ocr) (plusp (length ocr)))))
      (when (and (%w-ocr-lbl app) (stringp ocr))
        (setf (ui:ui-label-text (%w-ocr-lbl app)) ocr))
      (when (%w-bullets-lbl app)
        (let ((buls (or (item-en-bullets item) (item-jp-bullets item))))
          (setf (ui:ui-label-text (%w-bullets-lbl app))
                (if buls
                    (format nil "~{- ~A~^~%~}" buls)
                    (if (item-detail-loaded-p item)
                        "(No feature bullets listed on Amazon Japan.)"
                        "Press Enter on this row to lazily fetch full Japanese specs, highlights, and gallery images (1 Canopy credit, cached 7 days).")))))
      (when (%w-specs-lbl app)
        (let* ((specs (or (item-en-specs item) (item-jp-specs item)))
               (jr-line (if jr-solo
                            (format nil "Japan Rabbit Solo: ~A service (~A) + $1 item + ~A tx + ~A duty (~D%) + ~A ship = ~A"
                                    (format-usd (getf jr-solo :service-fee))
                                    (getf jr-solo :tier-label)
                                    (format-usd (getf jr-solo :tx-fee))
                                    (format-usd (getf jr-solo :duty-usd))
                                    (round (akiba-store-duty-pct store))
                                    (format-usd (getf jr-solo :shipping-usd))
                                    (format-usd (getf jr-solo :total-usd)))
                            "Price unavailable for Japan Rabbit estimate."))
               (spec-lines (loop for (k . v) in specs collect (format nil "~A: ~A" k v))))
          (setf (ui:ui-label-text (%w-specs-lbl app))
                (format nil "~{~A~^~%~}" (append spec-lines (list "" jr-line)))))))))

(defun %ak-sync-all (app)
  (%ak-update-mode-bar app)
  (%ak-update-readout app)
  (%ak-update-variant-chips app)
  (%ak-update-tables app)
  (%ak-update-detail app)
  (when (ui:ui-app-root app)
    (ui:ui-invalidate (ui:ui-app-root app) :layout t)))

;;; ---------------------------------------------------------------------------
;;; 4. User Actions (Search, Lazy Product Fetch, Vision OCR, Basket, Watchlist)
;;; ---------------------------------------------------------------------------

(defun akiba-app-set-mode (app mode)
  "Switch APP's top mode to :BROWSE, :WATCHLIST, or :BASKET."
  (setf (akiba-app-mode app) mode)
  (let ((vis (akiba-app-visible-items app)))
    (when (and vis (not (find (%ak-selected-asin app) vis :key #'item-asin :test #'string-equal)))
      (setf (%ak-selected-asin app) (item-asin (first vis))
            (%ak-gallery-index app) 0)))
  (%ak-sync-all app)
  mode)

(defun akiba-app-submit-search (app &key query force raw-jp-p)
  "Submit an English or Japanese search from APP (using the search input if QUERY is omitted)."
  (let* ((q (string-trim '(#\Space #\Tab #\Newline)
                         (or query (and (%w-search-input app) (ui:ui-value (%w-search-input app))) "")))
         (mods (copy-list (%ak-modifiers app))))
    (when (zerop (length q))
      (%ak-set-status app "Enter a search query first")
      (return-from akiba-app-submit-search nil))
    (when (and (%w-search-input app) (not raw-jp-p))
      (setf (ui:ui-value (%w-search-input app)) q))
    (setf (akiba-app-mode app) :browse)
    (%ak-start-busy app (format nil "Expanding ~S -> JP via Avalon..." q))
    (%ak-dispatch-async
     app
     (lambda ()
       (let* ((ch (%ak-channel app))
              (res (akiba-run-search
                    (akiba-app-store app) q
                    :backend (%ak-backend app)
                    :modifiers mods
                    :force force
                    :raw-jp-p raw-jp-p
                    :on-progress (lambda (msg)
                                   (async:channel-post ch (list :progress msg))
                                   (%ak-wake-session))
                    :on-raw-results (lambda (sr)
                                      (async:channel-post ch (list :search-raw sr))
                                      (%ak-wake-session))
                    :on-chunk (lambda (sr done total)
                                (async:channel-post ch (list :search-chunk sr done total))
                                (%ak-wake-session)))))
         (async:channel-post ch (list :search res))
         (%ak-wake-session))))
    (when (or (%ak-sync-p app) (typep (%ak-backend app) 'mock-akiba-backend))
      (%ak-drain-channel app))
    (%ak-last-search app)))

(defun akiba-app-select-asin (app asin &key fetch-detail force)
  "Select ASIN in APP, optionally triggering a lazy Canopy /product fetch."
  (setf (%ak-selected-asin app) asin
        (%ak-gallery-index app) 0)
  (let ((item (%ak-find-item-by-asin app asin)))
    (when (and fetch-detail (stringp asin) (plusp (length asin))
               (or force (not (and item (item-detail-loaded-p item)))))
      (%ak-start-busy app (format nil "Fetching detail for ~A..." asin))
      (%ak-dispatch-async
       app
       (lambda ()
         (let* ((ch (%ak-channel app))
                (det (akiba-ensure-product
                      (akiba-app-store app) asin
                      :backend (%ak-backend app)
                      :force force
                      :on-progress (lambda (msg)
                                     (async:channel-post ch (list :progress msg))
                                     (%ak-wake-session)))))
           (async:channel-post ch (list :product det))
           (%ak-wake-session))))
      (when (or (%ak-sync-p app) (typep (%ak-backend app) 'mock-akiba-backend))
        (%ak-drain-channel app))))
  (%ak-sync-all app)
  (akiba-app-selected-item app))

(defun akiba-app-toggle-watch (app &optional item)
  "Toggle watchlist membership for ITEM (or APP's selected item)."
  (let ((it (or item (akiba-app-selected-item app))))
    (when it
      (let ((now-in (akiba-watch-toggle (akiba-app-store app) it)))
        (%ak-set-status app "~A ~A"
                        (if now-in "Saved to Watchlist:" "Removed from Watchlist:")
                        (item-asin it))
        (%ak-sync-all app)
        now-in))))

(defun akiba-app-toggle-basket (app &optional item)
  "Toggle Japan Rabbit basket membership for ITEM (or APP's selected item)."
  (let ((it (or item (akiba-app-selected-item app)))
        (store (akiba-app-store app)))
    (when it
      (if (akiba-basket-in-p store (item-asin it))
          (progn
            (akiba-basket-remove store (item-asin it))
            (%ak-set-status app "Removed ~A from Japan Rabbit Basket" (item-asin it))
            (%ak-sync-all app)
            nil)
          (progn
            (akiba-basket-add store it :qty 1)
            (%ak-set-status app "Added ~A to Japan Rabbit Basket" (item-asin it))
            (%ak-sync-all app)
            t)))))

(defun akiba-app-run-ocr (app &key force)
  "Run Qwen4 Vision OCR on the currently visible gallery image of APP's selected item."
  (let ((it (akiba-app-selected-item app))
        (idx (%ak-gallery-index app)))
    (unless it
      (%ak-set-status app "Select an item before running Vision OCR")
      (return-from akiba-app-run-ocr nil))
    (%ak-start-busy app (format nil "Running Vision OCR on ~A image ~D..." (item-asin it) (1+ idx)))
    (%ak-dispatch-async
     app
     (lambda ()
       (multiple-value-bind (text ok)
           (akiba-run-vision-ocr (akiba-app-store app) it idx
                                 :backend (%ak-backend app) :force force)
         (async:channel-post (%ak-channel app) (list :ocr (item-asin it) idx text ok))
         (%ak-wake-session))))
    (when (or (%ak-sync-p app) (typep (%ak-backend app) 'mock-akiba-backend))
      (%ak-drain-channel app))
    (cdr (assoc idx (item-ocr-notes it)))))

(defun %ak-drain-channel (app)
  "Drain async worker replies on the desktop thread. Allocates 0 B when channel is empty."
  (let ((msgs (async:channel-drain (%ak-channel app))))
    (unless msgs
      (return-from %ak-drain-channel nil))
    (dolist (msg msgs)
      (case (first msg)
        (:progress
         (let ((lbl (second msg)))
           (setf (%ak-busy-label app) lbl)
           (%ak-set-status app "[~A ~,1Fs] ~A"
                           (svref +%ak-spinner-frames+ (%ak-spinner-idx app))
                           (%ak-elapsed-sec app) lbl)))
        (:search-raw
         (let ((res (second msg)))
           (setf (%ak-last-search app) res
                 (%ak-gallery-index app) 0)
           (let ((vis (akiba-app-visible-items app)))
             (setf (%ak-selected-asin app) (and vis (item-asin (first vis)))))
           (let ((lbl (format nil "Loaded ~D items for ~A - translating titles via Avalon..."
                              (length (akiba-app-visible-items app))
                              (search-query-jp res))))
             (setf (%ak-busy-label app) lbl)
             (%ak-set-status app "[~A ~,1Fs] ~A"
                             (svref +%ak-spinner-frames+ (%ak-spinner-idx app))
                             (%ak-elapsed-sec app) lbl))))
        (:search-chunk
         (destructuring-bind (_tag res done total) msg
           (declare (ignore _tag))
           (setf (%ak-last-search app) res)
           (let ((lbl (format nil "Translated ~D/~D titles via Avalon..." done total)))
             (setf (%ak-busy-label app) lbl)
             (%ak-set-status app "[~A ~,1Fs] ~A"
                             (svref +%ak-spinner-frames+ (%ak-spinner-idx app))
                             (%ak-elapsed-sec app) lbl))))
        (:search
         (let ((res (second msg))
               (elapsed (%ak-elapsed-sec app)))
           (setf (%ak-last-search app) res
                 (%ak-busy-p app) nil
                 (%ak-gallery-index app) 0)
           (let ((vis (akiba-app-visible-items app)))
             (unless (and (%ak-selected-asin app)
                          (find (%ak-selected-asin app) vis :key #'item-asin :test #'string-equal))
               (setf (%ak-selected-asin app) (and vis (item-asin (first vis))))))
           (%ak-set-status app "~D results for ~A (~A, ~,1Fs)"
                           (length (akiba-app-visible-items app))
                           (search-query-jp res)
                           (if (search-from-cache-p res) "cache" "live Canopy")
                           elapsed)))
        (:product
         (let ((det (second msg))
               (elapsed (%ak-elapsed-sec app)))
           (setf (%ak-busy-p app) nil)
           (when (%ak-last-search app)
             (let ((slot (find (item-asin det) (search-items (%ak-last-search app))
                               :key #'item-asin :test #'string-equal)))
               (when slot
                 (setf (item-detail-loaded-p slot) t
                       (item-en-title slot) (item-en-title det)
                       (item-rating slot) (or (item-rating det) (item-rating slot))
                       (item-ratings-total slot) (if (plusp (item-ratings-total det))
                                                     (item-ratings-total det)
                                                     (item-ratings-total slot))
                       (item-image-urls slot) (item-image-urls det)
                       (item-jp-bullets slot) (item-jp-bullets det)
                       (item-en-bullets slot) (item-en-bullets det)
                       (item-jp-specs slot) (item-jp-specs det)
                       (item-en-specs slot) (item-en-specs det)
                       (item-seller slot) (item-seller det)
                       (item-ocr-notes slot) (item-ocr-notes det)))))
           (%ak-set-status app "Loaded detail for ~A (~A, ~,1Fs)"
                           (item-asin det)
                           (if (item-from-cache-p det) "cache" "live Canopy")
                           elapsed)))
        (:ocr
         (destructuring-bind (_tag asin idx _text ok-p) msg
           (declare (ignore _tag _text))
           (let ((elapsed (%ak-elapsed-sec app)))
             (setf (%ak-busy-p app) nil)
             (%ak-set-status app "~A Vision OCR for ~A image ~D (~,1Fs)"
                             (if ok-p "Completed" "Fallback") asin (1+ idx) elapsed))))
        (:image nil)
        (:error
         (setf (%ak-busy-p app) nil)
         (%ak-set-status app "Error: ~A" (second msg)))))
    (%ak-sync-all app)
    t))

(defun poll-akiba (&optional session)
  "Zero-allocation session poller draining async Akiba worker channels and animating the busy spinner."
  (let ((any nil))
    (dolist (app *active-akiba-apps* any)
      (let ((changed (or (%ak-drain-channel app)
                         (%ak-tick-spinner app))))
        (when changed
          (setf any t)
          (when session
            (dolist (w (sess:session-native-windows session))
              (when (eq app (win:native-window-app w))
                (setf (win:native-window-dirty-p w) t)
                (return)))))))))

;;; ---------------------------------------------------------------------------
;;; 5. UI Tree Construction & Keyboard Grammar
;;; ---------------------------------------------------------------------------

(defun %ak-build-ui-tree (app &key (initial-query "Game Boy Color boxed blue"))
  "Construct and attach the Akiba Motif UI tree onto APP (used on initial open and live hot-reload)."
  (let* ((mode-bar (make-instance 'ui:ui-segmented-bar
                                  :options '((:browse . "Browse")
                                             (:watchlist . "Watch (0)")
                                             (:basket . "Basket (0)"))
                                  :value (akiba-app-mode app)
                                  :on-change (lambda (bar val)
                                               (declare (ignore bar))
                                               (akiba-app-set-mode app val))))
         (search-input (make-instance 'ui:ui-text-input
                                      :value initial-query
                                      :weight 1))
         (search-btn (make-instance 'ui:ui-button
                                    :label "Search"
                                    :primary t
                                    :hint "Expand EN->JP via Avalon and search Amazon Japan"
                                    :on-click (lambda () (akiba-app-submit-search app))))
         (hide-ads-btn (make-instance 'ui:ui-button
                                      :label "Hide Ads"
                                      :latched (akiba-app-hide-sponsored-p app)
                                      :hint "Filter out sponsored:true listings"
                                      :on-click (lambda ()
                                                  (setf (akiba-app-hide-sponsored-p app)
                                                        (not (akiba-app-hide-sponsored-p app))
                                                        (ui:ui-button-latched-p (%w-hide-ads-btn app))
                                                        (akiba-app-hide-sponsored-p app))
                                                  (%ak-sync-all app))))
         (refresh-btn (make-instance 'ui:ui-button
                                     :label "Refresh [r]"
                                     :hint "Bypass disk cache and fetch live Canopy data"
                                     :on-click (lambda ()
                                                 (if (eq (akiba-app-mode app) :browse)
                                                     (akiba-app-submit-search app :force t)
                                                     (let ((it (akiba-app-selected-item app)))
                                                       (when it
                                                         (akiba-app-select-asin app (item-asin it)
                                                                                :fetch-detail t :force t)))))))
         (toolbar (ui:ui-toolbar mode-bar search-input search-btn hide-ads-btn refresh-btn))
         ;; Query variant chips (3 slots) + JP condition modifier chips (4 slots)
         (var-btns (loop for i below 3
                         collect (let ((idx i))
                                   (make-instance 'ui:ui-button
                                                  :label ""
                                                  :visible-p nil
                                                  :font :mono-small
                                                  :on-click (lambda ()
                                                              (let* ((sr (%ak-last-search app))
                                                                     (v (and sr (nth idx (search-jp-variants sr)))))
                                                                (when v
                                                                  (akiba-app-submit-search app :query v :raw-jp-p t))))))))
         (mod-btns (loop for (jp . en) in +akiba-condition-chips+
                         collect (let ((tok jp))
                                   (make-instance 'ui:ui-button
                                                  :label (format nil "+~A" en)
                                                  :font :mono-small
                                                  :hint (format nil "Toggle JP modifier ~A" tok)
                                                  :on-click (lambda ()
                                                              (if (member tok (%ak-modifiers app) :test #'string=)
                                                                  (setf (%ak-modifiers app)
                                                                        (remove tok (%ak-modifiers app) :test #'string=))
                                                                  (push tok (%ak-modifiers app)))
                                                              (%ak-update-variant-chips app)
                                                              (%ak-set-status app "Modifiers: ~{~A~^ ~}"
                                                                              (or (%ak-modifiers app) '("(none)"))))))))
         (chip-bar (make-instance 'ui:ui-hstack
                                  :gap 4 :padding 4
                                  :children (append (list (ui:ui-lbl "JP:" :color-role :muted :font :mono-small))
                                                    var-btns
                                                    (list (ui:ui-lbl "Chips:" :color-role :muted :font :mono-small))
                                                    mod-btns)))
         ;; Master Deck Pages
         (browse-table (make-instance 'ui:ui-table
                                      :headers '("Item" "USD" "JPY" "Rating" "Flags")
                                      :column-weights '(5 1.4 1.8 1.5 1.1)
                                      :fit-viewport-p t
                                      :weight 1
                                      :action (lambda (tbl)
                                                (let ((obj (ui:ui-value tbl)))
                                                  (when (typep obj 'akiba-item)
                                                    (akiba-app-select-asin app (item-asin obj) :fetch-detail nil))))
                                      :on-row-activate (lambda (tbl obj &optional col)
                                                         (declare (ignore tbl col))
                                                         (when (typep obj 'akiba-item)
                                                           (akiba-app-select-asin app (item-asin obj) :fetch-detail t)))))
         (watch-table (make-instance 'ui:ui-table
                                     :headers '("Watched Item" "USD" "JPY" "Snaps")
                                     :column-weights '(5 1.5 1.8 1.0)
                                     :fit-viewport-p t
                                     :weight 2
                                     :action (lambda (tbl)
                                               (let ((obj (ui:ui-value tbl)))
                                                 (when (typep obj 'akiba-item)
                                                   (akiba-app-select-asin app (item-asin obj) :fetch-detail nil))))
                                     :on-row-activate (lambda (tbl obj &optional col)
                                                        (declare (ignore tbl col))
                                                        (when (typep obj 'akiba-item)
                                                          (akiba-app-select-asin app (item-asin obj) :fetch-detail t)))))
         (saved-table (make-instance 'ui:ui-table
                                     :headers '("Saved Search" "JP Query")
                                     :column-weights '(2 3)
                                     :fit-viewport-p t
                                     :weight 1
                                     :on-row-activate (lambda (tbl obj &optional col)
                                                        (declare (ignore tbl col))
                                                        (when (typep obj 'akiba-saved-search)
                                                          (akiba-app-submit-search app
                                                                                   :query (saved-search-query-jp obj)
                                                                                   :raw-jp-p t)))))
         (save-search-btn (make-instance 'ui:ui-button
                                         :label "Save Current Search"
                                         :font :mono-small
                                         :on-click (lambda ()
                                                     (let ((sr (%ak-last-search app)))
                                                       (if sr
                                                           (progn
                                                             (akiba-save-search (akiba-app-store app)
                                                                                (search-query-en sr)
                                                                                (search-query-jp sr))
                                                             (%ak-set-status app "Saved search: ~A" (search-query-jp sr))
                                                             (%ak-sync-all app))
                                                           (%ak-set-status app "Run a search before saving"))))))
         (watch-page (ui:ui-col :gap 6 :padding 4 :weight 1
                                (make-instance 'ui:ui-scroll-view :well-p t :weight 2 :children (list watch-table))
                                (make-instance 'ui:ui-section-card
                                               :title "Saved Searches"
                                               :header-actions (list save-search-btn)
                                               :weight 1
                                               :children (list (make-instance 'ui:ui-scroll-view
                                                                              :well-p t :weight 1 :children (list saved-table))))))
         (basket-table (make-instance 'ui:ui-table
                                      :headers '("Basket Item" "Qty" "Unit" "Line")
                                      :column-weights '(5 0.9 1.4 1.5)
                                      :fit-viewport-p t
                                      :weight 1
                                      :action (lambda (tbl)
                                                (let ((obj (ui:ui-value tbl)))
                                                  (when (typep obj 'akiba-basket-entry)
                                                    (akiba-app-select-asin app (basket-entry-asin obj) :fetch-detail nil))))))
         (qty-dec-btn (make-instance 'ui:ui-button :label "- Qty" :font :mono-small
                                     :on-click (lambda ()
                                                 (let* ((asin (%ak-selected-asin app))
                                                        (b (and asin (find asin (akiba-store-basket (akiba-app-store app))
                                                                           :key #'basket-entry-asin :test #'string-equal))))
                                                   (when b
                                                     (akiba-basket-set-qty (akiba-app-store app) asin (1- (basket-entry-qty b)))
                                                     (%ak-sync-all app))))))
         (qty-inc-btn (make-instance 'ui:ui-button :label "+ Qty" :font :mono-small
                                     :on-click (lambda ()
                                                 (let* ((asin (%ak-selected-asin app))
                                                        (b (and asin (find asin (akiba-store-basket (akiba-app-store app))
                                                                           :key #'basket-entry-asin :test #'string-equal))))
                                                   (when b
                                                     (akiba-basket-set-qty (akiba-app-store app) asin (1+ (basket-entry-qty b)))
                                                     (%ak-sync-all app))))))
         (basket-page (ui:ui-col :gap 6 :padding 4 :weight 1
                                 (ui:ui-row :gap 6 qty-dec-btn qty-inc-btn
                                            (ui:ui-lbl "Consolidate items for lower Japan Rabbit fee tier"
                                                       :color-role :muted :font :mono-small :weight 1))
                                 (make-instance 'ui:ui-scroll-view :well-p t :weight 1 :children (list basket-table))))
         (master-deck (make-instance 'ui:ui-deck
                                     :selected-index 0
                                     :weight 1
                                     :children (list (make-instance 'ui:ui-scroll-view
                                                                    :well-p t :weight 1 :children (list browse-table))
                                                     watch-page
                                                     basket-page)))
         ;; Right Detail Widgets
         (tier-bar (make-instance 'akiba-tier-bar))
         (basket-summary-lbl (make-instance 'ui:ui-wrapped-label :text "" :color-role :fg))
         (basket-breakdown-lbl (make-instance 'ui:ui-wrapped-label :text "" :color-role :muted :font :mono-small))
         (copy-all-btn (make-instance 'ui:ui-button
                                      :label "Copy URLs"
                                      :primary t
                                      :on-click (lambda ()
                                                  (let ((urls (akiba-basket-dp-urls (akiba-app-store app))))
                                                    (%akiba-copy-text urls)
                                                    (%ak-set-status app "Copied ~D clean DP URL(s) for Japan Rabbit"
                                                                    (length (akiba-store-basket (akiba-app-store app))))))))
         (open-jr-btn (make-instance 'ui:ui-button
                                     :label "Japan Rabbit"
                                     :on-click (lambda ()
                                                 (multiple-value-bind (_ok msg)
                                                     (%akiba-open-url (japan-rabbit-home-url) :target :japan-rabbit)
                                                   (declare (ignore _ok))
                                                   (%ak-set-status app "Japan Rabbit: ~A" msg)))))
         (basket-card (make-instance 'ui:ui-section-card
                                     :title "Japan Rabbit Consolidated Order"
                                     :header-actions (list copy-all-btn open-jr-btn)
                                     :visible-p nil
                                     :well-body-p t
                                     :children (list tier-bar basket-summary-lbl basket-breakdown-lbl)))
         ;; Product Hero
         (image-card (make-instance 'akiba-image-card))
         (gallery-lbl (ui:ui-lbl "Image 0 / 0" :color-role :muted :font :mono-small))
         (prev-img-btn (make-instance 'ui:ui-button :label "<" :font :mono-small
                                      :on-click (lambda ()
                                                  (decf (%ak-gallery-index app))
                                                  (when (minusp (%ak-gallery-index app)) (setf (%ak-gallery-index app) 0))
                                                  (%ak-update-detail app))))
         (next-img-btn (make-instance 'ui:ui-button :label ">" :font :mono-small
                                      :on-click (lambda ()
                                                  (incf (%ak-gallery-index app))
                                                  (%ak-update-detail app))))
         (ocr-btn (make-instance 'ui:ui-button :label "Vision OCR [v]" :font :mono-small
                                 :hint "Send current product image to chungus2 Qwen4 Vision"
                                 :on-click (lambda () (akiba-app-run-ocr app))))
         (en-title-lbl (make-instance 'ui:ui-wrapped-label :text "" :color-role :fg))
         (jp-title-lbl (make-instance 'ui:ui-wrapped-label :text "" :color-role :muted :font :mono-small))
         (price-badge (make-instance 'ui:ui-badge :caption "Card --" :color-role :ok :surface :pill))
         (jpy-badge (make-instance 'ui:ui-badge :caption "JPY --" :color-role :num :surface :sunken-well))
         (jr-badge (make-instance 'ui:ui-badge :caption "JR Solo --" :color-role :kw :surface :sunken-well))
         (amz-badge (make-instance 'ui:ui-badge :caption "Amz FX --" :color-role :warn :surface :sunken-well))
         (meta-lbl (make-instance 'ui:ui-wrapped-label :text "" :color-role :muted :font :mono-small))
         (basket-btn (make-instance 'ui:ui-button :label "+ Basket [b]" :primary t
                                    :on-click (lambda () (akiba-app-toggle-basket app))))
         (watch-btn (make-instance 'ui:ui-button :label "Watch [w]"
                                   :on-click (lambda () (akiba-app-toggle-watch app))))
         (copy-dp-btn (make-instance 'ui:ui-button :label "Copy [c]"
                                     :on-click (lambda ()
                                                 (let ((it (akiba-app-selected-item app)))
                                                   (when it
                                                     (let ((u (clean-amazon-jp-url (item-asin it))))
                                                       (%akiba-copy-text u)
                                                       (%ak-set-status app "Copied ~A" u)))))))
         (open-amz-btn (make-instance 'ui:ui-button :label "Open [o]"
                                      :on-click (lambda ()
                                                  (let ((it (akiba-app-selected-item app)))
                                                    (when it
                                                      (multiple-value-bind (_ok msg)
                                                          (%akiba-open-url (clean-amazon-jp-url (item-asin it)) :target :amazon)
                                                        (declare (ignore _ok))
                                                        (%ak-set-status app "~A (~A)" msg (item-asin it))))))))
         (retry-tr-btn (make-instance 'ui:ui-button :label "Tr [t]" :font :mono-small
                                      :on-click (lambda ()
                                                  (let ((it (akiba-app-selected-item app)))
                                                    (when it
                                                      (akiba-app-select-asin app (item-asin it) :fetch-detail t :force nil))))))
         (hero-left (ui:ui-col :gap 4
                               image-card
                               (ui:ui-row :gap 4 prev-img-btn gallery-lbl next-img-btn)
                               ocr-btn))
         (hero-right (ui:ui-col :gap 5 :weight 1
                                en-title-lbl
                                jp-title-lbl
                                (ui:ui-row :gap 6 price-badge jpy-badge)
                                (ui:ui-row :gap 6 jr-badge amz-badge)
                                meta-lbl))
         (hero-row (make-instance 'akiba-hero-row :gap 10 :padding 0
                                  :children (list hero-left hero-right)))
         (action-bar (ui:ui-row :gap 6 :padding 2
                                basket-btn watch-btn copy-dp-btn open-amz-btn retry-tr-btn))
         (ocr-lbl (make-instance 'ui:ui-wrapped-label :text "" :color-role :kw :font :mono-small))
         (ocr-card (make-instance 'ui:ui-section-card
                                  :title "Qwen4 Vision Infographic OCR"
                                  :visible-p nil
                                  :well-body-p t
                                  :children (list ocr-lbl)))
         (bullets-lbl (make-instance 'ui:ui-wrapped-label :text "" :color-role :fg))
         (bullets-card (make-instance 'ui:ui-section-card
                                      :title "Translated Highlights"
                                      :well-body-p t
                                      :children (list bullets-lbl)))
         (specs-lbl (make-instance 'ui:ui-wrapped-label :text "" :color-role :fg :font :mono-small))
         (specs-card (make-instance 'ui:ui-section-card
                                    :title "Specifications & Japan Rabbit Breakdown"
                                    :well-body-p t
                                    :children (list specs-lbl)))
         (detail-body (ui:ui-col :gap 8 :padding 12
                                 basket-card
                                 hero-row
                                 action-bar
                                 ocr-card
                                 bullets-card
                                 specs-card))
         (detail-scroll (make-instance 'ui:ui-scroll-view :shrink-p t :weight 1 :children (list detail-body)))
         (split (make-instance 'ui:ui-split-pane
                               :orientation :horizontal
                               :ratio 0.46f0
                               :preserve-ratio-p t
                               :weight 1
                               :children (list master-deck detail-scroll)))
         ;; Bottom Readout Strip
         (status-led (make-instance 'ui:ui-status-led :state :ok :size 8))
         (fx-badge (make-instance 'ui:ui-badge :caption "FX --" :color-role :ok :surface :sunken-well))
         (avalon-badge (make-instance 'ui:ui-badge :caption "Avalon: OK" :color-role :ok :surface :sunken-well))
         (canopy-badge (make-instance 'ui:ui-badge :caption "Canopy: 0/100 mo" :color-role :accent :surface :sunken-well))
         (status-lbl (ui:ui-lbl (%ak-status-text app) :color-role :well :font :mono-small :weight 1 :shrink-p t))
         (readout (make-instance 'ui:ui-readout-strip
                                 :children (list status-led fx-badge avalon-badge canopy-badge status-lbl))))
    (setf (%w-mode-bar app) mode-bar
          (%w-status-led app) status-led
          (%w-search-input app) search-input
          (%w-hide-ads-btn app) hide-ads-btn
          (%w-chip-bar app) chip-bar
          (%w-variant-btns app) var-btns
          (%w-mod-btns app) mod-btns
          (%w-master-deck app) master-deck
          (%w-browse-table app) browse-table
          (%w-watch-table app) watch-table
          (%w-saved-table app) saved-table
          (%w-basket-table app) basket-table
          (%w-basket-card app) basket-card
          (%w-tier-bar app) tier-bar
          (%w-basket-summary-lbl app) basket-summary-lbl
          (%w-basket-breakdown-lbl app) basket-breakdown-lbl
          (%w-image-card app) image-card
          (%w-gallery-lbl app) gallery-lbl
          (%w-en-title-lbl app) en-title-lbl
          (%w-jp-title-lbl app) jp-title-lbl
          (%w-price-badge app) price-badge
          (%w-jpy-badge app) jpy-badge
          (%w-jr-badge app) jr-badge
          (%w-amz-badge app) amz-badge
          (%w-meta-lbl app) meta-lbl
          (%w-basket-btn app) basket-btn
          (%w-watch-btn app) watch-btn
          (%w-ocr-card app) ocr-card
          (%w-ocr-lbl app) ocr-lbl
          (%w-bullets-lbl app) bullets-lbl
          (%w-specs-lbl app) specs-lbl
          (%w-fx-badge app) fx-badge
          (%w-avalon-badge app) avalon-badge
          (%w-canopy-badge app) canopy-badge
          (%w-status-lbl app) status-lbl)
    (ui:ui-attach (ui:ui-app-root app)
                  (ui:ui-col :gap 0 :padding 0 toolbar chip-bar split readout))
    (%ak-sync-all app)))

(defmethod initialize-instance :after ((app akiba-app) &key)
  (akiba-ensure-cjk-font-fallback)
  (unless (%ak-backend app)
    (setf (%ak-backend app) (or *initial-akiba-backend* (%akiba-active-backend))))
  (unless (akiba-app-store app)
    (setf (akiba-app-store app) (or *initial-akiba-store* (akiba-ensure-store))))
  (pushnew app *active-akiba-apps*)
  (sess:register-session-poller :akiba 'poll-akiba)
  (%ak-build-ui-tree app))

(defmethod win:app-window-closing :after ((app akiba-app) win)
  (setf *active-akiba-apps* (remove app *active-akiba-apps*))
  (when (null *active-akiba-apps*)
    (sess:unregister-session-poller :akiba))
  (when (eq *akiba-window* win)
    (setf *akiba-window* nil)))

(defun %ak-step-selection (app delta)
  (let* ((vis (akiba-app-visible-items app))
         (n (length vis)))
    (when (plusp n)
      (let* ((cur (or (position (%ak-selected-asin app) vis :key #'item-asin :test #'string-equal) 0))
             (next (max 0 (min (1- n) (+ cur delta))))
             (target (nth next vis)))
        (akiba-app-select-asin app (item-asin target) :fetch-detail nil)))))

(defmethod win:app-handle-key ((app akiba-app) win eng kc ks mods state)
  (declare (ignore win eng))
  (let* ((root (ui:ui-app-root app))
         (focused (and root (ui:ui-focused-node root)))
         (in-search (and focused (eq focused (%w-search-input app)))))
    ;; Enter inside search box submits search immediately
    (when (and in-search (= state 1) (member ks '(#xff0d #xff8d)))
      (akiba-app-submit-search app)
      (return-from win:app-handle-key t))
    ;; Escape blurs search input back to keyboard navigation
    (when (and in-search (= state 1) (= ks #xff1b))
      (ui:ui-focus root (%w-browse-table app))
      (return-from win:app-handle-key t))
    (when (and (not in-search) (= state 1) (zerop (logand mods 12)))
      (case ks
        (#x002f ; /
         (ui:ui-focus root (%w-search-input app))
         (return-from win:app-handle-key t))
        ((#x006a #xff54) ; j / Down
         (%ak-step-selection app 1)
         (return-from win:app-handle-key t))
        ((#x006b #xff52) ; k / Up
         (%ak-step-selection app -1)
         (return-from win:app-handle-key t))
        ((#xff0d #xff8d) ; Enter -> lazy detail fetch
         (let ((it (akiba-app-selected-item app)))
           (when it (akiba-app-select-asin app (item-asin it) :fetch-detail t)))
         (return-from win:app-handle-key t))
        (#x0031 (akiba-app-set-mode app :browse) (return-from win:app-handle-key t))
        (#x0032 (akiba-app-set-mode app :watchlist) (return-from win:app-handle-key t))
        (#x0033 (akiba-app-set-mode app :basket) (return-from win:app-handle-key t))
        (#x0062 (akiba-app-toggle-basket app) (return-from win:app-handle-key t)) ; b
        (#x0077 (akiba-app-toggle-watch app) (return-from win:app-handle-key t))  ; w
        (#x0076 (akiba-app-run-ocr app) (return-from win:app-handle-key t))       ; v
        (#x0072 (akiba-app-submit-search app :force t) (return-from win:app-handle-key t)) ; r
        (#x0074 ; t -> retry detail/translation
         (let ((it (akiba-app-selected-item app)))
           (when it (akiba-app-select-asin app (item-asin it) :fetch-detail t)))
         (return-from win:app-handle-key t))
        (#x0063 ; c -> copy clean DP URL
         (let ((it (akiba-app-selected-item app)))
           (when it
             (let ((u (clean-amazon-jp-url (item-asin it))))
               (%akiba-copy-text u)
               (%ak-set-status app "Copied ~A" u))))
         (return-from win:app-handle-key t))
        (#x006f ; o -> open Amazon JP
         (let ((it (akiba-app-selected-item app)))
           (when it
             (multiple-value-bind (_ok msg)
                 (%akiba-open-url (clean-amazon-jp-url (item-asin it)) :target :amazon)
               (declare (ignore _ok))
               (%ak-set-status app "~A (~A)" msg (item-asin it)))))
         (return-from win:app-handle-key t))
        (#x004a ; J -> open Japan Rabbit
         (multiple-value-bind (_ok msg) (%akiba-open-url (japan-rabbit-home-url) :target :japan-rabbit)
           (declare (ignore _ok))
           (%ak-set-status app "Japan Rabbit: ~A" msg))
         (return-from win:app-handle-key t))
        (#x005b ; [
         (decf (%ak-gallery-index app))
         (when (minusp (%ak-gallery-index app)) (setf (%ak-gallery-index app) 0))
         (%ak-update-detail app)
         (return-from win:app-handle-key t))
        (#x005d ; ]
         (incf (%ak-gallery-index app))
         (%ak-update-detail app)
         (return-from win:app-handle-key t))))
    (call-next-method)))

;;; ---------------------------------------------------------------------------
;;; 6. Presentations, Object Inspector & Agentic Serialization
;;; ---------------------------------------------------------------------------

(defmethod proto:present-object ((it akiba-item))
  (values 'akiba-item
          (format nil "~A (~A)" (item-display-title it) (format-jpy (item-jpy-price it)))))

(defmethod proto:present-object ((w akiba-watchlist-entry))
  (values 'akiba-watchlist-entry
          (format nil "Watch ~A (~A)" (watch-entry-asin w) (format-usd (watch-entry-last-usd w)))))

(defmethod proto:present-object ((b akiba-basket-entry))
  (values 'akiba-basket-entry
          (format nil "Basket x~D ~A" (basket-entry-qty b) (basket-entry-asin b))))

(defmethod proto:inspect-object ((it akiba-item) (body generix.apps::item-list))
  (let* ((store (akiba-ensure-store))
         (usd (jpy-to-usd (item-jpy-price it) (akiba-store-fx-rate store))))
    (generix.apps::show-rows body
      (list (format nil "ASIN: ~A" (item-asin it))
            (format nil "English Title: ~A" (item-display-title it))
            (format nil "Japanese Title: ~A" (item-jp-title it))
            (format nil "Price: ~A (~A)" (format-usd usd) (format-jpy (item-jpy-price it)))
            (format nil "Rating: ~A (~D reviews)"
                    (if (item-rating it) (format nil "~,1F" (item-rating it)) "--")
                    (item-ratings-total it))
            (format nil "Seller: ~A" (item-seller it))
            (format nil "Clean URL: ~A" (clean-amazon-jp-url (item-asin it)))))))

;;; ---------------------------------------------------------------------------
;;; 7. MCP Tools (Shared Store + Workbench MCP Bridge Registration)
;;; ---------------------------------------------------------------------------

(defun %mcp-jobj (&rest pairs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on pairs by #'cddr do
      (setf (gethash k ht) v))
    ht))

(defun %mcp-item-json (it fx-rate)
  (let ((usd (jpy-to-usd (item-jpy-price it) fx-rate)))
    (%mcp-jobj
     "asin" (item-asin it)
     "en_title" (item-display-title it)
     "jp_title" (item-jp-title it)
     "jpy" (item-jpy-price it)
     "usd" (and usd (/ (round (* usd 100.0d0)) 100.0d0))
     "rating" (item-rating it)
     "ratings_total" (item-ratings-total it)
     "is_prime" (if (item-is-prime it) t :false)
     "sponsored" (if (item-sponsored-p it) t :false)
     "seller" (item-seller it)
     "url" (clean-amazon-jp-url (item-asin it))
     "detail_loaded" (if (item-detail-loaded-p it) t :false))))

(defun akiba-mcp-search (args &key (store (akiba-ensure-store)) backend)
  "MCP handler for akiba_search: expand English query via Avalon and search Canopy Amazon Japan."
  (let* ((query (or (and (hash-table-p args) (gethash "query" args)) ""))
         (hide-ads (if (and (hash-table-p args) (nth-value 1 (gethash "hide_sponsored" args)))
                       (not (member (gethash "hide_sponsored" args) '(nil :false)))
                       t))
         (force (and (hash-table-p args) (eq (gethash "force" args) t)))
         (res (akiba-run-search store query :backend backend :force force))
         (fx (akiba-store-fx-rate store))
         (items (if hide-ads
                    (remove-if #'item-sponsored-p (search-items res))
                    (search-items res))))
    (%mcp-jobj
     "query_en" (search-query-en res)
     "query_jp" (search-query-jp res)
     "jp_variants" (coerce (search-jp-variants res) 'vector)
     "fx_rate" fx
     "from_cache" (if (search-from-cache-p res) t :false)
     "monthly_canopy_calls" (akiba-store-monthly-calls store)
     "items" (coerce (mapcar (lambda (it) (%mcp-item-json it fx)) items) 'vector))))

(defun akiba-mcp-product (args &key (store (akiba-ensure-store)) backend)
  "MCP handler for akiba_product: lazily fetch/cache ASIN details and Japan Rabbit solo estimate."
  (let* ((asin (or (and (hash-table-p args) (gethash "asin" args)) ""))
         (force (and (hash-table-p args) (eq (gethash "force" args) t)))
         (it (akiba-ensure-product store asin :backend backend :force force))
         (fx (akiba-store-fx-rate store))
         (usd (jpy-to-usd (item-jpy-price it) fx))
         (jr (and usd (japan-rabbit-estimate usd 1
                                             :shipping-usd (akiba-store-shipping-usd store)
                                             :duty-pct (akiba-store-duty-pct store)))))
    (%mcp-jobj
     "item" (%mcp-item-json it fx)
     "en_bullets" (coerce (or (item-en-bullets it) (item-jp-bullets it)) 'vector)
     "image_urls" (coerce (item-image-urls it) 'vector)
     "japan_rabbit_solo_usd" (and jr (/ (round (* (getf jr :total-usd) 100.0d0)) 100.0d0))
     "japan_rabbit_tier" (and jr (getf jr :tier-label))
     "monthly_canopy_calls" (akiba-store-monthly-calls store))))

(defun akiba-mcp-watchlist (args &key (store (akiba-ensure-store)) backend)
  "MCP handler for akiba_watchlist: list, add, or remove watched ASINs."
  (let* ((action (or (and (hash-table-p args) (gethash "action" args)) "list"))
         (asin (and (hash-table-p args) (gethash "asin" args)))
         (fx (akiba-store-fx-rate store)))
    (cond
      ((and (string-equal action "add") (stringp asin) (plusp (length asin)))
       (let ((it (or (gethash asin (%store-product-cache store))
                     (akiba-ensure-product store asin :backend backend))))
         (unless (akiba-watched-p store asin)
           (akiba-watch-toggle store it))))
      ((and (string-equal action "remove") (stringp asin) (plusp (length asin)))
       (when (akiba-watched-p store asin)
         (akiba-watch-toggle store (make-akiba-item :asin asin)))))
    (%mcp-jobj
     "count" (length (akiba-store-watchlist store))
     "items" (coerce (loop for w in (akiba-store-watchlist store)
                           for it = (watch-entry-item w)
                           when it collect (%mcp-item-json it fx))
                     'vector))))

(defun akiba-mcp-basket (args &key (store (akiba-ensure-store)) backend)
  "MCP handler for akiba_basket: inspect/modify the Japan Rabbit basket and compute tier savings."
  (let* ((action (or (and (hash-table-p args) (gethash "action" args)) "list"))
         (asin (and (hash-table-p args) (gethash "asin" args)))
         (qty (or (and (hash-table-p args) (gethash "qty" args)) 1))
         (fx (akiba-store-fx-rate store)))
    (cond
      ((and (string-equal action "add") (stringp asin) (plusp (length asin)))
       (let ((it (or (gethash asin (%store-product-cache store))
                     (akiba-ensure-product store asin :backend backend))))
         (akiba-basket-add store it :qty qty)))
      ((and (string-equal action "remove") (stringp asin) (plusp (length asin)))
       (akiba-basket-remove store asin)))
    (let ((sum (basket-japan-rabbit-summary (akiba-store-basket store) fx
                                            :shipping-usd (akiba-store-shipping-usd store)
                                            :duty-pct (akiba-store-duty-pct store))))
      (%mcp-jobj
       "item_count" (getf sum :item-count)
       "subtotal_jpy" (getf sum :subtotal-jpy)
       "subtotal_usd" (/ (round (* (getf sum :subtotal-usd) 100.0d0)) 100.0d0)
       "tier_label" (getf sum :tier-label)
       "total_landed_usd" (/ (round (* (getf sum :total-usd) 100.0d0)) 100.0d0)
       "bundle_savings_usd" (/ (round (* (getf sum :bundle-savings-usd) 100.0d0)) 100.0d0)
       "dp_urls" (akiba-basket-dp-urls store)))))

(defun %register-akiba-mcp-tools ()
  (let ((reg (find-symbol "REGISTER-WORKBENCH-MCP-TOOL" :generix.workbench)))
    (when (and reg (fboundp reg))
      (funcall reg
               "akiba_search"
               "Search Amazon Japan (amazon.co.jp) in English via Akiba (Avalon EN->JP expansion + cached Canopy REST + USD conversion)."
               (%mcp-jobj "type" "object"
                          "properties" (%mcp-jobj
                                        "query" (%mcp-jobj "type" "string" "description" "English or Japanese search query.")
                                        "hide_sponsored" (%mcp-jobj "type" "boolean" "description" "Hide sponsored listings (default true).")
                                        "force" (%mcp-jobj "type" "boolean" "description" "Bypass 24h cache (default false)."))
                          "required" #("query"))
               (lambda (wb args) (declare (ignore wb)) (akiba-mcp-search args)))
      (funcall reg
               "akiba_product"
               "Fetch or read cached Amazon Japan product detail by ASIN with translated English bullets and Japan Rabbit landed USD estimate."
               (%mcp-jobj "type" "object"
                          "properties" (%mcp-jobj
                                        "asin" (%mcp-jobj "type" "string" "description" "Amazon Japan ASIN.")
                                        "force" (%mcp-jobj "type" "boolean" "description" "Bypass 7d cache (default false)."))
                          "required" #("asin"))
               (lambda (wb args) (declare (ignore wb)) (akiba-mcp-product args)))
      (funcall reg
               "akiba_watchlist"
               "List, add, or remove items on Akiba's local Amazon Japan watchlist."
               (%mcp-jobj "type" "object"
                          "properties" (%mcp-jobj
                                        "action" (%mcp-jobj "type" "string" "enum" #("list" "add" "remove"))
                                        "asin" (%mcp-jobj "type" "string")))
               (lambda (wb args) (declare (ignore wb)) (akiba-mcp-watchlist args)))
      (funcall reg
               "akiba_basket"
               "List, add, or remove items in Akiba's multi-item Japan Rabbit consolidated basket and calculate sliding-tier fee savings."
               (%mcp-jobj "type" "object"
                          "properties" (%mcp-jobj
                                        "action" (%mcp-jobj "type" "string" "enum" #("list" "add" "remove"))
                                        "asin" (%mcp-jobj "type" "string")
                                        "qty" (%mcp-jobj "type" "integer")))
               (lambda (wb args) (declare (ignore wb)) (akiba-mcp-basket args))))))

(%register-akiba-mcp-tools)
(akiba-ensure-cjk-font-fallback)

(defun %ak-upgrade-live-apps ()
  "Rebuild open Akiba window widget trees cleanly on Tier 2 live hot-reload while preserving session state."
  (dolist (app *active-akiba-apps*)
    (ignore-errors
      (let ((cur-q (or (and (%w-search-input app) (ui:ui-value (%w-search-input app)))
                       "Game Boy Color boxed blue")))
        (%ak-build-ui-tree app :initial-query cur-q)
        (when (and sess:*active-session* (ui:ui-app-root app))
          (dolist (w (sess:session-native-windows sess:*active-session*))
            (when (eq app (win:native-window-app w))
              (setf (win:native-window-dirty-p w) t))))))))

(%ak-upgrade-live-apps)

;;; ---------------------------------------------------------------------------
;;; 8. Desktop Registration, Commands & Tier 2 Package Self-Check
;;; ---------------------------------------------------------------------------

(proto:define-application akiba (:title "Akiba - Amazon Japan Browser" :default-activity :dev)
  "Native Generix Amazon Japan browser with English translation, USD conversion, Vision OCR, and Japan Rabbit basket estimator."
  (make-instance 'akiba-app))

(defun launch-akiba (&key backend store query)
  "Open or focus the native Akiba Amazon Japan browser window, optionally running QUERY."
  (let ((*initial-akiba-backend* backend)
        (*initial-akiba-store* store))
    (let ((w (sess:open-session-tool 'akiba :existing *akiba-window*)))
      (when w
        (setf *akiba-window* w)
        (let ((app (win:native-window-app w)))
          (when (and (typep app 'akiba-app) (stringp query) (plusp (length query)))
            (akiba-app-submit-search app :query query))))
      w)))

(proto:define-command open-akiba ((object proto:presentation-object)) ()
  "Open or focus the native Akiba Amazon Japan browser window."
  (launch-akiba :query (when (stringp object) object)))

(proto:define-command toggle-akiba ((object proto:presentation-object)) ()
  "Toggle the native Akiba Amazon Japan browser window open or closed."
  (declare (ignore object))
  (let ((s sess:*active-session*))
    (when s
      (let ((w *akiba-window*))
        (if (and w (win:native-window-live-p w)
                 (member w (sess:session-native-windows s)))
            (progn
              (proto:invoke-command 'generix.session:close-window (win:window-entry w))
              (setf *akiba-window* nil)
              nil)
            (launch-akiba))))))

(defun %propagate-akiba-slot-docstrings ()
  "Propagate CLOS slot :documentation strings onto exported reader/accessor generic functions."
  (dolist (cname '(akiba-item akiba-search-result akiba-basket-entry
                   akiba-watchlist-entry akiba-saved-search
                   mock-akiba-backend akiba-store akiba-app))
    (let ((cls (find-class cname nil)))
      (when cls
        (dolist (slot (sb-mop:class-direct-slots cls))
          (let ((doc (documentation slot t)))
            (when (and (stringp doc) (plusp (length doc)))
              (dolist (r (sb-mop:slot-definition-readers slot))
                (when (and (symbolp r) (fboundp r) (null (documentation r 'function)))
                  (setf (documentation r 'function) doc))))))))))

(%propagate-akiba-slot-docstrings)

(defun akiba-package-self-check ()
  "Run an offline Tier 2 worker self-check of Akiba models, Japan Rabbit math, cache, and headless UI."
  (let* ((bk (make-instance 'mock-akiba-backend))
         (st (make-akiba-store :persist-p nil))
         (sr (akiba-run-search st "Game Boy Color boxed blue" :backend bk))
         (items (remove-if #'item-sponsored-p (search-items sr))))
    (assert (>= (length items) 3) () "Expected >= 3 non-sponsored mock results")
    (let* ((first-it (first items))
           (det (akiba-ensure-product st (item-asin first-it) :backend bk))
           (jr (japan-rabbit-estimate 100.0d0 2)))
      (assert (item-detail-loaded-p det) () "Expected lazy detail to load")
      (assert (= (length (item-en-bullets det)) 3) () "Expected translated bullets")
      (assert (< (abs (- (getf jr :tier-rate) 0.069d0)) 1d-6) () "Expected 6.9% JR tier at $100")
      (akiba-watch-toggle st det)
      (akiba-basket-add st det :qty 1)
      (let ((app (make-instance 'akiba-app :backend bk :store st :sync-p t)))
        (assert (ui:ui-app-root app) () "Expected Akiba UI root")
        (win:app-window-closing app nil)))
    (list :ok t :app :akiba :version (akiba-package-version))))
