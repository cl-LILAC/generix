;;;; Akiba — Headless unit, cache, Japan Rabbit math, Avalon fallback, MCP,
;;;; UI interaction, 0 B steady-state idle gate, and Motif Crimson/Parchment visual suite.
;;;; Run from repo root:
;;;;   HOME="$PWD/build/test-home" XDG_CONFIG_HOME="$PWD/build/test-home/.config" \
;;;;     sbcl --noinform --non-interactive --load tests/test-akiba.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.akiba-tests
  (:use #:cl #:generix.ui #:generix.theme #:generix.windows #:generix.protocol
        #:generix.session #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:ak #:generix.akiba)
                    (#:wb #:generix.workbench)
                    (#:notif #:generix.notifications)
                    (#:json #:generix.json)))
(in-package #:generix.akiba-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun pump (s &optional (n 4))
  (dotimes (i n) (session-step s :timeout-ms 10)))

(defun run-unit-tests ()
  ;; 1. Exported docstring audit & Tier 2 self-check
  (let ((missing (wb:audit-exported-docstrings '(:generix.akiba))))
    (check (format nil "All exported symbols in GENERIX.AKIBA carry docstrings (missing: ~S)" missing)
      (null missing)))
  (let ((sc (ak:akiba-package-self-check)))
    (check "Tier 2 akiba-package-self-check succeeds with version 0.1.3"
      (and (getf sc :ok)
           (eq (getf sc :app) :akiba)
           (string= (getf sc :version) (ak:akiba-package-version)))))

  ;; 2. Japan Rabbit sliding-tier fee math & URL/FX helpers
  (check "clean-amazon-jp-url produces canonical DP link"
    (string= (ak:clean-amazon-jp-url " B000034DN7 ")
             "https://www.amazon.co.jp/dp/B000034DN7"))
  (check "contains-japanese-p distinguishes Japanese vs Latin text"
    (and (ak:contains-japanese-p "ゲームボーイカラー")
         (ak:contains-japanese-p "箱説あり")
         (not (ak:contains-japanese-p "Game Boy Color Blue"))))
  (check "Japan Rabbit sliding tiers match published thresholds (9.9% -> 2.4%)"
    (and (< (abs (- (nth-value 0 (ak:japan-rabbit-tier 50.0d0)) 0.099d0)) 1d-6)
         (< (abs (- (nth-value 0 (ak:japan-rabbit-tier 100.0d0)) 0.069d0)) 1d-6)
         (< (abs (- (nth-value 0 (ak:japan-rabbit-tier 150.0d0)) 0.048d0)) 1d-6)
         (< (abs (- (nth-value 0 (ak:japan-rabbit-tier 250.0d0)) 0.034d0)) 1d-6)
         (< (abs (- (nth-value 0 (ak:japan-rabbit-tier 400.0d0)) 0.024d0)) 1d-6)))
  (let ((small (ak:japan-rabbit-estimate 20.0d0 1 :shipping-usd 26.0d0 :duty-pct 15.0d0)))
    (check "Japan Rabbit enforces $5.00 minimum service fee on small orders"
      (< (abs (- (getf small :service-fee) 5.0d0)) 1d-6)))

  ;; 3. Canopy JSON parser (real JP shape)
  (let* ((sample-json "{\"data\":{\"amazonProduct\":{\"asin\":\"B000034DN7\",\"title\":\"ゲームボーイ カラー (ブルー)\",\"price\":{\"value\":13180,\"currency\":\"JPY\",\"display\":\"￥13,180\"},\"isPrime\":false,\"isNew\":true,\"isInStock\":true,\"rating\":3.7,\"ratingsTotal\":91,\"mainImageUrl\":\"https://m.media-amazon.com/images/I/test.jpg\",\"imageUrls\":[\"https://m.media-amazon.com/images/I/test.jpg\",\"https://m.media-amazon.com/images/I/test2.jpg\"],\"featureBullets\":[\"画面：TFT液晶\"],\"technicalSpecifications\":[{\"name\":\"型番\",\"value\":\"CGB-001\"}],\"seller\":{\"name\":\"Retro Akiba\"}}}}")
         (parsed (ak::%parse-canopy-product (json:parse-json sample-json))))
    (check "Canopy product parser decodes JP title, JPY price, bullets, specs, seller & gallery"
      (and (string= (ak:item-asin parsed) "B000034DN7")
           (= (ak:item-jpy-price parsed) 13180)
           (= (length (ak:item-image-urls parsed)) 2)
           (= (length (ak:item-jp-bullets parsed)) 1)
           (string= (ak:item-seller parsed) "Retro Akiba")
           (ak:item-detail-loaded-p parsed))))

  ;; 4. Search, disk cache, lazy /product fetch, credit meter, and persistence round-trip
  (with-temp-dir (dir "akiba-test-" :in "build/")
    (let* ((bk (make-instance 'ak:mock-akiba-backend))
           (st (ak:make-akiba-store :state-dir dir :cache-dir dir :persist-p t))
           (sr1 (ak:akiba-run-search st "Game Boy Color boxed blue" :backend bk))
           (calls-after-search (ak:mock-canopy-call-count bk)))
      (check "Initial search uses 1 Canopy call, expands JP variants, and batch-translates titles"
        (and (= calls-after-search 1)
             (= (ak:akiba-store-monthly-calls st) 1)
             (not (ak:search-from-cache-p sr1))
             (>= (length (ak:search-jp-variants sr1)) 2)
             (some (lambda (it) (search "Game Boy Color" (ak:item-display-title it)))
                   (ak:search-items sr1))
             ;; Lazy detail: search must NOT prefetch /product
             (every (lambda (it) (not (ak:item-detail-loaded-p it))) (ak:search-items sr1))))
      ;; Repeat search hits 24h cache -> 0 Canopy credits
      (let ((sr2 (ak:akiba-run-search st "Game Boy Color boxed blue" :backend bk)))
        (check "Repeat search hits 24h disk cache with 0 extra Canopy calls"
          (and (ak:search-from-cache-p sr2)
               (= (ak:mock-canopy-call-count bk) 1))))
      ;; Lazy product detail fetch -> 1 credit, then 0 on repeat
      (let* ((p1 (ak:akiba-ensure-product st "B000034DN7" :backend bk))
             (p1-live (not (ak:item-from-cache-p p1)))
             (p2 (ak:akiba-ensure-product st "B000034DN7" :backend bk)))
        (check "Lazy /product fetch caches detail + translated bullets/specs for 7d"
          (and (ak:item-detail-loaded-p p1)
               p1-live
               (ak:item-from-cache-p p2)
               (= (ak:mock-canopy-call-count bk) 2)
               (= (ak:akiba-store-monthly-calls st) 2)
               (= (length (ak:item-en-bullets p1)) 3))))
      ;; Vision OCR on gallery image (cached on second call)
      (let ((det (ak:akiba-ensure-product st "B000034DN7" :backend bk)))
        (multiple-value-bind (ocr1 ok1) (ak:akiba-run-vision-ocr st det 0 :backend bk)
          (check "Vision OCR decodes Japanese infographic text and caches it on item"
            (and ok1 (search "Qwen4 Vision OCR" ocr1)
                 (cdr (assoc 0 (ak:item-ocr-notes det)))))))
      ;; Watchlist, Saved Searches & Multi-Item Japan Rabbit Basket savings
      (let ((it1 (ak:akiba-ensure-product st "B000034DN7" :backend bk))
            (it2 (ak:akiba-ensure-product st "B07M9GBC04" :backend bk)))
        (ak:akiba-watch-toggle st it1)
        (ak:akiba-save-search st "Game Boy Color" "ゲームボーイカラー ブルー 箱説あり")
        (ak:akiba-basket-add st it1 :qty 1)
        (ak:akiba-basket-add st it2 :qty 1)
        (let ((sum (ak:basket-japan-rabbit-summary (ak:akiba-store-basket st)
                                                   (ak:akiba-store-fx-rate st))))
          (check "Multi-item Japan Rabbit basket computes combined tier & positive bundle savings"
            (and (= (getf sum :item-count) 2)
                 (> (getf sum :bundle-savings-usd) 20.0d0)
                 (search "B000034DN7" (ak:akiba-basket-dp-urls st))
                 (search "B07M9GBC04" (ak:akiba-basket-dp-urls st))))))
      ;; Reload store from disk and verify persistence
      (let ((st2 (ak:akiba-load-store (ak:make-akiba-store :state-dir dir :cache-dir dir :persist-p t))))
        (check "Disk sexp store reloads monthly counter, watchlist, saved searches & basket cleanly"
          (and (= (ak:akiba-store-monthly-calls st2) (ak:akiba-store-monthly-calls st))
               (ak:akiba-watched-p st2 "B000034DN7")
               (= (length (ak:akiba-store-saved-searches st2)) 1)
               (= (ak:akiba-basket-total-qty st2) 2))))
      ;; Graceful Avalon-offline fallback
      (let* ((bk-off (make-instance 'ak:mock-akiba-backend :avalon-online-p nil))
             (st-off (ak:make-akiba-store :persist-p nil))
             (sr-off (ak:akiba-run-search st-off "Game Boy Color" :backend bk-off)))
        (check "Avalon offline degrades gracefully to glossary JP query + raw JP titles with USD"
          (and (not (ak:search-translated-p sr-off))
               (plusp (length (ak:search-items sr-off)))
               (ak:contains-japanese-p (ak:item-display-title (first (ak:search-items sr-off)))))))
      ;; MCP handlers + Workbench registration
      (let* ((m-search (ak:akiba-mcp-search (let ((h (make-hash-table :test #'equal)))
                                              (setf (gethash "query" h) "Game Boy Color boxed blue")
                                              h)
                                            :store st :backend bk))
             (m-basket (ak:akiba-mcp-basket (make-hash-table :test #'equal) :store st :backend bk))
             (wb-tools (wb:list-workbench-mcp-tools)))
        (check "MCP handlers return structured JSON and register all 4 akiba_* tools in Workbench"
          (and (hash-table-p m-search)
               (plusp (length (gethash "items" m-search)))
               (= (gethash "item_count" m-basket) 2)
               (find "akiba_search" wb-tools :key (lambda (d) (gethash "name" d)) :test #'string=)
               (find "akiba_product" wb-tools :key (lambda (d) (gethash "name" d)) :test #'string=)
               (find "akiba_watchlist" wb-tools :key (lambda (d) (gethash "name" d)) :test #'string=)
               (find "akiba_basket" wb-tools :key (lambda (d) (gethash "name" d)) :test #'string=)))))))

(defun run-session-and-visual-tests ()
  (let* ((saved-theme (theme-name (active-theme)))
         (bk (make-instance 'ak:mock-akiba-backend))
         (st (ak:make-akiba-store :persist-p nil))
         (opened-urls nil)
         (ak:*akiba-open-url-fn* (lambda (u &key target) (push (cons target u) opened-urls)))
         (s (make-workspace-session :headless-p t :nested-p nil :width 1360 :height 800)))
    (unwind-protect
         (progn
           (switch-theme :motif-crimson)
           (let* ((w (ak:launch-akiba :backend bk :store st :query "Game Boy Color boxed blue"))
                  (eng (session-engine s))
                  (app (and w (native-window-app w))))
             (check "open-akiba creates a live native Akiba window with non-sponsored results"
               (and w (native-window-live-p w) (typep app 'ak:akiba-app)
                    (= (length (ak:akiba-app-visible-items app)) 3)))
             (engine-set-floating eng (surface-entry-id (window-entry w)) t
                                  :x 48 :y 28 :width 1264 :height 668)
             ;; Fetch lazy detail + Vision OCR + populate Watchlist & Basket
             (ak:akiba-app-select-asin app "B000034DN7" :fetch-detail t)
             (ak:akiba-app-run-ocr app)
             (ak:akiba-app-toggle-watch app)
             (ak:akiba-app-toggle-basket app)
             (let ((book (ak:akiba-ensure-product st "B07M9GBC04" :backend bk)))
               (ak:akiba-basket-add st book :qty 1))
             (ak:akiba-save-search st "Game Boy Color boxed blue" "ゲームボーイカラー ブルー 箱説あり")
             ;; Verify ui-table 1-arg :action & 3-arg :on-row-activate callback arity (no live click faults)
             (let* ((bt (ak::%w-browse-table app))
                    (second-it (second (ak:akiba-app-visible-items app))))
               (setf (ui-value bt) second-it)
               (funcall (ui-action bt) bt)
               (check "ui-table 1-arg :action callback selects clicked row cleanly"
                 (string= (ak:item-asin (ak:akiba-app-selected-item app)) (ak:item-asin second-it)))
               (funcall (generix.ui::table-on-row-activate bt) bt second-it 0)
               (check "ui-table 3-arg :on-row-activate callback lazily fetches product detail cleanly"
                 (ak:item-detail-loaded-p (ak:akiba-app-selected-item app)))
               ;; Restore first item selection for visual captures
               (ak:akiba-app-select-asin app "B000034DN7" :fetch-detail t))
             ;; Keyboard grammar check: 'o' opens Amazon JP via hook
             (app-handle-key app w eng 24 #x006f 0 1)
             (check "Keyboard 'o' opens canonical Amazon JP URL"
               (and opened-urls
                    (eq (caar opened-urls) :amazon)
                    (string= (cdar opened-urls) "https://www.amazon.co.jp/dp/B000034DN7")))
             (pump s 6)

             ;; Capture 1: Motif Crimson — Browse view with gallery, OCR, and specs
             (let* ((btn (ak::%w-basket-btn app))
                    (ocr (ak::%w-ocr-card app)))
               (check "Action bar buttons stay unclipped above the OCR/Highlights cards"
                 (and (>= (ui-h btn) 20)
                      (<= (+ (ui-y btn) (ui-h btn)) (ui-y ocr)))))
             (multiple-value-bind (bytes bw bh)
                 (backend-capture-rgba (session-backend s) (engine-output-id eng))
               (check "Capture Motif Crimson Akiba Browse PNG"
                 (and bytes (= bw 1360) (= bh 800) (> (distinct-octet-count bytes) 64)))
               (write-rgba-png "build/akiba-browse-crimson.png" bytes bw bh))

             ;; Capture 2: Motif Crimson — Basket view with Japan Rabbit sliding-tier meter
             (ak:akiba-app-set-mode app :basket)
             (pump s 6)
             (multiple-value-bind (bytes bw bh)
                 (backend-capture-rgba (session-backend s) (engine-output-id eng))
               (check "Capture Motif Crimson Akiba Basket PNG"
                 (and bytes (= bw 1360) (= bh 800) (> (distinct-octet-count bytes) 64)))
               (write-rgba-png "build/akiba-basket-crimson.png" bytes bw bh))

             ;; Capture 3: Light-paper Motif Parchment — Browse view contrast verification
             (ak:akiba-app-set-mode app :browse)
             (switch-theme :motif-parchment)
             (pump s 6)
             (multiple-value-bind (bytes bw bh)
                 (backend-capture-rgba (session-backend s) (engine-output-id eng))
               (check "Capture Motif Parchment Akiba Browse PNG"
                 (and bytes (= bw 1360) (= bh 800) (> (distinct-octet-count bytes) 64)))
               (write-rgba-png "build/akiba-browse-parchment.png" bytes bw bh))

             ;; Strict 0 B steady-state idle gate (4,096 session steps)
             (notif:dismiss-notification :all)
             (pump s 12)
             (sb-ext:gc :full t)
             ;; The first step after a collection can open a 32 KB region of its own.
             (session-step s :timeout-ms 0)
             (let ((before (settled-heap-bytes))
                   (frames (engine-frame-count eng)))
               (dotimes (i 4096)
                 (session-step s :timeout-ms 0))
               (let ((bytes (- (settled-heap-bytes) before))
                     (commits (- (engine-frame-count eng) frames)))
                 (check (format nil "0 B steady-state idle gate (4096 steps: ~D B, ~D commits)" bytes commits)
                   (and (zerop bytes) (zerop commits)))))))
      (switch-theme saved-theme)
      (ignore-errors (destroy-desktop-session s)))))

(defun main ()
  (run-unit-tests)
  (run-session-and-visual-tests)
  (finish-checks "Generix Akiba test suite"))

(main)
