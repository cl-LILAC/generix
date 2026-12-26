;;;; Voyager first-class Generix desktop integrations:
;;;;   - Meta-Run / Atlas fuzzy tab, bookmark & history provider
;;;;   - Object Shelf clipping (URL, selection, download)
;;;;   - apps/passwords explicit-action autofill (zero hard dependency)
;;;;   - apps/smallweb Folio reader handoff & gopher:// / gemini:// routing
;;;;   - Conductor desktop events & Generix theme sync

(in-package #:generix.voyager)

(defun voyager-palette-candidates ()
  "Return Meta-Run fuzzy candidates for all Voyager tabs (live and hibernated across all
persistent tab groups), bookmarks, and recent history."
  (let ((seen (make-hash-table :test 'equal))
        (items nil))
    (dolist (g *voyager-groups*)
      (dolist (tab (web-tab-group-tabs g))
        (let ((target-tab tab)
              (gname (web-tab-group-name g)))
          (setf (gethash (web-tab-url tab) seen) t)
          (push (make-instance
                 'pal:palette-item
                 :kind :voyager-tab
                 :provider-id :voyager
                 :category :web
                 :badge "[VOY]"
                 :label (format nil "~A  [~A~A]~A~A"
                                (web-tab-title tab)
                                gname
                                (if (web-tab-group-closed-p g) " closed" "")
                                (case (web-tab-lifecycle tab)
                                  (:hibernated "  [sleep]")
                                  (:crashed    "  [crashed]")
                                  (otherwise   ""))
                                (if (web-tab-js-enabled-p tab) "" "  [no-js]"))
                 :detail (web-tab-url tab)
                 :object tab
                 :action-fn (lambda ()
                              (when (web-tab-group-closed-p g)
                                (voyager-reopen-group g))
                              (web-select-tab target-tab :focus-window-p t))
                 :shift-action-fn (lambda () (web-detach-tab target-tab))
                 :ctrl-action-fn (lambda () (web-close-tab target-tab)))
                items))))
    (dolist (bm *voyager-bookmarks*)
      (let ((url (web-bookmark-url bm)))
        (unless (gethash url seen)
          (setf (gethash url seen) t)
          (push (make-instance
                 'pal:palette-item
                 :kind :voyager-bookmark
                 :provider-id :voyager
                 :category :web
                 :badge "[BM]"
                 :label (format nil "~A  [bookmark]" (web-bookmark-title bm))
                 :detail url
                 :object bm
                 :action-fn (lambda () (web-open url)))
                items))))
    (dolist (h *voyager-history*)
      (let ((url (web-history-url h)))
        (unless (gethash url seen)
          (setf (gethash url seen) t)
          (push (make-instance
                 'pal:palette-item
                 :kind :voyager-history
                 :provider-id :voyager
                 :category :web
                 :badge "[HIST]"
                 :label (format nil "~A  [history]" (web-history-title h))
                 :detail url
                 :object h
                 :action-fn (lambda () (web-open url)))
                items))))
    (nreverse items)))

(defun %poll-voyager-session (session)
  (declare (ignore session))
  (when (and *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (voyager-poll-engine *voyager-engine*))
  nil)

(defun voyager-register-integrations ()
  "Register Voyager's Meta-Run provider, 0-B session poller, and Tier 1 embedded-surface claimer."
  (wm:register-embedded-surface-claimer :voyager #'%voyager-claim-embedded-surface)
  (session:register-session-poller :voyager #'%poll-voyager-session)
  (when (fboundp 'pal:register-meta-run-provider)
    (ignore-errors
      (pal:register-meta-run-provider
       :voyager
       :category :web
       :category-label "Voyager"
       :prefix "v "
       :badge "[VOY]"
       :priority 45
       :documentation "Voyager native WPE tabs (all persistent groups), bookmarks, and history."
       :collector (lambda (query)
                    (declare (ignore query))
                    (voyager-palette-candidates)))))
  t)

(defun voyager-sync-theme (&optional (theme *active-theme*))
  "Push active Generix theme light/dark preference to the Voyager WPE engine."
  (when (and *voyager-engine* (web-engine-connected-p *voyager-engine*) theme)
    (let ((dark-p (not (theme-chrome-light-p theme))))
      (voyager-send-command *voyager-engine* :set-color-scheme :dark dark-p)
      dark-p)))

(defun web-clip-to-shelf (tab &key (kind :url))
  "Clip TAB's URL or active text selection onto Generix's Object Shelf with source provenance."
  (let ((tab (or tab (voyager-active-tab))))
    (when (null tab) (return-from web-clip-to-shelf nil))
    (let ((s session:*active-session*))
      (case kind
        (:selection
         (web-eval-js tab "window.getSelection ? window.getSelection().toString() : ''"
                      :callback
                      (lambda (ok val err)
                        (declare (ignore err))
                        (let ((txt (and ok (stringp val) (string-trim '(#\Space #\Newline #\Tab) val))))
                          (when (and txt (plusp (length txt)) s)
                            (ignore-errors
                              (shelf:pin-item
                               s (shelf:value-item :text
                                                   (format nil "Excerpt: ~A" (web-tab-title tab))
                                                   txt txt
                                                   :detail (web-tab-url tab))))))))
         t)
        (otherwise
         (when s
           (ignore-errors
             (shelf:pin-item
              s (shelf:value-item :url (web-tab-title tab)
                                  (web-tab-url tab) (web-tab-url tab)
                                  :detail (web-tab-url tab)))))
         (web-tab-url tab))))))

(defun web-read-in-folio (&optional (tab (voyager-active-tab)))
  "Hand TAB's current URL (or clean article) to apps/smallweb Folio reader for zero-JS reading."
  (when (null tab) (return-from web-read-in-folio nil))
  (let* ((url (web-tab-url tab))
         (pkg (find-package :generix.smallweb))
         (open-fn (and pkg (or (find-symbol "OPEN-SMALLWEB-URL" pkg)
                               (find-symbol "FOLIO-OPEN-URL" pkg)
                               (find-symbol "OPEN-SMALLWEB" pkg)))))
    (cond
      ((and open-fn (fboundp open-fn))
       (ignore-errors (funcall open-fn url))
       t)
      (t
       (when session:*active-session*
         (ignore-errors
           (notify:push-notification :app-name "Voyager"
                                     :summary (format nil "Folio handoff: ~A" url))))
       nil))))

(defun %route-external-scheme (scheme url)
  (cond
    ((or (string-equal scheme "gopher") (string-equal scheme "gemini"))
     (let* ((pkg (find-package :generix.smallweb))
            (fn (and pkg (or (find-symbol "OPEN-SMALLWEB-URL" pkg)
                             (find-symbol "FOLIO-OPEN-URL" pkg)))))
       (when (and fn (fboundp fn))
         (ignore-errors (funcall fn url)))))
    ((string-equal scheme "generix")
     (when session:*active-session*
       (ignore-errors
         (notify:push-notification :app-name "Voyager"
                                   :summary (format nil "Generix URI: ~A" url)))))))

(defun web-fill-password (&optional (tab (voyager-active-tab)))
  "Explicit user-triggered credential fill from apps/passwords for TAB's current origin.
Never runs automatically on page load; requires explicit user invocation."
  (when (null tab) (return-from web-fill-password nil))
  (let* ((host (voyager-url-host (web-tab-url tab)))
         (pkg (find-package :generix.passwords))
         (lookup (and pkg (find-symbol "VAULT-FIND-LOGIN-FOR-HOST" pkg))))
    (cond
      ((and lookup (fboundp lookup) (plusp (length host)))
       (multiple-value-bind (user pass) (ignore-errors (funcall lookup host))
         (if (and (stringp user) (stringp pass))
             (let ((js (format nil "(() => {
                 const pw = document.querySelector('input[type=\"password\"]');
                 const form = pw ? pw.form : document;
                 const u = form ? form.querySelector('input[type=\"email\"],input[type=\"text\"],input[name*=\"user\"],input[name*=\"login\"]') : null;
                 if (u) { u.value = ~A; u.dispatchEvent(new Event('input', {bubbles:true})); }
                 if (pw) { pw.value = ~A; pw.dispatchEvent(new Event('input', {bubbles:true})); }
                 return (u || pw) ? 'filled' : 'no-form';
               })()" (%sexp-escape user) (%sexp-escape pass))))
               (web-eval-js tab js)
               t)
             nil)))
      (t
       (when session:*active-session*
         (ignore-errors
           (notify:push-notification
            :app-name "Voyager"
            :summary (format nil "Passwords vault not unlocked for ~A"
                             (if (plusp (length host)) host "page")))))
       nil))))

(defun %emit-conductor-event (kind &rest args)
  (let ((s session:*active-session*))
    (when s
      (ignore-errors (wm:report-desktop-event (session:session-engine s)
                                              kind (first args) (second args))))))
