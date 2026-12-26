;;;; Voyager declarative S-expr policy engine, Reform resource diet,
;;;; URL normalization/rewriting, and native Safari JSON content-filter rules.

(in-package #:generix.voyager)

(defvar *voyager-state-dir* nil
  "Optional override for Voyager persistent state directory (defaults to ~/.local/state/generix/voyager).")

(defvar *voyager-daemon-binary* nil
  "Optional override path to the standalone voyager-wpe companion binary.")

(defvar *voyager-search-engine-url* "https://duckduckgo.com/html/?q=~A"
  "Format control string used when omnibox input is a search query rather than a URL.")

(defvar *voyager-profile-mode* :auto
  "Resource profile mode: :AUTO (follows --minimal / Reform), :DESKTOP, or :REFORM.")

(defvar *before-navigate-hooks* nil
  "List of functions (TAB URL) -> NEW-URL or NIL (to veto) invoked before navigating TAB.")

(defvar *after-load-hooks* nil
  "List of functions (TAB URL TITLE) invoked when TAB finishes loading.")

(defvar *download-policy-fn* nil
  "Optional function (DOWNLOAD) -> (VALUES ACCEPT-P DEST-PATH) overriding default download handling.")

(defvar *popup-policy-fn* nil
  "Optional function (PARENT-TAB URL USER-GESTURE-P) -> :TAB | :WINDOW | :BLOCK.")

(defvar *script-dialog-handler* nil
  "Optional function (TAB TYPE MESSAGE DEFAULT-TEXT) -> (VALUES ACCEPT-P TEXT) overriding interactive JS alert/confirm/prompt dialogs.")

(defvar *file-chooser-handler* nil
  "Optional function (TAB MULTIPLE-P) -> LIST-OF-PATHS-OR-NIL overriding interactive <input type=file> dialogs.")

(defstruct (web-policy (:constructor %make-web-policy))
  "Effective per-navigation capability and performance policy for a Voyager tab."
  (js-p t :type boolean)
  (images-p t :type boolean)
  (autoplay-p nil :type boolean)
  (webfonts-p t :type boolean)
  (keep-alive-p nil :type boolean)
  (user-agent nil)
  (rewrite-url nil))

(dolist (pair '((web-policy-js-p         . "Return whether untrusted page JS markup is enabled.")
                (web-policy-images-p     . "Return whether automatic image loading is enabled.")
                (web-policy-autoplay-p   . "Return whether unprompted media autoplay is enabled.")
                (web-policy-webfonts-p   . "Return whether remote webfont loading is allowed.")
                (web-policy-keep-alive-p . "Return whether matching tabs are exempt from LRU hibernation.")
                (web-policy-user-agent   . "Return optional custom User-Agent string override, or NIL.")
                (web-policy-rewrite-url  . "Return optional URL rewrite target host or function, or NIL.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun make-web-policy (&key (js-p t) (images-p t) (autoplay-p nil)
                             (webfonts-p t) (keep-alive-p nil)
                             user-agent rewrite-url)
  "Construct a WEB-POLICY struct describing per-site Voyager capabilities."
  (%make-web-policy :js-p (not (null js-p))
                    :images-p (not (null images-p))
                    :autoplay-p (not (null autoplay-p))
                    :webfonts-p (not (null webfonts-p))
                    :keep-alive-p (not (null keep-alive-p))
                    :user-agent user-agent
                    :rewrite-url rewrite-url))

(defun voyager-state-dir ()
  "Return the ensured directory pathname for Voyager persistent state."
  (let* ((base (or *voyager-state-dir*
                   (let ((xdg (uiop:getenvp "XDG_STATE_HOME")))
                     (if (and xdg (plusp (length xdg)))
                         (format nil "~A/generix/voyager" (string-right-trim "/" xdg))
                         (namestring (merge-pathnames ".local/state/generix/voyager/"
                                                      (user-homedir-pathname)))))))
         (dir (uiop:ensure-directory-pathname base)))
    (ensure-directories-exist (merge-pathnames "keep" dir))
    dir))

(defun voyager-reform-profile-p ()
  "Return T when Voyager should run in its low-RAM MNT Reform / --minimal profile."
  (case *voyager-profile-mode*
    (:reform t)
    (:desktop nil)
    (otherwise
     (let ((s session:*active-session*))
       (or (and s (fboundp 'session:session-minimal-p)
                (ignore-errors (funcall 'session:session-minimal-p s)))
           (equal (uiop:getenvp "VOYAGER_PROFILE") "reform")
           (not (null (probe-file "/sys/module/etnaviv")))
           (not (null (member :arm64 *features*))))))))

(defun voyager-live-tab-budget ()
  "Return the maximum number of concurrently live WPEWebProcesses for the active profile."
  (if (voyager-reform-profile-p) 2 12))

(defun voyager-memory-limit-mb ()
  "Return the per-process WebKit memory pressure limit in MiB for the active profile."
  (if (voyager-reform-profile-p) 384 2048))

;;; ---------------------------------------------------------------------------
;;; Declarative Per-Site Rule Table (Desktop & Reform Profiles)
;;; ---------------------------------------------------------------------------

(defvar *voyager-site-rules*
  (list
   (list :pattern "mail.google.com"      :js-p t :keep-alive-p t)
   (list :pattern "accounts.google.com"  :js-p t)
   (list :pattern "*.reddit.com"         :js-p t :reform-rewrite-host "old.reddit.com")
   (list :pattern "github.com"           :js-p t)
   (list :pattern "*.watson.lan"         :js-p t)
   (list :pattern "localhost"            :js-p t)
   (list :pattern "127.0.0.1"            :js-p t))
  "Ordered list of declarative site-policy plists. Earlier rules override later ones.")

(defun define-site-rule (pattern &key (js-p :inherit) (images-p :inherit)
                                      (autoplay-p :inherit) (webfonts-p :inherit)
                                      (keep-alive-p :inherit) user-agent
                                      rewrite-url reform-rewrite-host)
  "Define or update a declarative per-site rule for host glob PATTERN (e.g. \"*.reddit.com\")."
  (check-type pattern string)
  (let ((entry (list :pattern (string-downcase pattern))))
    (unless (eq js-p :inherit)         (setf (getf entry :js-p) (not (null js-p))))
    (unless (eq images-p :inherit)     (setf (getf entry :images-p) (not (null images-p))))
    (unless (eq autoplay-p :inherit)   (setf (getf entry :autoplay-p) (not (null autoplay-p))))
    (unless (eq webfonts-p :inherit)   (setf (getf entry :webfonts-p) (not (null webfonts-p))))
    (unless (eq keep-alive-p :inherit) (setf (getf entry :keep-alive-p) (not (null keep-alive-p))))
    (when user-agent                   (setf (getf entry :user-agent) user-agent))
    (when rewrite-url                  (setf (getf entry :rewrite-url) rewrite-url))
    (when reform-rewrite-host          (setf (getf entry :reform-rewrite-host) reform-rewrite-host))
    (setf *voyager-site-rules*
          (cons entry (remove (string-downcase pattern) *voyager-site-rules*
                              :key (lambda (r) (getf r :pattern))
                              :test #'string-equal)))
    entry))

(defun remove-site-rule (pattern)
  "Remove any declarative site rule matching PATTERN."
  (setf *voyager-site-rules*
        (remove (string-downcase pattern) *voyager-site-rules*
                :key (lambda (r) (getf r :pattern))
                :test #'string-equal))
  (values))

(defun voyager-url-host (url)
  "Extract the lowercased host component from URL, or \"\" if absent."
  (if (not (and (stringp url) (plusp (length url))))
      ""
      (let ((scheme-end (search "://" url)))
        (if (null scheme-end)
            ""
            (let* ((start (+ scheme-end 3))
                   (slash (position #\/ url :start start))
                   (q (position #\? url :start start))
                   (end (or (and slash q (min slash q)) slash q (length url)))
                   (auth (subseq url start end))
                   (at (position #\@ auth :from-end t))
                   (hostport (if at (subseq auth (1+ at)) auth))
                   (colon (position #\: hostport)))
              (string-downcase (if colon (subseq hostport 0 colon) hostport)))))))

(defun %host-pattern-match-p (pattern host)
  (let ((pat (string-downcase (or pattern "")))
        (h (string-downcase (or host ""))))
    (cond
      ((zerop (length h)) nil)
      ((string= pat "*") t)
      ((and (>= (length pat) 2) (string= (subseq pat 0 2) "*."))
       (let* ((suffix (subseq pat 2))
              (slen (length suffix))
              (hlen (length h)))
         (or (string= h suffix)
             (and (> hlen slen)
                  (char= (char h (- hlen slen 1)) #\.)
                  (string= h suffix :start1 (- hlen slen))))))
      (t (string= pat h)))))

(defun %rewrite-url-host (url new-host)
  (let ((scheme-end (search "://" url)))
    (if (null scheme-end)
        url
        (let* ((start (+ scheme-end 3))
               (slash (position #\/ url :start start))
               (rest (if slash (subseq url slash) "/")))
          (format nil "~A://~A~A" (subseq url 0 scheme-end) new-host rest)))))

(defun resolve-site-policy (url &key (reform-p (voyager-reform-profile-p)))
  "Resolve the effective (VALUES WEB-POLICY REWRITTEN-URL) for URL under Desktop or Reform profile."
  (let* ((host (voyager-url-host url))
         (pol (make-web-policy :js-p (not reform-p)
                               :images-p t
                               :autoplay-p nil
                               :webfonts-p (not reform-p)
                               :keep-alive-p nil))
         (rewritten url))
    ;; Apply from least-specific (tail) to most-specific (head) so newer/top rules win.
    (dolist (rule (reverse *voyager-site-rules*))
      (when (%host-pattern-match-p (getf rule :pattern) host)
        (when (member :js-p rule)         (setf (web-policy-js-p pol) (getf rule :js-p)))
        (when (member :images-p rule)     (setf (web-policy-images-p pol) (getf rule :images-p)))
        (when (member :autoplay-p rule)   (setf (web-policy-autoplay-p pol) (getf rule :autoplay-p)))
        (when (member :webfonts-p rule)   (setf (web-policy-webfonts-p pol) (getf rule :webfonts-p)))
        (when (member :keep-alive-p rule) (setf (web-policy-keep-alive-p pol) (getf rule :keep-alive-p)))
        (when (getf rule :user-agent)     (setf (web-policy-user-agent pol) (getf rule :user-agent)))
        (let ((rw (getf rule :rewrite-url)))
          (cond ((functionp rw) (setf rewritten (or (funcall rw rewritten) rewritten)))
                ((stringp rw)   (setf rewritten (%rewrite-url-host rewritten rw)))))
        (when (and reform-p (getf rule :reform-rewrite-host)
                   (string-equal host "www.reddit.com"))
          (setf rewritten (%rewrite-url-host rewritten (getf rule :reform-rewrite-host))))))
    (values pol rewritten)))

;;; ---------------------------------------------------------------------------
;;; Smart Omnibox URL Resolution
;;; ---------------------------------------------------------------------------

(defun %url-encode-query (s)
  (with-output-to-string (out)
    (loop for ch across s
          for code = (char-code ch)
          do (cond
               ((or (alphanumericp ch) (find ch "-_.~")) (write-char ch out))
               ((char= ch #\Space) (write-char #\+ out))
               (t (format out "%~2,'0X" code))))))

(defun voyager-resolve-input-url (raw-input)
  "Normalize omnibox text RAW-INPUT into an explicit URL (or search query URL)."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) (or raw-input ""))))
    (cond
      ((zerop (length s)) "about:blank")
      ((or (search "://" s)
           (and (>= (length s) 6) (string-equal (subseq s 0 6) "about:"))
           (and (>= (length s) 5) (string-equal (subseq s 0 5) "data:")))
       s)
      ((and (not (find #\Space s))
            (or (find #\. s)
                (string-equal s "localhost")
                (and (>= (length s) 10) (string-equal (subseq s 0 10) "localhost:"))))
       (format nil "https://~A" s))
      (t
       (format nil *voyager-search-engine-url* (%url-encode-query s))))))

;;; ---------------------------------------------------------------------------
;;; Native Safari JSON Content Filter Generator (WebKitUserContentFilterStore)
;;; ---------------------------------------------------------------------------

(defun voyager-default-content-filter-json (&key (reform-p (voyager-reform-profile-p)))
  "Return Safari-format JSON content-blocking rules compiled natively by WPEWebKit's C++ DFA.
Blocks common ad/tracker networks everywhere and also blocks third-party webfonts on Reform."
  (with-output-to-string (out)
    (write-string "[" out)
    (let ((domains '("doubleclick\\.net"
                     "googlesyndication\\.com"
                     "googleadservices\\.com"
                     "googletagmanager\\.com"
                     "google-analytics\\.com"
                     "adservice\\.google\\."
                     "connect\\.facebook\\.net"
                     "pixel\\.redditmedia\\.com"
                     "alb\\.reddit\\.com"
                     "events\\.redditmedia\\.com"
                     "amazon-adsystem\\.com"
                     "scorecardresearch\\.com"
                     "quantserve\\.com"
                     "taboola\\.com"
                     "outbrain\\.com"
                     "criteo\\.com"
                     "hotjar\\.com"
                     "segment\\.io"
                     "mixpanel\\.com"))
          (first-p t))
      (dolist (dom domains)
        (unless first-p (write-char #\, out))
        (setf first-p nil)
        (format out "{\"trigger\":{\"url-filter\":\".*~A.*\"},\"action\":{\"type\":\"block\"}}" dom))
      (when reform-p
        (write-string ",{\"trigger\":{\"url-filter\":\".*\",\"resource-type\":[\"font\"],\"load-type\":[\"third-party\"]},\"action\":{\"type\":\"block\"}}" out)))
    (write-string "]" out)))

;;; ---------------------------------------------------------------------------
;;; Persistent Policy Overrides (~/.local/state/generix/voyager/policy.sexp)
;;; ---------------------------------------------------------------------------

(defun %policy-file-path ()
  (merge-pathnames "policy.sexp" (voyager-state-dir)))

(defun voyager-save-policy-overrides ()
  "Atomically persist *VOYAGER-SITE-RULES* to disk as pure S-expressions."
  (let* ((dest (%policy-file-path))
         (tmp (merge-pathnames "policy.sexp.tmp" (voyager-state-dir))))
    (with-open-file (out tmp :direction :output :if-exists :supersede :external-format :utf-8)
      (let ((*print-readably* nil) (*print-pretty* t) (*package* (find-package :keyword)))
        (prin1 (list :version 1
                     :profile-mode *voyager-profile-mode*
                     :rules (loop for r in *voyager-site-rules*
                                  collect (loop for (k v) on r by #'cddr
                                                unless (functionp v)
                                                  append (list k v))))
               out)
        (terpri out)))
    (rename-file tmp dest)
    dest))

(defun voyager-load-policy-overrides ()
  "Load persisted site policy rules from disk if present."
  (let ((path (%policy-file-path)))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (in path :direction :input :external-format :utf-8)
          (let* ((*read-eval* nil)
                 (data (read in nil nil)))
            (when (and (listp data) (eql (getf data :version) 1))
              (when (getf data :rules)
                (setf *voyager-site-rules* (getf data :rules)))
              t)))))))
