;;;; Voyager CLOS browser model, persistent vertical tab groups, bookmarks,
;;;; history, downloads, and LRU WebProcess hibernation for 4 GB Reform.

(in-package #:generix.voyager)

(defclass web-profile ()
  ((id          :initarg :id          :initform "default" :accessor web-profile-id)
   (ephemeral-p :initarg :ephemeral-p :initform nil       :accessor web-profile-ephemeral-p))
  (:documentation "Named Voyager browser storage profile (cookies, IndexedDB, cache, filters)."))

(defclass web-tab-group ()
  ((id          :initarg :id          :initform 1       :accessor web-tab-group-id)
   (name        :initarg :name        :initform "Main"  :accessor web-tab-group-name)
   (color-role  :initarg :color-role  :initform :accent :accessor web-tab-group-color-role)
   (collapsed-p :initarg :collapsed-p :initform nil     :accessor web-tab-group-collapsed-p)
   (closed-p    :initarg :closed-p    :initform nil     :accessor web-tab-group-closed-p)
   (tabs        :initarg :tabs        :initform nil     :accessor web-tab-group-tabs))
  (:documentation "Persistent collapsible group of vertical Voyager tabs surviving reboots."))

(defclass web-tab ()
  ((id             :initarg :id             :initform 0           :accessor web-tab-id)
   (group-ref      :initarg :group-ref      :initform nil         :accessor web-tab-group-ref)
   (profile        :initarg :profile        :initform "default"   :accessor web-tab-profile)
   (url            :initarg :url            :initform "about:blank" :accessor web-tab-url)
   (title          :initarg :title          :initform "New Tab"   :accessor web-tab-title)
   (loading-p      :initarg :loading-p      :initform nil         :accessor web-tab-loading-p)
   (progress       :initarg :progress       :initform 0.0         :accessor web-tab-progress)
   (can-back-p     :initarg :can-back-p     :initform nil         :accessor web-tab-can-back-p)
   (can-fwd-p      :initarg :can-fwd-p      :initform nil         :accessor web-tab-can-fwd-p)
   (audible-p      :initarg :audible-p      :initform nil         :accessor web-tab-audible-p)
   (muted-p        :initarg :muted-p        :initform nil         :accessor web-tab-muted-p)
   (zoom           :initarg :zoom           :initform 1.0         :accessor web-tab-zoom)
   (scroll-y       :initarg :scroll-y       :initform 0           :accessor web-tab-scroll-y)
   (js-enabled-p   :initarg :js-enabled-p   :initform t           :accessor web-tab-js-enabled-p)
   (keep-alive-p   :initarg :keep-alive-p   :initform nil         :accessor web-tab-keep-alive-p)
   (lifecycle      :initarg :lifecycle      :initform :hibernated :accessor web-tab-lifecycle)
   (surface-tag    :initarg :surface-tag    :initform nil         :accessor web-tab-surface-tag)
   (surface-id     :initarg :surface-id     :initform 0           :accessor web-tab-surface-id)
   (last-active-ms :initarg :last-active-ms :initform 0           :accessor web-tab-last-active-ms)
   (hover-url            :initarg :hover-url            :initform ""          :accessor web-tab-hover-url)
   (crash-reason         :initarg :crash-reason         :initform nil         :accessor web-tab-crash-reason)
   (tls-error            :initarg :tls-error            :initform nil         :accessor web-tab-tls-error)
   (load-error           :initarg :load-error           :initform nil         :accessor web-tab-load-error)
   (find-count           :initarg :find-count           :initform 0           :accessor web-tab-find-count)
   (pending-dialog       :initarg :pending-dialog       :initform nil         :accessor web-tab-pending-dialog)
   (pending-file-chooser :initarg :pending-file-chooser :initform nil         :accessor web-tab-pending-file-chooser))
  (:documentation "First-class CLOS representation of a Voyager web tab (survives hibernation and crashes)."))

(defclass web-download ()
  ((id         :initarg :id         :initform 0        :accessor web-download-id)
   (url        :initarg :url        :initform ""       :accessor web-download-url)
   (filename   :initarg :filename   :initform ""       :accessor web-download-filename)
   (dest       :initarg :dest       :initform ""       :accessor web-download-dest)
   (progress   :initarg :progress   :initform 0.0      :accessor web-download-progress)
   (state      :initarg :state      :initform :pending :accessor web-download-state))
  (:documentation "Active or completed Voyager file download."))

(defclass web-bookmark ()
  ((url   :initarg :url   :initform ""     :accessor web-bookmark-url)
   (title :initarg :title :initform ""     :accessor web-bookmark-title)
   (group :initarg :group :initform "Main" :accessor web-bookmark-group))
  (:documentation "Saved Voyager bookmark entry."))

(defclass web-history-entry ()
  ((url        :initarg :url        :initform "" :accessor web-history-url)
   (title      :initarg :title      :initform "" :accessor web-history-title)
   (visited-at :initarg :visited-at :initform 0  :accessor web-history-visited-at))
  (:documentation "Visited page entry in Voyager browsing history."))

(dolist (pair '((web-profile-id            . "Return or set the string identifier of a WEB-PROFILE.")
                (web-profile-ephemeral-p   . "Return or set whether a WEB-PROFILE is ephemeral (in-memory only).")
                (web-tab-group-id          . "Return or set the stable integer ID of a WEB-TAB-GROUP.")
                (web-tab-group-name        . "Return or set the display name of a WEB-TAB-GROUP.")
                (web-tab-group-color-role  . "Return or set the semantic theme color role of a WEB-TAB-GROUP.")
                (web-tab-group-collapsed-p . "Return or set whether a WEB-TAB-GROUP is collapsed in the vertical rail.")
                (web-tab-group-closed-p    . "Return or set whether a WEB-TAB-GROUP is closed (hidden & unloaded with URLs kept).")
                (web-tab-group-tabs        . "Return or set the ordered list of WEB-TAB instances in a WEB-TAB-GROUP.")
                (web-tab-id                . "Return or set the unique numeric ID of a WEB-TAB.")
                (web-tab-group-ref         . "Return or set the owning WEB-TAB-GROUP of a WEB-TAB.")
                (web-tab-profile           . "Return or set the profile identifier string of a WEB-TAB.")
                (web-tab-url               . "Return or set the current URL string of a WEB-TAB.")
                (web-tab-title             . "Return or set the current page title string of a WEB-TAB.")
                (web-tab-loading-p         . "Return or set whether a WEB-TAB is currently loading.")
                (web-tab-progress          . "Return or set estimated load progress (0.0..1.0) of a WEB-TAB.")
                (web-tab-can-back-p        . "Return or set whether backward history navigation is available on a WEB-TAB.")
                (web-tab-can-fwd-p         . "Return or set whether forward history navigation is available on a WEB-TAB.")
                (web-tab-audible-p         . "Return or set whether a WEB-TAB is currently playing audio.")
                (web-tab-muted-p           . "Return or set whether audio output is muted on a WEB-TAB.")
                (web-tab-zoom              . "Return or set the page zoom factor of a WEB-TAB.")
                (web-tab-scroll-y          . "Return or set the persisted vertical scroll offset of a WEB-TAB.")
                (web-tab-js-enabled-p      . "Return or set whether untrusted page JS markup is enabled on a WEB-TAB.")
                (web-tab-keep-alive-p      . "Return or set whether a WEB-TAB is exempt from LRU hibernation.")
                (web-tab-lifecycle         . "Return or set the lifecycle keyword (:LIVE, :HIBERNATED, or :CRASHED) of a WEB-TAB.")
                (web-tab-surface-tag       . "Return or set the nonce-authenticated surface tag string of a WEB-TAB.")
                (web-tab-surface-id        . "Return or set the Tier 1 HAL surface handle bound to a WEB-TAB (0 when unbound).")
                (web-tab-last-active-ms    . "Return or set the monotonic millisecond timestamp when a WEB-TAB was last active.")
                (web-tab-hover-url         . "Return or set the currently hovered link URL string on a WEB-TAB.")
                (web-tab-tls-error         . "Return or set the pending TLS error plist (:HOST :URL :ERRORS :FINGERPRINT) on a WEB-TAB, or NIL.")
                (web-tab-load-error        . "Return or set the pending load failure plist (:URL :ERROR) on a WEB-TAB, or NIL.")
                (web-tab-find-count        . "Return or set the active find-in-page match count on a WEB-TAB.")
                (web-tab-pending-dialog    . "Return or set the pending JS script dialog plist (:REQ :TYPE :MESSAGE :DEFAULT) on a WEB-TAB, or NIL.")
                (web-tab-pending-file-chooser . "Return or set the pending file chooser plist (:REQ :MULTIPLE) on a WEB-TAB, or NIL.")
                (web-download-id           . "Return or set the numeric download identifier.")
                (web-download-url          . "Return or set the source URL of a WEB-DOWNLOAD.")
                (web-download-filename     . "Return or set the suggested filename of a WEB-DOWNLOAD.")
                (web-download-dest         . "Return or set the destination filesystem path of a WEB-DOWNLOAD.")
                (web-download-progress     . "Return or set the fractional progress (0.0..1.0) of a WEB-DOWNLOAD.")
                (web-download-state        . "Return or set the state keyword (:PENDING, :RUNNING, :DONE, :FAILED) of a WEB-DOWNLOAD.")
                (web-bookmark-url          . "Return or set the target URL of a WEB-BOOKMARK.")
                (web-bookmark-title        . "Return or set the display title of a WEB-BOOKMARK.")
                (web-bookmark-group        . "Return or set the group/folder name of a WEB-BOOKMARK.")
                (web-history-url           . "Return or set the visited URL of a WEB-HISTORY-ENTRY.")
                (web-history-title         . "Return or set the visited page title of a WEB-HISTORY-ENTRY.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defmethod present-object ((obj web-tab))
  (values 'web-tab (format nil "#<WEB-TAB ~D ~S ~A>"
                           (web-tab-id obj) (web-tab-title obj) (web-tab-lifecycle obj))))

(defmethod present-object ((obj web-tab-group))
  (values 'web-tab-group (format nil "#<WEB-TAB-GROUP ~S (~D tabs)>"
                                 (web-tab-group-name obj) (length (web-tab-group-tabs obj)))))

;;; ---------------------------------------------------------------------------
;;; Global Session Collections
;;; ---------------------------------------------------------------------------

(defvar *voyager-groups* nil
  "Ordered list of persistent WEB-TAB-GROUP instances.")

(defvar *voyager-bookmarks* nil
  "List of saved WEB-BOOKMARK instances.")

(defvar *voyager-history* nil
  "Bounded MRU list of WEB-HISTORY-ENTRY instances.")

(defvar *voyager-downloads* nil
  "List of recent and active WEB-DOWNLOAD instances.")

(defvar *voyager-closed-tabs* nil
  "Stack of recently closed tab snapshots for undo-close (reopen).")

(defvar *voyager-windows* nil
  "List of currently open VOYAGER-APP native windows.")

(defvar *voyager-tls-pins* nil
  "Persisted alist of (LOWERCASED-HOST . SHA256-HEX-FINGERPRINT) trusted TLS certificate pins.")

(defvar *voyager-next-group-id* 1)
(defvar *voyager-next-tab-id* 1)
(defvar *voyager-history-limit* 500)

(defun %monotonic-ms ()
  (truncate (* (get-internal-real-time) 1000) internal-time-units-per-second))

(defun voyager-open-groups ()
  "Return the ordered list of active (non-closed) persistent WEB-TAB-GROUP instances."
  (remove-if #'web-tab-group-closed-p *voyager-groups*))

(defun voyager-closed-groups ()
  "Return the ordered list of closed (hidden, unloaded, URLs preserved) WEB-TAB-GROUP instances."
  (remove-if-not #'web-tab-group-closed-p *voyager-groups*))

(defun voyager-ensure-default-group ()
  "Ensure at least one open persistent WEB-TAB-GROUP exists and return the first open group."
  (let ((open (voyager-open-groups)))
    (unless open
      (let ((grp (make-instance 'web-tab-group
                                :id (prog1 *voyager-next-group-id* (incf *voyager-next-group-id*))
                                :name "Daily"
                                :color-role :accent)))
        (setf *voyager-groups* (append *voyager-groups* (list grp))
              open (list grp))))
    (first open)))

(defun voyager-all-tabs (&key (include-closed-p t))
  "Return a flat list of WEB-TAB instances across persistent tab groups (all groups by default)."
  (loop for g in *voyager-groups*
        when (or include-closed-p (not (web-tab-group-closed-p g)))
        append (copy-list (web-tab-group-tabs g))))

(defun voyager-find-tab (tab-id)
  "Find a WEB-TAB by numeric TAB-ID across all groups, or NIL."
  (dolist (g *voyager-groups* nil)
    (dolist (tab (web-tab-group-tabs g))
      (when (eql (web-tab-id tab) tab-id)
        (return-from voyager-find-tab tab)))))

(defun voyager-find-group (designator)
  "Find a WEB-TAB-GROUP by instance, numeric ID, or case-insensitive name."
  (cond
    ((typep designator 'web-tab-group) designator)
    ((integerp designator) (find designator *voyager-groups* :key #'web-tab-group-id))
    ((stringp designator) (find designator *voyager-groups* :key #'web-tab-group-name :test #'string-equal))
    (t nil)))

(defun voyager-create-group (name &key (color-role :accent) collapsed-p)
  "Create and persist a new named WEB-TAB-GROUP."
  (let* ((clean (string-trim '(#\Space #\Tab) (or name "Group")))
         (final (if (plusp (length clean)) clean "Group"))
         (grp (make-instance 'web-tab-group
                             :id (prog1 *voyager-next-group-id* (incf *voyager-next-group-id*))
                             :name final
                             :color-role color-role
                             :collapsed-p (not (null collapsed-p)))))
    (setf *voyager-groups* (append *voyager-groups* (list grp)))
    grp))

(defun voyager-rename-group (group new-name)
  "Rename WEB-TAB-GROUP GROUP to NEW-NAME."
  (let ((g (voyager-find-group group))
        (clean (string-trim '(#\Space #\Tab) (or new-name ""))))
    (when (and g (plusp (length clean)))
      (setf (web-tab-group-name g) clean)
      g)))

(defun voyager-toggle-group-collapsed (group)
  "Toggle collapsed state on WEB-TAB-GROUP GROUP and return the new boolean."
  (let ((g (voyager-find-group group)))
    (when g
      (setf (web-tab-group-collapsed-p g) (not (web-tab-group-collapsed-p g))))))

(defun voyager-close-group (group &key hibernate-fn)
  "Close WEB-TAB-GROUP GROUP: unload/hibernate all its tabs (0 MB WebKit RAM) and hide it
from the active tab rail while keeping all saved tab URLs & titles in session.sexp."
  (let ((g (voyager-find-group group)))
    (when g
      (dolist (tab (copy-list (web-tab-group-tabs g)))
        (if (functionp hibernate-fn)
            (funcall hibernate-fn tab)
            (setf (web-tab-lifecycle tab) :hibernated
                  (web-tab-surface-id tab) 0
                  (web-tab-surface-tag tab) nil
                  (web-tab-loading-p tab) nil)))
      (setf (web-tab-group-closed-p g) t)
      (voyager-ensure-default-group)
      g)))

(defun voyager-reopen-group (&optional group)
  "Reopen a closed WEB-TAB-GROUP (or the most recently closed group when GROUP is NIL).
Restored tabs remain :HIBERNATED at 0 MB WebKit RAM until selected."
  (let ((g (if group
               (voyager-find-group group)
               (car (last (voyager-closed-groups))))))
    (when g
      (setf (web-tab-group-closed-p g) nil
            (web-tab-group-collapsed-p g) nil)
      g)))

(defun voyager-delete-group (group &key destroy-fn)
  "Permanently delete WEB-TAB-GROUP GROUP: unload/destroy all its tabs and remove the group
and all of its tab records from *VOYAGER-GROUPS* and session.sexp."
  (let ((g (voyager-find-group group)))
    (when g
      (dolist (tab (copy-list (web-tab-group-tabs g)))
        (if (functionp destroy-fn)
            (funcall destroy-fn tab)
            (setf (web-tab-lifecycle tab) :hibernated
                  (web-tab-surface-id tab) 0
                  (web-tab-surface-tag tab) nil)))
      (setf (web-tab-group-tabs g) nil
            *voyager-groups* (delete g *voyager-groups* :test #'eq))
      (voyager-ensure-default-group)
      t)))

(defun voyager-move-tab-to-group (tab target-group)
  "Move WEB-TAB TAB into TARGET-GROUP (removing it from its previous group)."
  (let ((dst (voyager-find-group target-group)))
    (when (and tab dst)
      (let ((src (web-tab-group-ref tab)))
        (when src
          (setf (web-tab-group-tabs src) (delete tab (web-tab-group-tabs src) :test #'eq))))
      (setf (web-tab-group-tabs dst) (append (web-tab-group-tabs dst) (list tab))
            (web-tab-group-ref tab) dst)
      tab)))

(defun %allocate-tab-record (&key url title group (profile "default") (lifecycle :hibernated)
                                  (js-enabled-p nil js-supplied-p) (keep-alive-p nil ka-supplied-p)
                                  (scroll-y 0) (zoom 1.0) explicit-id)
  (let* ((grp (or (and group (voyager-find-group group)) (voyager-ensure-default-group)))
         (resolved-url (voyager-resolve-input-url (or url "about:blank"))))
    (multiple-value-bind (pol rewritten) (resolve-site-policy resolved-url)
      (let* ((id (or explicit-id (prog1 *voyager-next-tab-id* (incf *voyager-next-tab-id*))))
             (tab (make-instance 'web-tab
                                 :id id
                                 :group-ref grp
                                 :profile profile
                                 :url rewritten
                                 :title (or title (let ((h (voyager-url-host rewritten)))
                                                    (if (plusp (length h)) h "New Tab")))
                                 :js-enabled-p (if js-supplied-p js-enabled-p (web-policy-js-p pol))
                                 :keep-alive-p (if ka-supplied-p keep-alive-p (web-policy-keep-alive-p pol))
                                 :scroll-y scroll-y
                                 :zoom zoom
                                 :lifecycle lifecycle
                                 :last-active-ms (%monotonic-ms))))
        (when (>= id *voyager-next-tab-id*)
          (setf *voyager-next-tab-id* (1+ id)))
        (setf (web-tab-group-tabs grp) (append (web-tab-group-tabs grp) (list tab)))
        tab))))

(defun voyager-record-history (url title)
  "Record a visited URL and TITLE in Voyager's bounded MRU history."
  (when (and (stringp url) (plusp (length url))
             (not (string= url "about:blank")))
    (setf *voyager-history*
          (cons (make-instance 'web-history-entry
                               :url url
                               :title (if (and (stringp title) (plusp (length title))) title url)
                               :visited-at (get-universal-time))
                (delete url *voyager-history* :key #'web-history-url :test #'string=)))
    (when (> (length *voyager-history*) *voyager-history-limit*)
      (setf (cdr (nthcdr (1- *voyager-history-limit*) *voyager-history*)) nil))))

(defun voyager-add-bookmark (url title &key (group "Main"))
  "Add or update a bookmark in *VOYAGER-BOOKMARKS* and persist to disk."
  (let ((bm (make-instance 'web-bookmark :url url :title (or title url) :group group)))
    (setf *voyager-bookmarks*
          (cons bm (delete url *voyager-bookmarks* :key #'web-bookmark-url :test #'string=)))
    (voyager-save-bookmarks)
    bm))

;;; ---------------------------------------------------------------------------
;;; Atomic Persistent Session & Bookmarks (Survives Reboots at 0 MB WebKit RAM)
;;; ---------------------------------------------------------------------------

(defun %session-file-path ()
  (merge-pathnames "session.sexp" (voyager-state-dir)))

(defun %bookmarks-file-path ()
  (merge-pathnames "bookmarks.sexp" (voyager-state-dir)))

(defun voyager-save-session (&key active-tab-id)
  "Atomically save all persistent tab groups, tabs, and scroll/JS state to session.sexp."
  (let* ((dest (%session-file-path))
         (tmp (merge-pathnames "session.sexp.tmp" (voyager-state-dir)))
         (payload
           (list :version 1
                 :active-tab-id active-tab-id
                 :groups
                 (loop for g in *voyager-groups*
                       collect
                       (list :id (web-tab-group-id g)
                             :name (web-tab-group-name g)
                             :color-role (web-tab-group-color-role g)
                             :collapsed-p (web-tab-group-collapsed-p g)
                             :closed-p (web-tab-group-closed-p g)
                             :tabs
                             (loop for tab in (web-tab-group-tabs g)
                                   collect
                                   (list :id (web-tab-id tab)
                                         :profile (web-tab-profile tab)
                                         :url (web-tab-url tab)
                                         :title (web-tab-title tab)
                                         :scroll-y (web-tab-scroll-y tab)
                                         :zoom (web-tab-zoom tab)
                                         :js-enabled-p (web-tab-js-enabled-p tab)
                                         :keep-alive-p (web-tab-keep-alive-p tab))))))))
    (with-open-file (out tmp :direction :output :if-exists :supersede :external-format :utf-8)
      (let ((*print-readably* nil) (*print-pretty* t) (*package* (find-package :keyword)))
        (prin1 payload out)
        (terpri out)))
    (rename-file tmp dest)
    dest))

(defun voyager-load-session ()
  "Restore persistent tab groups from session.sexp. All restored tabs start :HIBERNATED
(0 MB WebKit RAM on boot) and wake lazily when focused. Returns (VALUES T ACTIVE-TAB-ID) or NIL."
  (let ((path (%session-file-path)))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (in path :direction :input :external-format :utf-8)
          (let* ((*read-eval* nil)
                 (data (read in nil nil)))
            (when (and (listp data) (eql (getf data :version) 1) (listp (getf data :groups)))
              (setf *voyager-groups* nil)
              (dolist (gdata (getf data :groups))
                (let* ((gid (or (getf gdata :id) *voyager-next-group-id*))
                       (grp (make-instance 'web-tab-group
                                           :id gid
                                           :name (or (getf gdata :name) "Main")
                                           :color-role (or (getf gdata :color-role) :accent)
                                           :collapsed-p (not (null (getf gdata :collapsed-p)))
                                           :closed-p (not (null (getf gdata :closed-p))))))
                  (when (>= gid *voyager-next-group-id*)
                    (setf *voyager-next-group-id* (1+ gid)))
                  (setf *voyager-groups* (append *voyager-groups* (list grp)))
                  (dolist (tdata (getf gdata :tabs))
                    (%allocate-tab-record
                     :explicit-id (getf tdata :id)
                     :group grp
                     :profile (or (getf tdata :profile) "default")
                     :url (or (getf tdata :url) "about:blank")
                     :title (or (getf tdata :title) "New Tab")
                     :scroll-y (or (getf tdata :scroll-y) 0)
                     :zoom (or (getf tdata :zoom) 1.0)
                     :js-enabled-p (getf tdata :js-enabled-p)
                     :keep-alive-p (getf tdata :keep-alive-p)
                     :lifecycle :hibernated))))
              (voyager-ensure-default-group)
              (values t (getf data :active-tab-id)))))))))

(defun voyager-save-bookmarks ()
  "Atomically save *VOYAGER-BOOKMARKS* to bookmarks.sexp."
  (let* ((dest (%bookmarks-file-path))
         (tmp (merge-pathnames "bookmarks.sexp.tmp" (voyager-state-dir))))
    (with-open-file (out tmp :direction :output :if-exists :supersede :external-format :utf-8)
      (let ((*print-readably* nil) (*print-pretty* t) (*package* (find-package :keyword)))
        (prin1 (list :version 1
                     :bookmarks (loop for b in *voyager-bookmarks*
                                      collect (list :url (web-bookmark-url b)
                                                    :title (web-bookmark-title b)
                                                    :group (web-bookmark-group b))))
               out)
        (terpri out)))
    (rename-file tmp dest)
    dest))

(defun voyager-load-bookmarks ()
  "Load saved bookmarks from bookmarks.sexp."
  (let ((path (%bookmarks-file-path)))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (in path :direction :input :external-format :utf-8)
          (let* ((*read-eval* nil)
                 (data (read in nil nil)))
            (when (and (listp data) (eql (getf data :version) 1))
              (setf *voyager-bookmarks*
                    (loop for b in (getf data :bookmarks)
                          collect (make-instance 'web-bookmark
                                                 :url (or (getf b :url) "")
                                                 :title (or (getf b :title) "")
                                                 :group (or (getf b :group) "Main"))))
              t)))))))

(defun %tls-pins-file-path ()
  (merge-pathnames "tls-pins.sexp" (voyager-state-dir)))

(defun voyager-save-tls-pins ()
  "Atomically save *VOYAGER-TLS-PINS* (host + cert SHA-256 pins) to tls-pins.sexp."
  (let* ((dest (%tls-pins-file-path))
         (tmp (merge-pathnames "tls-pins.sexp.tmp" (voyager-state-dir))))
    (with-open-file (out tmp :direction :output :if-exists :supersede :external-format :utf-8)
      (let ((*print-readably* nil) (*print-pretty* t) (*package* (find-package :keyword)))
        (prin1 (list :version 1
                     :pins (loop for (h . fp) in *voyager-tls-pins*
                                 collect (list :host h :fingerprint fp)))
               out)
        (terpri out)))
    (rename-file tmp dest)
    dest))

(defun voyager-load-tls-pins ()
  "Load remembered (HOST . SHA256-FINGERPRINT) TLS certificate pins from tls-pins.sexp."
  (let ((path (%tls-pins-file-path)))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (in path :direction :input :external-format :utf-8)
          (let* ((*read-eval* nil)
                 (data (read in nil nil)))
            (when (and (listp data) (eql (getf data :version) 1))
              (setf *voyager-tls-pins*
                    (loop for p in (getf data :pins)
                          for h = (getf p :host)
                          for fp = (getf p :fingerprint)
                          when (and (stringp h) (plusp (length h))
                                    (stringp fp) (plusp (length fp)))
                            collect (cons (string-downcase h) (string-downcase fp))))
              t)))))))

(defun voyager-trust-tls-pin (host fingerprint &key (persist-p t))
  "Remember a trusted TLS certificate SHA-256 FINGERPRINT for HOST (and sync to disk/daemon)."
  (when (and (stringp host) (plusp (length host))
             (stringp fingerprint) (plusp (length fingerprint)))
    (let ((lh (string-downcase host))
          (lf (string-downcase fingerprint)))
      (unless (find-if (lambda (p) (and (string= (car p) lh) (string= (cdr p) lf)))
                       *voyager-tls-pins*)
        (push (cons lh lf) *voyager-tls-pins*))
      (when persist-p (voyager-save-tls-pins))
      (cons lh lf))))

(defun voyager-revoke-tls-pin (host &key fingerprint (persist-p t))
  "Revoke remembered TLS certificate pin(s) for HOST (all pins for HOST if FINGERPRINT is NIL)."
  (when (and (stringp host) (plusp (length host)))
    (let ((lh (string-downcase host))
          (lf (and (stringp fingerprint) (string-downcase fingerprint))))
      (setf *voyager-tls-pins*
            (remove-if (lambda (p)
                         (and (string= (car p) lh)
                              (or (null lf) (string= (cdr p) lf))))
                       *voyager-tls-pins*))
      (when persist-p (voyager-save-tls-pins))
      t)))

;;; ---------------------------------------------------------------------------
;;; LRU Live-Tab Budget Enforcement (Reform 4 GB Guard)
;;; ---------------------------------------------------------------------------

(defun voyager-enforce-live-tab-budget (&key protect-tab (max-live (voyager-live-tab-budget))
                                             hibernate-fn)
  "Hibernate least-recently-used live tabs exceeding MAX-LIVE (skipping PROTECT-TAB,
keep-alive tabs like Gmail, and audible tabs). Returns list of hibernated tabs."
  (let* ((live (loop for tab in (voyager-all-tabs)
                     when (eq (web-tab-lifecycle tab) :live)
                       collect tab))
         (excess (- (length live) (max 1 max-live)))
         (hibernated nil))
    (when (> excess 0)
      (let* ((candidates (remove-if (lambda (tab)
                                      (or (eq tab protect-tab)
                                          (web-tab-keep-alive-p tab)
                                          (web-tab-audible-p tab)))
                                    live))
             (sorted (sort (copy-list candidates) #'< :key #'web-tab-last-active-ms)))
        (loop for tab in sorted
              repeat excess
              do (if hibernate-fn
                     (funcall hibernate-fn tab)
                     (setf (web-tab-lifecycle tab) :hibernated
                           (web-tab-surface-id tab) 0
                           (web-tab-loading-p tab) nil))
                 (push tab hibernated))))
    (nreverse hibernated)))
