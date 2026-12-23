(in-package #:generix.workbench)

;;; The session keeps the same model while the Workbench is stowed. Capture
;;; buffer objects rather than names, which need not be unique.
(defun picker-workbench ()
  (let* ((session (current-session))
         (win (and session (generix.session:session-workbench-win session))))
    (when win (native-window-app win))))

(defun show-picked-buffer (app buffer)
  (when (and (eq app (picker-workbench)) (surface-workbench))
    (select-buffer app buffer)
    (setf (workbench-focused-split app) :primary)
    (focus-workspace app)))

(defun picker-buffer-path (path)
  (if path
      (let ((name (namestring path)) (root (namestring (workbench-workspace-root))))
        (if (uiop:string-prefix-p root name) (subseq name (length root)) name))
      "Unsaved buffer"))

(defun buffer-picker-items (app)
  (when app
    (loop for doc in (documents app)
          unless (and (notes-model app) (note-buffer-p app doc))
            collect (let ((buffer doc) (path (ed:buffer-pathname doc)))
                      (make-instance 'generix.palette:palette-item
                        :kind :buf :badge "[BUF]" :object buffer
                        :label (buffer-display-name buffer)
                        :detail (picker-buffer-path path)
                        :action-fn (lambda ()
                                     (when (member buffer (documents app))
                                       (show-picked-buffer app buffer))))))))

(define-command switch-workbench-buffer ((ignored presentation-object))
    (:keybinding "Super-Ctrl-b")
  "Switch Workbench Editor buffers in Meta-Run. An asterisk marks unsaved edits."
  (declare (ignore ignored))
  (let ((items (buffer-picker-items (picker-workbench))))
    (generix.palette:open-meta-run-picker
     "Workbench  /  Editor buffers" items (unless items "No open Editor buffers"))))

;;; One running operation and at most one replacement. A closed picker or
;;; changed root must never receive results from an earlier request.
(defvar *picker-channel* (generix.async:make-async-channel))
(defvar *picker-receiver* nil)
(defvar *next-picker-job* nil)

(defun start-picker-job (job receiver)
  (if *picker-receiver*
      (setf *next-picker-job* (lambda () (start-picker-job job receiver)))
      (progn
        (generix.async:submit-async-job job :name "Workbench file picker"
                                           :timeout 4 :channel *picker-channel*)
        (setf *picker-receiver* receiver))))

(defun poll-picker-job (session)
  (declare (ignore session))
  (when *picker-receiver*
    (dolist (reply (generix.async:channel-drain *picker-channel*))
      (let ((receive (shiftf *picker-receiver* nil))
            (next (shiftf *next-picker-job* nil)))
        (if next (funcall next) (funcall receive reply))))))

(generix.session:register-session-poller :workbench-picker 'poll-picker-job)

(defconstant +picker-byte-limit+ (* 2 1024 1024))

(defun read-picker-file (path root)
  "Read a complete, regular UTF-8 file off the desktop thread, or reject it."
  (let ((true (truename path)))
    (unless (and (equal true path) (uiop:subpathp true root))
      (error "File moved outside the workspace"))
    (let ((fd (sb-posix:open true (logior sb-posix:o-rdonly sb-posix:o-nonblock
                                          sb-posix:o-nofollow))))
      (unwind-protect
           (let* ((stat (sb-posix:fstat fd)) (size (sb-posix:stat-size stat)))
             (unless (and (sb-posix:s-isreg (sb-posix:stat-mode stat))
                          (<= 0 size +picker-byte-limit+))
               (error "Choose a regular text file up to 2 MiB"))
             (let ((bytes (make-array (1+ size) :element-type '(unsigned-byte 8))))
               (with-open-stream (in (sb-sys:make-fd-stream fd :input t
                                          :element-type '(unsigned-byte 8) :auto-close t))
                 (setf fd nil)
                 (unless (= size (read-sequence bytes in))
                   (error "File changed during read")))
               (when (position 0 bytes :end size) (error "Cannot edit binary file"))
               (let ((text (sb-ext:octets-to-string bytes :end size :external-format :utf-8)))
                 (values (ed:make-editor-buffer :name (file-namestring true) :pathname true :text text)
                         (file-version stat text)))))
        (when fd (sb-posix:close fd))))))

(defun pick-workspace-file (path root &key allow-outside-p)
  (unless (or allow-outside-p (equal root (workbench-workspace-root)))
    (return-from pick-workspace-file nil))
  (let* ((win (surface-workbench)) (app (and win (native-window-app win))))
    (when app
      (flet ((existing () (find path (documents app) :key #'ed:buffer-pathname :test #'equal))
             (show (buffer)
               (remember-recent-path (namestring path))
               (show-picked-buffer app buffer)
               (status app (format nil "Opened ~A" (file-namestring path)))))
        (let ((open (existing)))
          (if open
              (show open)
              (progn
                (status app (format nil "Reading ~A..." (file-namestring path)))
                (start-picker-job
                 (lambda () (read-picker-file path root))
                 (lambda (reply)
                   (when (and (eq app (picker-workbench))
                              (or allow-outside-p (equal root (workbench-workspace-root))))
                     (cond ((existing) (show (existing)))
                           ((eq :ok (first reply))
                            (setf (gethash (second reply) (file-versions app)) (third reply))
                            (show (second reply)))
                           (t (status app (format nil "Cannot open ~A: ~A"
                                                  (file-namestring path) (second reply)))))))))))))))

(defun file-picker-items (files root &key extra-roots)
  (let ((seen (make-hash-table :test #'equal))
        (items nil))
    (dolist (entry files)
      (destructuring-bind (relative . full) entry
        (setf (gethash full seen) t)
        (let ((path (sb-ext:parse-native-namestring full)))
          (push (make-instance 'generix.palette:palette-item
                  :kind :file :object path :label (file-namestring path) :detail relative
                  :action-fn (lambda () (pick-workspace-file path root)))
                items))))
    (dolist (extra extra-roots)
      (destructuring-bind (eroot efiles) extra
        (let ((leaf (or (car (last (pathname-directory eroot))) (namestring eroot))))
          (dolist (entry efiles)
            (destructuring-bind (relative . full) entry
              (unless (gethash full seen)
                (setf (gethash full seen) t)
                (let ((path (sb-ext:parse-native-namestring full))
                      (droot eroot))
                  (push (make-instance 'generix.palette:palette-item
                          :kind :file :badge "[ATL]" :object path
                          :label (file-namestring path)
                          :detail (format nil "~A/~A" leaf relative)
                          :action-fn (lambda () (pick-workspace-file path droot :allow-outside-p t)))
                        items))))))))
    (nreverse items)))

(defun %file-picker-fallback (root)
  "Return a fallback builder closure for Meta-Run's global file finder rooted at ROOT."
  (lambda (query)
    (multiple-value-bind (path sensible-p disp) (resolve-new-buffer-path query root)
      (declare (ignore path))
      (if sensible-p
          (make-instance 'generix.palette:palette-item
            :kind :file :badge "[NEW]"
            :label (format nil "Create ~A" disp)
            :detail "Open empty buffer in Workbench Editor (writes on Ctrl+S)"
            :action-fn (lambda ()
                         (let* ((win (surface-workbench))
                                (app (and win (native-window-app win))))
                           (when app
                             (open-or-create-file app query :base-dir root)))))
          (make-instance 'generix.palette:palette-item
            :kind :buf :badge "[NEW]"
            :label "New untitled buffer"
            :detail (format nil "Path ~S not valid — Save As dialog prompts on Ctrl+S" query)
            :action-fn (lambda ()
                         (let* ((win (surface-workbench))
                                (app (and win (native-window-app win))))
                           (when app
                             (open-or-create-file app nil :base-dir root)))))))))

(define-command find-workbench-file ((ignored presentation-object))
    (:keybinding "Super-Ctrl-s")
  "Fuzzy-find a workspace or Atlas folder file in Meta-Run (Super+Ctrl+S / Super+Ctrl+P) and open it in Workbench Editor, or create a new buffer when no file matches."
  (declare (ignore ignored))
  (let* ((root (workbench-workspace-root))
         (limit *workspace-file-index-limit*)
         (atlas-dirs (%atlas-configured-folders))
         (leaf (car (last (pathname-directory root))))
         (win (generix.palette:open-meta-run-picker
               (format nil "Workbench  /  Files    ~A/" (if (stringp leaf) leaf ""))
               nil "Scanning workspace...")))
    (when win
      (start-picker-job
       (lambda ()
         (multiple-value-bind (files prefix) (scan-workspace-files root limit)
           (let* ((parsed-root (sb-ext:parse-native-namestring prefix))
                  (extra (loop for adir in atlas-dirs
                               for afiles = (scan-workspace-files adir (min 512 limit))
                               when afiles collect (list adir afiles))))
             (values files prefix (file-picker-items files parsed-root :extra-roots extra)))))
       (lambda (reply)
         (when (eq win (generix.palette:meta-run-window))
           (cond ((not (equal root (workbench-workspace-root)))
                  (generix.palette:update-meta-run-picker win nil "Workspace changed. Reopen the picker." nil))
                 ((eq :error (first reply))
                  (generix.palette:update-meta-run-picker win nil "Could not scan this workspace" nil))
                 (t
                  (destructuring-bind (ok files prefix items) reply
                    (declare (ignore ok))
                    (setf *workspace-file-index* files *workspace-file-index-root* prefix)
                    (generix.palette:update-meta-run-picker
                     win items
                     (unless files "No workspace files — type a path to create")
                     (%file-picker-fallback root)))))))))
    win))
