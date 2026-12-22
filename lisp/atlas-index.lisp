;;;; Atlas indexes saved text on a worker. The only persistent data are
;;;; numeric postings. Resolve every row against the current local sources.
(defpackage #:generix.atlas
  (:use #:cl #:generix.protocol)
  (:local-nicknames (#:p #:generix.palette) (#:hb #:generix.handbook)
                    (#:wb #:generix.workbench) (#:ed #:generix.editor)
                    (#:fb #:generix.file-browser) (#:win #:generix.windows)
                    (#:async #:generix.async) (#:s2 #:generix.side2)
                    (#:pm #:generix.presentation-menu) (#:ui #:generix.ui)
                    (#:mc #:generix.side2-ui) (#:cl2 #:cl-side2)))
(in-package #:generix.atlas)

(defconstant +file-limit+ (* 512 1024))
(defconstant +text-limit+ (* 8 1024 1024))
(defconstant +row-limit+ 80000)
(defconstant +file-count+ 1500)

(defstruct document source title path root page)
(defstruct passage document line text)
(defstruct corpus
  (rows (make-array 512 :adjustable t :fill-pointer 0))
  (characters 0) (files 0) (entries 0) (skipped 0) (limited nil))
(defstruct index corpus postings cached-p memory-only-p)

(defun add-line (corpus document line text)
  (when (and (plusp (length text))
             (find-if-not (lambda (c) (find c '(#\Space #\Tab #\Return))) text))
    (when (or (>= (length (corpus-rows corpus)) +row-limit+)
              (> (+ (length text) (corpus-characters corpus)) +text-limit+))
      (setf (corpus-limited corpus) t)
      (throw 'full nil))
    (incf (corpus-characters corpus) (length text))
    (vector-push-extend (make-passage :document document :line line :text text)
                        (corpus-rows corpus))))

(defun handbook-text (line)
  ;; Follow the reader's inline formatting, without building UI nodes or
  ;; consulting a mutable keymap on the indexing thread.
  (if (equal (hb::item-kind line) "code")
      (hb::line-text line)
      (let ((text (with-output-to-string (out)
                    (loop for part across (hb::line-parts line)
                          do (if (stringp part)
                                 (hb::map-markup part (lambda (s face)
                                                        (declare (ignore face))
                                                        (write-string s out)))
                                 (write-string (hb::part-text part) out))))))
        (if (equal (hb::item-kind line) "heading")
            (string-trim '(#\# #\Space) text)
            text))))

(defun collect-book (corpus book)
  (loop for page across (hb::edition-pages book)
        for doc = (make-document :source :handbook :page (hb::item-id page)
                                 :title (hb::item-label page))
        do (loop for line across (hb::chapter-lines page)
                 unless (member (hb::item-kind line) '("blank" "fence") :test #'equal)
                   do (add-line corpus doc (hb::line-number-of line) (handbook-text line)))))

(defun text-file-p (path notes-p)
  (if notes-p
      (equal "md" (pathname-type path))
      (or (member (pathname-type path)
                  '("md" "txt" "org" "rst" "lisp" "asd" "cl" "lsp" "c" "h" "cpp" "hpp"
                    "py" "rs" "go" "sh" "js" "ts" "html" "css" "tex" "adoc")
                  :test #'equalp)
          (member (file-namestring path) '("README" "LICENSE" "Makefile") :test #'equal))))

(defun read-text-file (path root)
  ;; Do not follow a replaced file, descend through a link or block on a FIFO.
  (unless (and (equal path (truename path)) (uiop:subpathp path root))
    (error "File moved outside the selected folder"))
  (let ((fd (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock sb-posix:o-nofollow))))
    (unwind-protect
         (let* ((stat (sb-posix:fstat fd)) (size (sb-posix:stat-size stat)))
           (unless (and (sb-posix:s-isreg (sb-posix:stat-mode stat)) (<= 0 size +file-limit+))
             (error "Not a small regular file"))
           (let ((bytes (make-array (1+ size) :element-type '(unsigned-byte 8))))
             (with-open-stream (s (sb-sys:make-fd-stream fd :input t :element-type '(unsigned-byte 8)))
               (setf fd nil)
               (unless (and (= size (read-sequence bytes s)) (not (position 0 bytes :end size)))
                 (error "Binary or changing file")))
             (sb-ext:octets-to-string bytes :external-format :utf-8 :end size)))
      (when fd (sb-posix:close fd)))))

(defun collect-text (corpus path root notes-p)
  (let* ((text (read-text-file path root))
         (doc (make-document :source (if notes-p :notes :folders) :root root :path path
                             :title (if notes-p (wb::local-note-id path root)
                                        (file-namestring path)))))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil) while line for n from 1
            do (add-line corpus doc n line)))))

(defun collect-folder (corpus root notes-p seen)
  (labels ((skip () (incf (corpus-skipped corpus)))
           (walk (dir depth)
             (when (or (> depth 24) (not (equal dir (truename dir))))
               (skip)
               (return-from walk))
             (let (children)
               (sb-ext:map-directory
                (lambda (path)
                  ;; A directory full of non-text files must also be bounded.
                  (when (> (incf (corpus-entries corpus)) 50000)
                    (setf (corpus-limited corpus) t)
                    (throw 'full nil))
                  (let ((name (file-namestring path)))
                    (unless (or (char= #\. (char name 0))
                                (and notes-p (wb::hidden-note-name-p name))
                                (member name '("node_modules" "build" "target" "dist") :test #'equal))
                      (push path children))))
                dir :directories :as-files :classify-symlinks nil)
               ;; Order must remain stable for disk postings and equal-score ties.
               (dolist (path (sort children #'string< :key #'file-namestring))
                 (handler-case
                     (let ((mode (sb-posix:stat-mode (sb-posix:lstat path))))
                       (cond ((sb-posix:s-isdir mode)
                              (walk (uiop:ensure-directory-pathname path) (1+ depth)))
                             ((and (sb-posix:s-isreg mode) (text-file-p path notes-p)
                                   (not (gethash path seen)))
                              (when (>= (corpus-files corpus) +file-count+)
                                (setf (corpus-limited corpus) t)
                                (throw 'full nil))
                              (setf (gethash path seen) t)
                              (incf (corpus-files corpus))
                              (collect-text corpus path root notes-p))))
                   (error () (skip)))))))
    (let ((dir (uiop:ensure-directory-pathname root)))
      (unless (and (uiop:absolute-pathname-p dir) (equal dir (truename dir)))
        (error "Expected an absolute, non-symlink folder"))
      (walk dir 0))))

(defun collect-sources (book-p notes folders)
  (let ((corpus (make-corpus)) (seen (make-hash-table :test #'equal)))
    (catch 'full
      (when book-p
        (handler-case (collect-book corpus (hb::read-edition (hb:handbook-path)))
          (error () (incf (corpus-skipped corpus)))))
      (when notes
        (handler-case (collect-folder corpus notes t seen)
          (error () (incf (corpus-skipped corpus)))))
      (dolist (folder folders)
        (handler-case (collect-folder corpus (sb-ext:parse-native-namestring folder) nil seen)
          (error () (incf (corpus-skipped corpus))))))
    corpus))

;;; Each three-character window maps to a bucket. Store one posting per
;;; distinct (bucket, row), then check literal text to resolve collisions.
;;; Words 0..N are offsets. The remaining words are sorted row numbers.
(defconstant +buckets+ 32768)
(deftype words () '(simple-array (unsigned-byte 32) (*)))

(declaim (inline gram))
(defun gram (text i)
  (flet ((code (offset) (char-code (char-upcase (char text (+ i offset))))))
    (logand (1- +buckets+) (+ (* 1009 (code 0)) (* 37 (code 1)) (code 2)))))

(defun map-grams (rows emit)
  (let ((seen (make-array +buckets+ :element-type '(signed-byte 32) :initial-element -1)))
    (loop for row across rows for id from 0 for text = (passage-text row)
          do (loop for i below (- (length text) 2) for g = (gram text i)
                   unless (= id (aref seen g))
                     do (setf (aref seen g) id)
                        (funcall emit g id)))))

(defun build-postings (rows)
  (let ((next (make-array +buckets+ :element-type '(unsigned-byte 32) :initial-element 0))
        (size (1+ +buckets+)))
    (map-grams rows (lambda (g id) (declare (ignore id)) (incf (aref next g))))
    (dotimes (g +buckets+)
      (let ((count (aref next g)))
        (setf (aref next g) size)
        (incf size count)))
    (let ((data (make-array size :element-type '(unsigned-byte 32))))
      (replace data next)
      (setf (aref data +buckets+) size)
      (map-grams rows (lambda (g id)
                        (setf (aref data (aref next g)) id)
                        (incf (aref next g))))
      data)))

(defun map-matches (index term emit)
  ;; Start with the shortest posting list, even if the phrase starts with
  ;; something common like "the". A query never scans the filesystem.
  (when (>= (length term) 3)
    (let ((rows (corpus-rows (index-corpus index)))
          (data (index-postings index)) (lo 0) (hi most-positive-fixnum))
      (declare (type words data))
      (loop for i below (- (length term) 2) for g = (gram term i)
            for start = (aref data g) for end = (aref data (1+ g))
            when (< (- end start) (- hi lo)) do (setf lo start hi end))
      (loop for j from lo below hi for id = (aref data j)
            for row = (aref rows id)
            for hit = (p::%search-ci term (passage-text row))
            when hit do (funcall emit rows id hit)))))

;;; A disposable binary index. Fingerprint the actual lines, including their
;;; boundaries, to catch same-size edits even in the same filesystem tick.
(defun fingerprint (rows)
  (let ((acc 5381))
    (declare (type (unsigned-byte 32) acc))
    (loop for row across rows for text = (passage-text row)
          do (setf acc (ldb (byte 32 0) (+ (* acc 33) (length text))))
             (loop for c across text
                   do (setf acc (ldb (byte 32 0) (+ (* acc 33) (char-code c))))))
    acc))

(defun checksum (data)
  (declare (type words data))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (loop for n across data do (setf acc (ldb (byte 32 0) (+ (* acc 33) n))))
    acc))

(defun cache-path ()
  (merge-pathnames "generix/atlas/postings-v1.bin"
                   (uiop:ensure-directory-pathname
                    (or (uiop:getenvp "XDG_CACHE_HOME")
                        (merge-pathnames ".cache/" (user-homedir-pathname))))))

(defun load-postings (path fingerprint corpus)
  (ignore-errors
    (let ((fd (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock sb-posix:o-nofollow))))
      (unwind-protect
           (let* ((stat (sb-posix:fstat fd)) (bytes (sb-posix:stat-size stat))
                  (size (- (floor bytes 4) 2)) (rows (length (corpus-rows corpus))))
             (when (and (sb-posix:s-isreg (sb-posix:stat-mode stat)) (zerop (mod bytes 4))
                        (<= (1+ +buckets+) size (+ 1 +buckets+ (corpus-characters corpus))))
               (with-open-stream (in (sb-sys:make-fd-stream fd :input t :element-type '(unsigned-byte 32)))
                 (setf fd nil)
                 (when (= (read-byte in) fingerprint)
                   (let ((check (read-byte in)) (data (make-array size :element-type '(unsigned-byte 32))))
                     (when (and (= (read-sequence data in) size) (= check (checksum data))
                                (= (aref data 0) (1+ +buckets+))
                                (= (aref data +buckets+) size)
                                (loop for i below +buckets+ always (<= (aref data i) (aref data (1+ i))))
                                (loop for i from (1+ +buckets+) below size always (< (aref data i) rows)))
                       data))))))
        (when fd (sb-posix:close fd))))))

(defun save-postings (path fingerprint data)
  (ensure-directories-exist path :mode #o700)
  (multiple-value-bind (fd tmp) (sb-posix:mkstemp (concatenate 'string (sb-ext:native-namestring path) ".XXXXXX"))
    (unwind-protect
         (progn
           (with-open-stream (out (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 32)))
             (setf fd nil)
             (write-byte fingerprint out)
             (write-byte (checksum data) out)
             (write-sequence data out))
           (sb-posix:rename tmp path)
           (setf tmp nil))
      (when fd (ignore-errors (sb-posix:close fd)))
      (when tmp (ignore-errors (sb-posix:unlink tmp))))))

(defun index-corpus-text (corpus path &key force)
  (let* ((rows (corpus-rows corpus)) (stamp (fingerprint rows))
         (cached (unless force (load-postings path stamp corpus)))
         (data (or cached (build-postings rows))))
    (make-index :corpus corpus :postings data :cached-p (not (null cached))
                :memory-only-p (unless cached
                                 (handler-case (progn (save-postings path stamp data) nil)
                                   (error () t))))))
