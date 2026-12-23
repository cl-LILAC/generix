;;;; All I/O, decoding and color analysis run on workers.
(in-package #:generix.lispamp)

(defvar *art-cache-dir* nil "Override the default ~/.cache/generix/lispamp/art/ directory.")
(defvar *art-runner* #'async:run-bounded-command)
(defvar *art-lock* (sb-thread:make-mutex :name "LispAmp cover LRU"))
(defvar *covers* nil)
(defstruct cover key image accent)

(defun rgba (r g b)
  (logior (ash r 24) (ash g 16) (ash b 8) 255))

(defun dominant-accent (image)
  "Vote by brightness and chroma in 64 RGB buckets, ignoring transparent and grey pixels."
  (let* ((data (img:image-rgba image)) (scores (make-array 64 :initial-element 0))
         (colors (make-array 64)) (weights (make-array 64 :initial-element 0))
         (best 0) (result #x40e7a0ff))
    (loop for i from 0 below (length data) by (* 4 (max 1 (floor (length data) 65536)))
          for r = (aref data i) for g = (aref data (+ i 1)) for b = (aref data (+ i 2))
          for high = (max r g b) for chroma = (- high (min r g b))
          when (and (> (aref data (+ i 3)) 127) (>= high 145) (>= chroma 55))
            do (let* ((bin (+ (* 16 (ash r -6)) (* 4 (ash g -6)) (ash b -6)))
                      (weight (* high chroma))
                      (score (incf (aref scores bin) weight)))
                 (when (> weight (aref weights bin))
                   (setf (aref weights bin) weight (aref colors bin) (rgba r g b)))
                 (when (> score best)
                   (setf best score result (aref colors bin)))))
    result))

;; Embed the four original 96 px sleeves in the FASL. A dumped desktop
;; and a live package both work without access to the source tree.
(defmacro sleeve-sheet ()
  (with-open-file (s (merge-pathnames "sleeves.png" (or *compile-file-truename* *load-truename*))
                     :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence bytes s)
      bytes)))
(defparameter *sleeves* (sleeve-sheet))

(defun demo-sleeve (index)
  (img:image-crop (img:decode-png-octets *sleeves*) (* 96 (mod index 4)) 0 96 96
                  :name (aref #("Neon Cartography" "Four Channels" "At the Lantern" "Night Bus")
                              (mod index 4))))

(defun unpack-file-url (url)
  ;; Treat '+' literally and decode UTF-8 percent escapes exactly once.
  (let* ((start (cond ((uiop:string-prefix-p "file:///" url) 7)
                      ((uiop:string-prefix-p "file://localhost/" url) 16)))
         (bytes (when start (sb-ext:string-to-octets url :start start :external-format :utf-8)))
         (pos 0))
    (when (and bytes (not (find-if (lambda (c) (find c "?#")) url)))
      (loop for i from 0 below (length bytes) for c = (aref bytes i) do
        (when (= c 37)
          (unless (< (+ i 2) (length bytes)) (return-from unpack-file-url nil))
          (let ((a (digit-char-p (code-char (aref bytes (incf i))) 16))
                (b (digit-char-p (code-char (aref bytes (incf i))) 16)))
            (unless (and a b) (return-from unpack-file-url nil))
            (setf c (+ (* 16 a) b))))
        (when (< c 32) (return-from unpack-file-url nil))
        (setf (aref bytes pos) c)
        (incf pos))
      (sb-ext:parse-native-namestring (sb-ext:octets-to-string bytes :end pos :external-format :utf-8)))))

(defun https-art-p (url)
  (and (uiop:string-prefix-p "https://" url)
       (let ((end (or (position-if (lambda (c) (find c "/?#")) url :start 8) (length url))))
         (and (> end 8) (alphanumericp (char url 8)) (not (position #\@ url :end end))))
       (every (lambda (c) (and (> (char-code c) 32) (char/= c #\\))) url)))

(defun art-path (url)
  ;; FNV-1a gives the same filename across Lisp process restarts.
  (let ((hash #xcbf29ce484222325))
    (loop for b across (sb-ext:string-to-octets url :external-format :utf-8)
          do (setf hash (ldb (byte 64 0) (* #x100000001b3 (logxor b hash)))))
    (merge-pathnames (format nil "~16,'0X.img" hash)
                     (uiop:ensure-directory-pathname
                      (or *art-cache-dir* (merge-pathnames ".cache/generix/lispamp/art/" (user-homedir-pathname)))))))

(defun decode-art (path)
  ;; Only actual JPEG or WebP bytes may reach the external decoder. In
  ;; particular, a server returning HTML or a playlist is not an image.
  (when (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat (sb-ext:native-namestring path))))
    (let ((header (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0)))
      (with-open-file (in path :element-type '(unsigned-byte 8)) (read-sequence header in))
      (let ((img:*external-image-decoder-p*
              (or (not (mismatch header #(255 216 255) :end1 3))
                  (and (not (mismatch header #(82 73 70 70) :end1 4))
                       (not (mismatch header #(87 69 66 80) :start1 8))))))
        (img:load-image-file path)))))

(defun fetch-art (url)
  (let ((path (art-path url)))
    (when (probe-file path)
      (let ((image (ignore-errors (decode-art path))))
        (when image (return-from fetch-art image))))
    (ensure-directories-exist path)
    (multiple-value-bind (fd tmp) (sb-posix:mkstemp (concatenate 'string (namestring path) ".XXXXXX"))
      (sb-posix:close fd)
      (unwind-protect
           (let ((code (nth-value 2
                         (funcall *art-runner*
                           (list "curl" "-q" "-fsSL" "--globoff" "--proto" "=https" "--proto-redir" "=https"
                                 "--max-filesize" "2097152" "--max-time" "5" "--max-redirs" "4"
                                 "--output" tmp "--" url)
                           :timeout 6 :output-limit 1024))))
             (when (and (eql code 0) (<= 1 (sb-posix:stat-size (sb-posix:stat tmp)) 2097152))
               (let ((image (decode-art (pathname tmp))))
                 (when image
                   (uiop:rename-file-overwriting-target tmp path)
                   (setf (img:image-path image) path (img:image-name image) "LispAmp · Album cover")
                   image))))
        (when (probe-file tmp) (delete-file tmp))))))

(defun cache-cover (key &optional new)
  (sb-thread:with-mutex (*art-lock*)
    (let ((hit (find key *covers* :test #'equal :key #'cover-key)))
      (when (or hit new)
        (setf *covers* (cons (or hit new) (delete hit *covers*)))
        ;; A count alone would let sixteen oversized images retain gigabytes.
        (loop with bytes = 0 for tail on *covers* for count from 1
              do (incf bytes (length (img:image-rgba (cover-image (car tail)))))
              when (or (> count 16) (> bytes (* 64 1024 1024)))
                do (setf *covers* (ldiff *covers* tail)) (return))
        (or hit new)))))

(defun load-cover (key)
  "Worker entry point. Integers identify built-in demo albums, never network URLs."
  (or (cache-cover key)
      (let ((image (cond ((typep key '(integer 0)) (demo-sleeve key))
                         ((and (stringp key) (<= (length key) 4096))
                          (if (https-art-p key) (fetch-art key)
                              (let ((path (unpack-file-url key))) (when path (decode-art path))))))))
        (when image
          (cache-cover key (make-cover :key key :image image :accent (dominant-accent image)))))))
