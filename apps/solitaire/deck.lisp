(in-package #:generix.solitaire)

;; The FASL carries the approved artwork, including in a dumped desktop
;; without the source tree. Decode once, on the first actual game.
(defparameter *lilac-png*
  #.(with-open-file (stream (merge-pathnames "lilac.png" (or *compile-file-truename* *load-truename*))
                            :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
        (read-sequence bytes stream) bytes)))
(defparameter *deck-pixels* nil)

(defun deck-pixels ()
  (or *deck-pixels* (setf *deck-pixels* (load-sheet *lilac-png* 9 7))))
