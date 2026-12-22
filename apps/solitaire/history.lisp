(in-package #:generix.solitaire)

;; The history owns snapshots and navigation only. All Klondike decisions
;; (including turning over the newly exposed card) belong in ADVANCE.
(defstruct history current past future)
(defun record-step (history state)
  (when state
    (push (history-current history) (history-past history))
    (setf (history-future history) nil
          (history-current history) state)))
(defun step-back (history)
  (when (history-past history)
    (push (history-current history) (history-future history))
    (setf (history-current history) (pop (history-past history)))))
(defun step-forward (history)
  (when (history-future history)
    (push (history-current history) (history-past history))
    (setf (history-current history) (pop (history-future history)))))

(defun deal-file ()
  (let ((dir (uiop:getenv "XDG_STATE_HOME")))
    (merge-pathnames "generix/solitaire/last-deal.bin"
                     (if (and dir (uiop:absolute-pathname-p dir))
                         (uiop:ensure-directory-pathname dir)
                         (merge-pathnames ".local/state/" (user-homedir-pathname))))))

;; Store the initial permutation, not implementation-specific random state or
;; writable Lisp forms. Validate it and replay legal moves on resume.
(defun save-deal (history path)
  (let* ((states (reverse (cons (history-current history) (history-past history))))
         (initial (first states))
         (temp (make-pathname :type "tmp" :defaults path)))
    (ensure-directories-exist path)
    (with-open-file (out temp :direction :output :element-type '(unsigned-byte 8)
                              :if-exists :supersede :if-does-not-exist :create)
      (write-byte 1 out)
      (write-byte (deal-draw initial) out)
      (loop for stack across (deal-piles initial) do (write-sequence stack out))
      (dolist (state (rest states)) (write-sequence (deal-action state) out)))
    (uiop:rename-file-overwriting-target temp path)))

(defun resume-deal (path)
  (when (and path (probe-file path))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (let* ((size (file-length in)) (version (read-byte in)) (draw (read-byte in))
             (cards (make-array 52 :element-type '(unsigned-byte 8))))
        (unless (and (= version 1) (member draw '(1 3)) (<= 54 size 300054)
                     (zerop (mod (- size 54) 3)) (= 52 (read-sequence cards in))
                     (loop for x across (sort (copy-seq cards) #'<) for i from 0 always (= i x)))
          (error "Invalid saved deal."))
        (let* ((d (make-deal :draw draw)) (h (make-history :current d))
               (deck (coerce cards 'list)))
          (setf (svref (deal-piles d) +stock+) (subseq deck 0 24)
                deck (nthcdr 24 deck))
          (loop for i from +columns+ below +piles+ for n from 1 do
            (setf (svref (deal-hidden d) i) (1- n)
                  (svref (deal-piles d) i) (subseq deck 0 n)
                  deck (nthcdr n deck)))
          (loop repeat (floor (- size 54) 3) do
            (unless (record-step h (advance (history-current h)
                                            (read-byte in) (read-byte in) (read-byte in)))
              (error "Invalid move in saved deal.")))
          h)))))
