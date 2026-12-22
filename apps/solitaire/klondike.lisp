;;;; Piles have the playable end first. A move changes just the pile vector
;;;; and the two affected lists, so previous deals are safe to keep for undo.
(uiop:define-package #:generix.solitaire
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme #:generix.games)
  (:export #:solitaire-app #:solitaire-package-version #:solitaire-package-self-check
           #:open-solitaire #:tableau-fit-p))
(in-package #:generix.solitaire)

(defconstant +stock+ 0)
(defconstant +waste+ 1)
(defconstant +homes+ 2)
(defconstant +columns+ 6)
(defconstant +piles+ 13)
(defconstant +back+ 52)
(defstruct deal
  (piles (make-array +piles+ :initial-element nil))
  (hidden (make-array +piles+ :initial-element 0))
  (draw 1) (moves 0) action)

(defun suit (card) (floor card 13))
(defun rank (card) (1+ (mod card 13)))
(defun red-p (card) (<= 1 (suit card) 2))
(defun card-name (card)
  (format nil "~A of ~A" (aref #("Ace" "Two" "Three" "Four" "Five" "Six" "Seven"
                                 "Eight" "Nine" "Ten" "Jack" "Queen" "King") (mod card 13))
          (aref #("clubs" "diamonds" "hearts" "spades") (suit card))))
(defun pile (deal i) (svref (deal-piles deal) i))
(defun hidden (deal i) (svref (deal-hidden deal) i))
(defun exposed (deal i) (- (length (pile deal i)) (hidden deal i)))
(defun won-p (deal)
  (loop for i from +homes+ below +columns+ always (= (length (pile deal i)) 13)))

(defun shuffled (seed)
  (let ((cards (coerce (loop for i below 52 collect i) 'vector))
        (rng (sb-ext:seed-random-state seed)))
    (loop for i downfrom 51 above 0 do
      (rotatef (svref cards i) (svref cards (random (1+ i) rng))))
    (coerce cards 'list)))

(defun new-deal (seed draw)
  (let ((d (make-deal :draw draw)) (deck (shuffled seed)))
    (loop for row from +columns+ below +piles+ do
      (loop for i from row below +piles+ do
        (push (pop deck) (svref (deal-piles d) i)))
      (setf (svref (deal-hidden d) row) (- row +columns+)))
    (setf (svref (deal-piles d) +stock+) deck)
    d))

(defun tableau-fit-p (card target)
  "Can CARD head a run on TARGET? Use NIL for an empty column.
Cards are integers 0 through 51, ace to king in clubs, diamonds, hearts, spades."
  (if target
      (and (= (1+ (rank card)) (rank target))
           (not (eq (red-p card) (red-p target))))
      (= 13 (rank card))))

(defun movable-p (d from n)
  ;; Every face-up tableau sequence is already descending and alternating.
  (and (< +stock+ from +piles+) (<= 1 n (exposed d from))
       (or (= n 1) (>= from +columns+))))

(defun move-rule (d from n to)
  "Return a legal move's rule or NIL, plus the explanation used by the table."
  (cond
    ((or (= from to) (not (movable-p d from n)) (not (<= +homes+ to (1- +piles+))))
     (values nil "Choose a face-up card and another pile."))
    ((< to +columns+)
     (let ((card (first (pile d from))))
       (cond ((/= n 1) (values nil "Move one card at a time to a foundation."))
             ((/= (suit card) (- to +homes+)) (values nil "Use the matching suit."))
             ((/= (rank card) (1+ (length (pile d to))))
              (values nil "Build up from the ace without skipping ranks."))
             (t (values :home "Next in suit, from ace to king.")))))
    (t (let ((card (nth (1- n) (pile d from))) (target (first (pile d to))))
         (cond ((tableau-fit-p card target)
                (values :column (if target "One rank lower and opposite in colour."
                                    "A king can start an empty column.")))
               ((not target) (values nil "Only a king can start an empty column."))
               ((eq (red-p card) (red-p target)) (values nil "Alternate red and black cards."))
               (t (values nil "Place this card on the next higher rank.")))))))

(defun advance (d from n to)
  "Apply a checked action, or return NIL without changing D. Stock uses (0 0 1)."
  (let* ((stock-p (= from +stock+))
         (rule (if stock-p
                   (and (= n 0) (= to +waste+) (or (pile d +stock+) (pile d +waste+)))
                   (move-rule d from n to))))
    (when rule
      (let ((p (copy-seq (deal-piles d))) (h (copy-seq (deal-hidden d))))
        (cond ((and stock-p (null (pile d +stock+)))
               (setf (svref p +stock+) (reverse (pile d +waste+))
                     (svref p +waste+) nil))
              (stock-p
               (dotimes (i (min (deal-draw d) (length (pile d +stock+))))
                 (push (pop (svref p +stock+)) (svref p +waste+))))
              (t (setf (svref p to) (append (subseq (pile d from) 0 n) (pile d to))
                       (svref p from) (nthcdr n (pile d from)))
                 (when (and (plusp (hidden d from)) (= n (exposed d from)))
                   (decf (svref h from)))))
        (make-deal :piles p :hidden h :draw (deal-draw d) :moves (1+ (deal-moves d))
                   :action (list from n to))))))

(defun home-for (card) (+ +homes+ (suit card)))
(defun destination (d from n)
  (when (movable-p d from n)
    (loop for to from +homes+ below +piles+
          when (move-rule d from n to) return to)))

(defun finishable-p (d)
  (and (not (won-p d)) (null (pile d +stock+)) (<= (length (pile d +waste+)) 1)
       (every #'zerop (deal-hidden d))))

(defun next-home (d)
  (loop for i from +waste+ below +piles+ for card = (first (pile d i))
        thereis (and card (or (= i +waste+) (>= i +columns+))
                     (advance d i 1 (home-for card)))))
