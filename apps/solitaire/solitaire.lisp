(in-package #:generix.solitaire)

(defun play (b from n to)
  (let* ((history (journal b)) (d (current b)) (next (advance d from n to)))
    (cond (next (record-step history next) (changed b))
          (t (reset-selection b)
             (message-line b (if (zerop from) "Stock and waste are empty."
                                 (nth-value 1 (move-rule d from n to))))))
    next))

(defun navigate (b direction)
  (if (funcall direction (journal b))
      (changed b)
      (progn (reset-selection b) (message-line b "No further move in this direction."))))

(defun finish-deal (b)
  (reset-selection b)
  (if (finishable-p (current b))
      (progn (loop while (record-step (journal b) (next-home (current b))))
             (changed b))
      (message-line b "Expose every card and empty the stock before finishing.")))

(defun restart-deal (b &optional draw)
  (let ((h (journal b)))
    (setf (journal b)
          (make-history :current
                        (if draw (new-deal (random (ash 1 32) (make-random-state t)) draw)
                            (or (car (last (history-past h))) (current b)))))
    (changed b)))

(defun choose (b ch)
  (setf (selection b) ch)
  (let* ((d (current b)) (from (choice-from ch)) (n (choice-count ch))
         (to (destination d from n)))
    (message-line b (if to
                        (format nil "~A: ~A" (card-name (face-at d ch))
                                (nth-value 1 (move-rule d from n to)))
                        "No legal destination for this card."))))

(defun hint (b)
  (reset-selection b)
  (let ((d (current b)))
    (loop for i in '(1 6 7 8 9 10 11 12) do
      (loop for n from (if (= i +waste+) 1 (exposed d i)) downto 1
            for to = (destination d i n)
            when (and to (not (and (>= to +columns+) (null (pile d to))
                                    (>= i +columns+) (= n (length (pile d i))))))
              do (return-from hint (choose b (make-choice :from i :count n)))))
    (message-line b (cond ((won-p d) "All four suits complete.")
                          ((pile d +stock+) "Try drawing from the stock.")
                          ((pile d +waste+) "Recycle the waste or undo a move.")
                          (t "Try undoing a move or bringing back a foundation card.")))))

(defun show-menu (b x y title items)
  (reset-selection b)
  (setf (menu b) (make-popup :title title :items items
                             :x (max 0 (min x (- (ui-w b) +menu-width+ 4)))
                             :y (max 0 (min y (- (ui-h b) (* +row+ (1+ (length items))) 4))))))

(defun game-menu (b)
  (show-menu b 3 0 "Klondike"
             (list (cons "New deal - draw one" (lambda () (restart-deal b 1)))
                   (cons "New deal - draw three" (lambda () (restart-deal b 3)))
                   (cons "Restart this deal" (lambda () (restart-deal b))))))

(defun show-object (object)
  (invoke-command 'open-inspector nil)
  (invoke-command 'inspect-anything object))

(defun explore (b x y from n)
  (let* ((d (current b)) (choice (make-choice :from from :count n))
         (card (face-at d choice)) (to (destination d from n))
         (rule (if (and to (< to +columns+)) 'move-rule 'tableau-fit-p)))
    (show-menu b x y (card-name card)
               (list (cons "Explain move" (lambda () (choose b choice)))
                     (cons "Inspect card"
                           (lambda () (show-object (list :card card :name (card-name card)
                                                        :rank (rank card) :suit (suit card)
                                                        :colour (if (red-p card) :red :black)))))
                     (cons "Inspect pile" (lambda () (show-object (pile d from))))
                     (cons "View rule definition" (lambda () (invoke-command 'edit-source rule)))))))

(defun click-menu (b x y)
  (let* ((m (menu b)) (dy (- y (popup-y m)))
         (action (and (<= 0 (- x (popup-x m)) (1- +menu-width+))
                      (>= dy +row+) (cdr (nth (1- (floor dy +row+)) (popup-items m))))))
    (reset-selection b)
    (when action (funcall action))))

(defun press-card (b x y button)
  (when (menu b) (click-menu b x y) (return-from press-card t))
  (multiple-value-bind (i n) (pick b x y)
    (let ((s (selection b)) (d (current b)))
      (cond ((null i) (reset-selection b))
            ((= button 273)
             (if (and (plusp i) (plusp n)) (explore b x y i n) (game-menu b)))
            ((and (= button 274) (plusp i) (= n 1))
             (play b i 1 (home-for (first (pile d i)))))
            ((/= button 272) nil)
            ((= i +stock+) (play b +stock+ 0 +waste+))
            ((and s (/= (choice-from s) i)) (play b (choice-from s) (choice-count s) i))
            ((movable-p d i n)
             (let* ((pick (make-choice :from i :count n))
                    (left (pile-x b i))
                    (top (if (< i +columns+) (pile-y b i) (card-y b i n))))
               (setf (drag b) (make-grab :choice pick :x left :y top :dx (- x left) :dy (- y top)))
               (return-from press-card (values t b))))
            (t (reset-selection b)))))
  t)

(defun release-card (b g x y)
  (let* ((p (grab-choice g)) (i (choice-from p)) (n (choice-count p))
         (now (get-internal-real-time)) (card (face-at (current b) p)))
    (setf (drag b) nil)
    (cond ((grab-moving g)
           (let ((to (pick b x y)))
             (if (and to (/= i to)) (play b i n to) (refresh b))))
          ((and (= n 1) (eql card (last-click b))
                (< (- now (last-time b)) (floor internal-time-units-per-second 2)))
           (play b i 1 (home-for card)))
          ((equalp (selection b) p) (reset-selection b) (message-line b "Selection cleared."))
          (t (choose b p) (setf (last-click b) card (last-time b) now)))))

(defmethod ui-handle-pointer ((b card-table) phase x y button mods)
  (declare (ignore mods))
  (let ((x (- x (ui-x b))) (y (- y (ui-y b))) (g (drag b)))
    (case phase
      (:press (if g (values t b) (press-card b x y button)))
      (:cancel (refresh b) t)
      (:motion
       (when g
         (let ((left (- x (grab-dx g))) (top (- y (grab-dy g))))
           (when (or (grab-moving g) (> (abs (- left (grab-x g))) 3)
                     (> (abs (- top (grab-y g))) 3))
             (let* ((was-moving (grab-moving g))
                    (old-x (grab-x g)) (old-y (grab-y g))
                    (n (choice-count (grab-choice g)))
                    (stack-h (+ (ch b) (* (1- n) (floor (cw b) 4)))))
               (unless was-moving (message-line b "Drop on a highlighted pile."))
               (setf (grab-moving g) t (grab-x g) left (grab-y g) top)
               (if was-moving
                   (invalidate-drag-rect b
                                         (- (min old-x left) 2)
                                         (- (min old-y top) 2)
                                         (+ (max old-x left) (cw b) 8)
                                         (+ (max old-y top) stack-h 10))
                   (ui-invalidate b))))))
       t)
      (:release (when (and g (= button 272)) (release-card b g x y)) t))))

(defclass solitaire-app (ui-window-app)
  ((table :reader board)
   (file :initarg :file :initform (deal-file) :reader game-path))
  (:default-initargs :title "Solitaire")
  (:documentation "Native Klondike window with a local, resumable deal."))

(defmethod initialize-instance :after ((app solitaire-app) &key)
  (let* ((file (game-path app))
         (saved (handler-case (resume-deal file) (error () :invalid)))
         (b (make-instance 'card-table :file file
                           :history (if (history-p saved) saved
                                        (make-history :current (new-deal (random (ash 1 32) (make-random-state t)) 1)))
                           :status (ui-lbl "" :weight 1 :shrink-p t)
                           :tally (ui-lbl "" :font :mono-small))))
    (setf (slot-value app 'table) b)
    (ui-attach (ui-app-root app)
               (ui-col :padding 0 :gap 0
                 (ui-toolbar
                   (ui-btn "Game" (lambda () (game-menu b)) :tooltip "New deal or restart")
                   (ui-btn "Undo" (lambda () (navigate b #'step-back)) :tooltip "Ctrl+Z")
                   (ui-btn "Redo" (lambda () (navigate b #'step-forward)) :tooltip "Ctrl+Y")
                   (ui-btn "Hint" (lambda () (hint b)) :tooltip "Show a legal move")
                   (ui-btn "Finish" (lambda () (finish-deal b)) :tooltip "Send exposed cards home")
                   (ui-lbl "Klondike" :align :right :weight 1 :shrink-p t))
                 b (ui-status-bar (status b) (tally b))))
    (refresh b (case saved
                 (:invalid "Unreadable save. Starting a fresh deal.")
                 ((nil) "Click the stock to draw. Right-click a card to explore.")
                 (otherwise "Resumed your last deal.")))))

(defmethod generix.windows:app-handle-key ((app solitaire-app) win eng kc ks mods state)
  (let ((b (board app)))
    (cond ((/= state 1) (call-next-method))
          ((= ks #xff1b) (reset-selection b) (message-line b "Selection cleared.") t)
          ((and (logtest 4 mods) (= ks #x7a)) (navigate b #'step-back) t)
          ((and (logtest 4 mods) (= ks #x79)) (navigate b #'step-forward) t)
          ((and (= ks #x20) (zerop mods)) (play b 0 0 1) t)
          (t (call-next-method)))))

(defvar *solitaire-window* nil)

(defmethod generix.windows:app-window-closing :before ((app solitaire-app) w)
  (when (eq w *solitaire-window*) (setf *solitaire-window* nil))
  (release-table-cache (board app)))

(define-application solitaire (:title "Solitaire" :default-activity :dev)
  "Play Klondike with the illustrated LILAC deck."
  (make-instance 'solitaire-app))

(define-command open-solitaire ((object presentation-object)) ()
  "Open or return to the current Klondike deal."
  (declare (ignore object))
  (setf *solitaire-window*
        (generix.session:open-session-tool 'solitaire :existing *solitaire-window*)))

(defun solitaire-package-version ()
  "Return the version of the Solitaire package."
  "0.1.0")

(defun solitaire-package-self-check ()
  "Check a draw and the bundled deck before activating this package."
  (let ((d (new-deal 42 1)))
    (assert (= 23 (length (pile (advance d 0 0 1) 0))))
    (assert (deck-pixels)))
  (list :ok t :app :solitaire :version (solitaire-package-version)))
