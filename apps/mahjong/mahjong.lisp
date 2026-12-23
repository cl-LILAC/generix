(in-package #:generix.mahjong)

(defun tell (b message)
  (setf (ui-label-text (status b)) message)
  (ui-invalidate b))

(defun dismiss (b)
  (when (dialog b) (ui-detach (dialog b)))
  (setf (gallery b) nil)
  (ui-invalidate b))

(defun clear-marks (b)
  (dismiss b)
  (setf (hover b) nil (selected b) nil (blocked b) nil (highlights b) nil))

(defun panel (b title &rest content)
  (dismiss b)
  (ui-attach b (apply #'ui-col :padding 12 :gap 8
                      (ui-row :padding 0
                        (ui-lbl title :font :ui-bold :shrink-p t :weight 1)
                        (ui-btn "Close" (lambda () (dismiss b)) :tooltip "Escape"))
                      (make-instance 'ui-divider) content)))

(defun words (text)
  (make-instance 'ui-wrapped-label :text text))

(defun rules (b)
  (panel b "Mahjong Solitaire"
         (words "Remove all 72 pairs. Choose two matching tiles with nothing on top and at least one open side, left or right. Even a partial overlap counts.")
         (words "Match identical pictures, any two flowers (F) or any two seasons (S). The corner number alone is not enough.")
         (words "Hint shows a free pair. Right-click a tile to inspect it. Escape clears a selection. Ctrl+Z undoes a pair and Ctrl+Y restores it.")
         (words "Every deal has a solution. If you run out of pairs, undo a move and try a different match. Closing the window keeps your game.")))

(defun finished (b)
  (panel b "Turtle complete"
         (ui-row (make-instance 'tile-picture :index 18 :weight 1 :min-w 0)
                 (make-instance 'tile-picture :index 33 :weight 1 :min-w 0)
                 (make-instance 'tile-picture :index 19 :weight 1 :min-w 0))
         (ui-lbl "All 72 pairs cleared." :align :center :font :ui-bold)
         (ui-lbl "(null tiles)  =>  T" :align :center :font :mono-small)
         (ui-btn "New deal" (lambda () (start-game b t)) :align :center)))

(defun refresh (b &optional (message "Select a tile. Right-click to inspect it."))
  (clear-marks b)
  (let* ((d (current b)) (n (deal-left d)))
    (setf (ui-label-text (tally b)) (format nil "~D tiles  |  ~D pairs left" n (/ n 2)))
    (cond ((zerop n) (tell b "You won! Choose Game for a new deal.") (finished b))
          ((not (find-pair d)) (tell b "No free pairs. Undo a move or restart this deal."))
          (t (tell b message)))))

(defun changed (b)
  (refresh b)
  (when (save-path b)
    (handler-case (save-game (journal b) (save-path b))
      (file-error () (tell b "Cannot save here. Your game is in memory only."))
      (stream-error () (tell b "Could not write your game.")))))

(defun navigate (b direction)
  (if (funcall direction (journal b))
      (changed b)
      (progn (clear-marks b) (tell b "No further move in that direction."))))

(defun start-game (b fresh)
  (let ((d (current b)))
    (setf (journal b) (make-history :current
                        (if fresh (new-deal)
                            (make-deal :faces (deal-faces d) :route (deal-route d))))))
  (changed b))

(defun game-menu (b)
  (panel b "Turtle  /  Lisp in Bloom"
         (words "Both choices replace your saved progress. Close to keep playing.")
         (ui-row (ui-btn "New deal" (lambda () (start-game b t)))
                 (ui-btn "Restart this deal" (lambda () (start-game b nil))))))

(defun hint (b)
  (let ((choice (and (null (blocked b)) (selected b))))
    (clear-marks b)
    (multiple-value-bind (a other) (find-pair (current b) choice)
      (cond (a
             (if choice
                 (setf (selected b) choice
                       (highlights b) (list (if (= a choice) other a)))
                 (setf (highlights b) (list a other)))
             (let ((first (tile-name b a)) (second (tile-name b other)))
               (tell b (if (string= first second)
                           (format nil "Match the two ~A tiles." first)
                           (format nil "Try ~A and ~A." first second)))))
            (choice (tell b "No free match for that tile. Hint again for another pair."))
            (t (refresh b))))))

(defun show-art (b index)
  (let ((i (mod index 42)))
    (destructuring-bind (name description example result) (aref *tiles* i)
      (panel b (format nil "~A   /   ~D of 42" name (1+ i))
             (make-instance 'tile-picture :index i :min-h (max 60 (min 165 (- (ui-h b) 226))))
             (words description)
             (ui-well :gap 0 (ui-lbl example :font :mono-small)
                      (ui-lbl (format nil "=> ~A" result) :font :mono-small))
             (ui-row :padding 0
                     (ui-btn "Previous" (lambda () (show-art b (1- i))))
                     (ui-btn "Next" (lambda () (show-art b (1+ i)))))))
    (setf (gallery b) i)))

(defun neighbours (d i)
  (let ((s (aref *spots* i)))
    (flet ((live (ids) (remove-if-not (lambda (j) (present-p d j)) ids)))
      (values (live (spot-above s)) (live (spot-left s)) (live (spot-right s))))))

(defun explain (b i)
  (multiple-value-bind (above left right) (neighbours (current b) i)
    (clear-marks b)
    (setf (selected b) i
          (blocked b) (append above (when (and left right) (append left right))))
    (tell b (cond ((and above left right) "Clear the tiles above and open one side.")
                  (above "Remove the tiles covering this one first.")
                  ((and left right) "Both sides blocked. Open either side.")
                  (t "Free tile. Choose its match.")))))

(defun inspect-tile (b i)
  (let* ((d (current b)) (f (face b i)) (name (tile-name b i))
         (layer (1+ (spot-z (aref *spots* i)))) (free (available-p d i)))
    (multiple-value-bind (above left right) (neighbours d i)
      (flet ((row (label ids)
               (ui-lbl (format nil "~A   ~A" label
                               (if ids (format nil "~{~A~^, ~}" (mapcar (lambda (j) (tile-name b j)) ids))
                                   "Clear"))
                       :shrink-p t)))
        (panel b (format nil "~A   /   Layer ~D of 5" name layer)
               (ui-row :padding 0 :gap 14
                       (make-instance 'tile-picture :index f)
                       (ui-col :weight 1 :padding 0
                               (ui-lbl (if free "Free" "Blocked") :font :ui-bold
                                       :color-role (if free :ok :err))
                               (row "Above" above) (row "Left" left) (row "Right" right)))
               (words (cond (free "Nothing covers this tile and at least one side is open.")
                            ((and above left right) "Clear the tiles above and open either side.")
                            (above "Even one corner covered by another tile blocks a match.")
                            (t "Both sides are blocked. Clear the tiles on either side.")))
               (ui-row :padding 0
                       (ui-btn (if free "Select" "Show blockers") (lambda () (explain b i)))
                       (ui-btn "Artwork" (lambda () (show-art b f)))
                       (ui-btn "Inspect" (lambda ()
                                           (invoke-command 'open-inspector nil)
                                           (invoke-command 'inspect-anything
                                             (list :tile i :name name :layer layer :face f
                                                   :above above :left left :right right))))
                       (ui-btn "Rule source" (lambda () (invoke-command 'edit-source 'free-tile-p)))))))))

(defun choose (b i)
  (let ((d (current b)) (first (and (not (blocked b)) (selected b))))
    (cond ((or (null i) (eql first i)) (refresh b))
          ((not (available-p d i)) (inspect-tile b i))
          ((and first (record-step (journal b) (remove-pair d first i))) (changed b))
          (t (clear-marks b) (setf (selected b) i)
             (tell b (format nil "~A~A selected. Choose its match."
                             (if first "Different faces. " "") (tile-name b i)))))))

(defmethod ui-handle-pointer ((b tile-table) phase x y button mods)
  (declare (ignore mods))
  (case phase
    (:motion
     (unless (dialog b)
       (let* ((i (pick b (- x (ui-x b)) (- y (ui-y b))))
              (free (and i (available-p (current b) i) i))
              (old (hover b)))
         (unless (eql free old)
           (setf (hover b) free)
           (invalidate-tiles b old free))))
     t)
    (:press
     (let ((i (pick b (- x (ui-x b)) (- y (ui-y b)))))
       (cond ((dialog b) (dismiss b))
             ((and i (= button 273)) (inspect-tile b i))
             ((= button 272) (choose b i))))
     t)
    (:release t)))

(defmethod ui-mouse-doc ((b tile-table))
  (values "Mahjong Solitaire" "Select tile" "" "Inspect tile"))

(defclass mahjong-app (ui-window-app)
  ((table :reader board) (file :initarg :file :initform (game-file) :reader game-path))
  (:default-initargs :title "Mahjong Solitaire")
  (:documentation "Mahjong Solitaire with a resumable Turtle board and the Lisp in Bloom tiles."))

(defmethod initialize-instance :after ((app mahjong-app) &key)
  (let* ((file (game-path app)) (saved (handler-case (resume-game file) (error () :invalid)))
         (b (make-instance 'tile-table :file file
                           :journal (if (history-p saved) saved (make-history :current (first-deal)))
                           :status (ui-lbl "" :weight 1 :shrink-p t)
                           :tally (ui-lbl "" :font :mono-small))))
    (setf (slot-value app 'table) b)
    (ui-attach (ui-app-root app)
               (ui-col :padding 0 :gap 0
                 (ui-toolbar
                   (ui-btn "Game" (lambda () (game-menu b)) :tooltip "New deal or restart")
                   (ui-btn "Undo" (lambda () (navigate b #'step-back)) :tooltip "Ctrl+Z")
                   (ui-btn "Redo" (lambda () (navigate b #'step-forward)) :tooltip "Ctrl+Y")
                   (ui-btn "Hint" (lambda () (hint b)) :tooltip "H - show one matching pair")
                   (ui-btn "Rules" (lambda () (rules b)))
                   (ui-btn "Tiles" (lambda () (show-art b 9)) :tooltip "Browse the 42 faces")
                   (ui-lbl "Turtle / Lisp in Bloom" :align :right :weight 1 :shrink-p t))
                 b (ui-status-bar (status b) (tally b))))
    (refresh b (case saved
                 (:invalid "Unreadable save. Restored the opening layout.")
                 ((nil) "Select a tile. Right-click to inspect it.")
                 (otherwise "Resumed your last deal.")))))

(defmethod generix.windows:app-handle-key ((app mahjong-app) win eng kc ks mods state)
  (let ((b (board app)))
    (cond ((/= state 1) (call-next-method))
          ((= ks #xff1b) (if (dialog b) (dismiss b) (refresh b)) t)
          ((and (logtest 4 mods) (= ks #x7a)) (navigate b #'step-back) t)
          ((and (logtest 4 mods) (= ks #x79)) (navigate b #'step-forward) t)
          ((and (gallery b) (member ks '(#xff51 #xff53)))
           (show-art b (+ (gallery b) (if (= ks #xff51) -1 1))) t)
          ((and (not (dialog b)) (zerop mods) (= ks #x68)) (hint b) t)
          ((= ks #xffbe) (rules b) t)
          (t (call-next-method)))))

(defvar *mahjong-window* nil)

(defmethod generix.windows:app-window-closing :before ((app mahjong-app) w)
  (when (eq w *mahjong-window*) (setf *mahjong-window* nil))
  (release-board-cache (board app)))

(define-application mahjong (:title "Mahjong Solitaire" :default-activity :dev)
  "Match pairs on the five-layer Turtle board."
  (make-instance 'mahjong-app))

(define-command open-mahjong ((object presentation-object)) ()
  "Open Mahjong Solitaire or return to the current deal."
  (declare (ignore object))
  (setf *mahjong-window* (generix.session:open-session-tool 'mahjong :existing *mahjong-window*)))

(defun mahjong-package-version ()
  "Return the version of Mahjong Solitaire."
  "0.1.0")

(defun mahjong-package-self-check ()
  "Verify both atlases and the full 72-pair opening solution."
  (assert (and (= 42 (length *tiles*)) (tile-art) (table-art)
               (zerop (deal-left (replay-route (first-deal))))))
  (list :ok t :app :mahjong :version (mahjong-package-version)))
