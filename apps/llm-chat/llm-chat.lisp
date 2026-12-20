;;;; Generix LLM Studio — Native Motif/CDE + Chroma Lithograph desktop chat studio.
;;;;
;;;; Features:
;;;;   - Header: Sidebar (Ctrl+Shift+B), New Chat (Ctrl+N), endpoint, model,
;;;;     optional preload, Refresh and live VRAM/context telemetry
;;;;   - Split-Pane Workspace:
;;;;       Left:  Searchable saved Conversations (with branch indicator ↳, Fork/Delete)
;;;;              + spliced Attachments chip strip
;;;;       Right: Preset editor and zero-allocation Transcript Viewport with user/assistant cards,
;;;;              collapsible [Thinking ...] drawers, syntax-tinted fenced code blocks
;;;;              with clickable [Eval...] [Workbench] [Copy] pills, per-turn metadata
;;;;              and [Fork] [Speak] [Illustrate] [Inspect] pills, and multi-line Composer
;;;;              with [+ Buffer] [+ Screenshot] [Clip Notes] [Present to Agent] [Send] [Stop]
;;;;   - Async mailbox drained by POLL-LLM-CHAT with strictly 0 B idle allocation.

(in-package #:generix.llm-chat)

;;; ---------------------------------------------------------------------------
;;; 1. Theme-Adaptive Chroma Lithograph + Motif Palette Helpers (0 B at render)
;;; ---------------------------------------------------------------------------

(declaim (inline %llm-color))
(defun %llm-color (theme key)
  "Resolve RGBA32 palette color for LLM Studio on both Light and Dark themes (0 B)."
  (if (theme-well-light-p theme)
      (case key
        (:user-bg       #xF7F1E5FF)
        (:user-border   #xD6C3A0FF)
        (:user-accent   #xC47B0EFF)
        (:asst-bg       #xFCFBF7FF)
        (:asst-border   #xCCC6B6FF)
        (:asst-accent   #x6E42ADFF)
        (:think-bg      #xF2EDF9FF)
        (:think-border  #xCFC2E6FF)
        (:think-fg      #x533085FF)
        (:code-bg       #xEFECE3FF)
        (:code-hdr-bg   #xE2DDD0FF)
        (:code-border   #xBEB7A6FF)
        (:code-fg       #x1A4D38FF)
        (:pill-bg       #xE6E1D5FF)
        (:pill-border   #xB5AE9DFF)
        (:pill-fg       #x1F201DFF)
        (:pill-eval-bg  #xD8EFE2FF)
        (:pill-eval-fg  #x145E37FF)
        (:attach-bg     #xE8EEF8FF)
        (:attach-fg     #x1D4E9EFF)
        (:stream-accent #x1B7D4CFF)
        (otherwise      (theme-well-base theme)))
      (case key
        (:user-bg       #x252B33FF)
        (:user-border   #x3D4652FF)
        (:user-accent   #xF5B942FF)
        (:asst-bg       #x1E222AFF)
        (:asst-border   #x323946FF)
        (:asst-accent   #xA78BFAFF)
        (:think-bg      #x231E30FF)
        (:think-border  #x4A3A6BFF)
        (:think-fg      #xD4BFFFff)
        (:code-bg       #x15181EFF)
        (:code-hdr-bg   #x232833FF)
        (:code-border   #x363E4DFF)
        (:code-fg       #x9BF0B4FF)
        (:pill-bg       #x2B313DFF)
        (:pill-border   #x464F60FF)
        (:pill-fg       #xE8ECF2FF)
        (:pill-eval-bg  #x1A3D2BFF)
        (:pill-eval-fg  #x7AE8A8FF)
        (:attach-bg     #x1C2E45FF)
        (:attach-fg     #x8AC4FFFF)
        (:stream-accent #x52D17AFF)
        (otherwise      (theme-well-base theme)))))

(defun %inspect-llm-object (obj)
  (when (and obj session:*active-session*)
    (when (find-command 'open-inspector)
      (ignore-errors (invoke-command 'open-inspector nil)))
    (when (find-command 'inspect-anything)
      (ignore-errors (invoke-command 'inspect-anything obj)))
    obj))

(defun %copy-text-to-clipboard (text)
  (let ((s session:*active-session*))
    (generix.hal:copy-clipboard-text (and s (session:session-backend s)) text)))

(defun %paint-card-surface (canvas theme x y w h bg border)
  "Paint a Motif bevel or Chroma Lithograph crisp card surface (0 B)."
  (when (and (plusp w) (plusp h))
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect canvas x y w h bg)
          (when (and (> w 1) (> h 1))
            (canvas-stroke-rect canvas x y w h 1 border)))
        (let ((r (theme-chrome-ramp theme)))
          (theme-paint-bevel canvas x y w h bg (bevel-ramp-hi r) (bevel-ramp-lo r)
                             :bevel 1 :hairline-p nil :sheen-p nil)
          (when (and (> w 1) (> h 1))
            (canvas-stroke-rect canvas x y w h 1 border))))))

;;; ---------------------------------------------------------------------------
;;; 2. Text Wrapping Helper (Cold-Path Only — Never Called During UI-RENDER)
;;; ---------------------------------------------------------------------------

(defun %wrap-text-line (line max-w font &optional scale)
  "Split a physical line without losing whitespace. Bound the search for each
row so even a long URL or minified code line takes linear work at fixed width."
  (when (zerop (length line)) (return-from %wrap-text-line (list "")))
  (when (<= (measure-text-at-scale line scale :font font) max-w)
    (return-from %wrap-text-line (list line)))
  (loop with limit = (max 1 max-w)
        with len = (length line)
        for start = 0 then end
        while (< start len)
        for tail = (make-array (- len start) :element-type (array-element-type line)
                               :displaced-to line :displaced-index-offset start)
        for fit = (flet ((fits (n) (<= (measure-text-at-scale tail scale :font font :end n) limit)))
                    (let ((lo 1) (hi (min 64 (length tail))))
                      (loop while (and (< hi (length tail)) (fits hi))
                            do (setf lo hi hi (min (length tail) (* hi 2))))
                      (loop while (< lo hi)
                            for mid = (ceiling (+ lo hi) 2)
                            do (if (fits mid) (setf lo mid) (setf hi (1- mid))))
                      lo))
        for hard = (+ start fit)
        for space = (when (< hard len)
                      (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab)))
                                   line :from-end t :start start :end hard))
        for end = (if (and space (> space start)) (1+ space) hard)
        collect (subseq line start end)))

(defun %wrap-block-lines (text max-w font &optional scale)
  (if (or (null text) (zerop (length text)))
      #()
      (coerce (loop for raw in (uiop:split-string text :separator '(#\Newline))
                    append (%wrap-text-line (string-right-trim '(#\Return) raw) max-w font scale))
              'simple-vector)))

(defun %split-markdown-segments (text)
  "Split TEXT into an ordered list of (:text STRING) and (:code LANG CODE) segments."
  (let ((s (or text ""))
        (segs nil)
        (in-fence nil)
        (lang "")
        (buf (make-string-output-stream)))
    (flet ((flush-text ()
             (let ((tstr (string-trim '(#\Newline #\Return) (get-output-stream-string buf))))
               (when (plusp (length tstr))
                 (push (list :text tstr) segs)))))
      (dolist (raw (uiop:split-string s :separator '(#\Newline)))
        (let* ((line (string-right-trim '(#\Return) raw))
               (trimmed (string-left-trim '(#\Space #\Tab) line)))
          (cond
            ((and (not in-fence) (>= (length trimmed) 3) (string= "```" trimmed :end2 3))
             (flush-text)
             (setf in-fence t
                   lang (string-trim '(#\Space #\Tab) (subseq trimmed 3))
                   buf (make-string-output-stream)))
            ((and in-fence (>= (length trimmed) 3) (string= "```" trimmed :end2 3))
             (let ((code (string-right-trim '(#\Newline) (get-output-stream-string buf))))
               (push (list :code lang code) segs))
             (setf in-fence nil lang "" buf (make-string-output-stream)))
            (t
             (write-string line buf)
             (write-char #\Newline buf)))))
      (if in-fence
          (let ((code (string-right-trim '(#\Newline) (get-output-stream-string buf))))
            (push (list :code lang code) segs))
          (flush-text)))
    (nreverse segs)))

;;; ---------------------------------------------------------------------------
;;; 3. Zero-Allocation Conversations Sidebar List (LLM-CONVERSATION-LIST)
;;; ---------------------------------------------------------------------------

(defstruct (llm-conv-row (:conc-name crow-))
  conversation
  (title-str "" :type string)
  (meta-str "" :type string)
  (title-lines #() :type simple-vector)
  (meta-lines #() :type simple-vector)
  (y 0 :type fixnum)
  (height 0 :type fixnum))

(defclass llm-conversation-list (ui-node)
  ((rows :initform #() :accessor clist-rows)
   (scale :initform nil :accessor clist-scale)
   (title-h :initform 19 :accessor clist-title-h)
   (meta-h :initform 16 :accessor clist-meta-h)
   (selected-id :initform nil :accessor clist-selected-id)
   (hovered-index :initform -1 :accessor clist-hovered-index)
   (on-select :initarg :on-select :initform nil :accessor clist-on-select))
  (:default-initargs :focusable-p t :min-w 180 :min-h 100)
  (:documentation "Zero-allocation saved conversations list with branch markers."))

(defun llm-conversation-list-rebuild (widget conversations &key selected-id filter)
  (let* ((q (string-downcase (string-trim '(#\Space #\Tab) (or filter ""))))
         (filtered (if (zerop (length q))
                       conversations
                       (remove-if-not
                        (lambda (c)
                          (or (search q (string-downcase (conversation-title c)))
                              (and (conversation-model c)
                                   (search q (string-downcase (conversation-model c))))))
                        conversations)))
         (n (length filtered))
         (vec (make-array n)))
    (loop for c in filtered for i from 0 do
      (let* ((branch-p (not (null (conversation-parent-id c))))
             (title (if branch-p
                        (format nil "↳ ~A" (conversation-title c))
                        (conversation-title c)))
             (mcount (length (conversation-messages c)))
             (model (or (conversation-model c) "auto"))
             (meta (format nil "~D msg~P · ~A" mcount mcount model)))
        (setf (svref vec i)
              (make-llm-conv-row :conversation c :title-str title :meta-str meta))))
    (setf (clist-rows widget) vec
          (clist-selected-id widget) selected-id)
    (ui-invalidate widget :layout t)))

(defmethod ui-measure ((w llm-conversation-list) width height)
  (declare (ignore height))
  (let ((y 0) (inner (- width 16)) (scale (clist-scale w)))
    (setf (clist-title-h w) (max 19 (+ 3 (nth-value 1 (font-metrics :font :ui))))
          (clist-meta-h w) (max 16 (+ 3 (nth-value 1 (font-metrics :font :mono-small)))))
    (loop for row across (clist-rows w)
          for selected = (equal (clist-selected-id w) (conversation-id (crow-conversation row)))
          for font = (if selected :ui-bold :ui)
          do (setf (crow-y row) y
                   (crow-title-lines row) (%wrap-block-lines (crow-title-str row) inner font scale)
                   (crow-meta-lines row) (%wrap-block-lines (crow-meta-str row) inner :mono-small scale)
                   (crow-height row) (+ 11 (* (length (crow-title-lines row)) (clist-title-h w))
                                           (* (length (crow-meta-lines row)) (clist-meta-h w))))
             (incf y (crow-height row)))
    (values width y)))

(defmethod ui-render ((w llm-conversation-list) c theme root)
  ;; Strictly 0 B: reads only pre-cached simple-vector rows.
  (let* ((x (ui-draw-x w root))
         (y (ui-draw-y w root))
         (ww (ui-w w))
         (wh (ui-h w))
         (rows (clist-rows w))
         (n (length rows))
         (sel-id (clist-selected-id w))
         (hov (clist-hovered-index w))
         (well-bg (theme-well-base theme))
         (cur-bg (theme-cur-line-bg theme))
         (dim-bg (theme-well-dim-bg theme))
         (fg (theme-well-fg theme))
         (muted (theme-muted-fg theme))
         (hair (theme-hairline theme))
         (accent (%llm-color theme :asst-accent)))
    (canvas-fill-rect c x y ww wh well-bg)
    (when (zerop n)
      (canvas-draw-text c "No conversations yet." (+ x 10) (+ y 14) muted :font :ui-small)
      (return-from ui-render nil))
    (dotimes (i n)
      (let* ((row (svref rows i))
             (ry (+ y (crow-y row)))
             (rh (crow-height row))
             (sel-p (and sel-id (equal sel-id (conversation-id (crow-conversation row))))))
        (when (and (< ry (+ y wh)) (> (+ ry rh) y))
          (cond
            (sel-p
             (canvas-fill-rect c x ry ww rh cur-bg)
             (canvas-fill-rect c x ry 3 rh accent))
            ((= i hov)
             (canvas-fill-rect c x ry ww rh dim-bg)))
          (let ((ly (+ ry 6)))
            (loop for text across (crow-title-lines row)
                  do (canvas-draw-text c text (+ x 8) ly fg :font (if sel-p :ui-bold :ui))
                     (incf ly (clist-title-h w)))
            (loop for text across (crow-meta-lines row)
                  do (canvas-draw-text c text (+ x 8) ly muted :font :mono-small)
                     (incf ly (clist-meta-h w))))
          (canvas-fill-rect c (+ x 6) (+ ry rh -1) (max 0 (- ww 12)) 1 hair))))))

(defmethod ui-pointer-action ((w llm-conversation-list) (button (eql 272)))
  (values :select "Open conversation"))
(defmethod ui-pointer-action ((w llm-conversation-list) (button (eql 273)))
  (values :inspect "Inspect LLM-CONVERSATION presentation"))

(defmethod ui-handle-pointer ((w llm-conversation-list) phase x y button mods)
  (declare (ignore x mods))
  (let* ((rows (clist-rows w))
         (ry (- y (ui-y w)))
         (idx (loop for row across rows for i from 0
                    when (and (<= (crow-y row) ry) (< ry (+ (crow-y row) (crow-height row))))
                      return i)))
    (case phase
      (:motion
       (let ((next (or idx -1)))
         (unless (= next (clist-hovered-index w))
           (setf (clist-hovered-index w) next)
           (ui-invalidate w)))
       t)
      (:press
       (when idx
         (let ((conv (crow-conversation (svref rows idx))))
           (cond
             ((= button 272)
              (when (clist-on-select w) (funcall (clist-on-select w) conv))
              t)
             ((= button 273)
              (%inspect-llm-object conv)
              t))))))))

;;; ---------------------------------------------------------------------------
;;; 4. Zero-Allocation Transcript Viewport (LLM-TRANSCRIPT-VIEW)
;;; ---------------------------------------------------------------------------

(defstruct (llm-hit-zone (:conc-name hzone-))
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (kind :none :type keyword)
  (msg-index 0 :type fixnum)
  payload)

(defstruct (llm-pill (:conc-name pill-))
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 18 :type fixnum)
  (label "" :type string)
  (kind :normal :type keyword))

(defstruct (llm-card-seg (:conc-name cseg-))
  (kind :text :type keyword)
  (y-off 0 :type fixnum)
  (height 0 :type fixnum)
  (lang-str "" :type string)
  (lines #() :type simple-vector)
  (pills #() :type simple-vector)
  code-block)

(defstruct (llm-msg-card (:conc-name mcard-))
  message
  (msg-index 0 :type fixnum)
  (role :user :type keyword)
  (role-str "USER" :type string)
  (meta-lines #() :type simple-vector)
  (attach-lines #() :type simple-vector)
  (has-thinking-p nil)
  (thinking-expanded-p nil)
  (think-hdr-str "" :type string)
  (think-y-off 0 :type fixnum)
  (think-h 0 :type fixnum)
  (think-lines #() :type simple-vector)
  (segments #() :type simple-vector)
  (action-pills #() :type simple-vector)
  (y-offset 0 :type fixnum)
  (height 40 :type fixnum))

(defclass llm-transcript-view (ui-node)
  ((messages :initform nil :accessor tv-messages)
   (cards :initform #() :accessor tv-cards)
   (hit-zones :initform #() :accessor tv-hit-zones)
   (expanded-think-ids :initform (make-hash-table :test 'equal) :accessor tv-expanded-think-ids)
   (streaming-p :initform nil :accessor tv-streaming-p)
   (cached-width :initform -1 :accessor tv-cached-width)
   (cached-gen :initform nil :accessor tv-cached-gen)
   (scale :initform nil :accessor tv-scale)
   (font-size :initform nil :accessor tv-font-size)
   (line-h :initform 18 :accessor tv-line-h)
   (mono-h :initform 16 :accessor tv-mono-h)
   (total-h :initform 120 :accessor tv-total-h)
   (on-action :initarg :on-action :initform nil :accessor tv-on-action))
  (:default-initargs :focusable-p t :min-w 0 :min-h 140)
  (:documentation "Zero-allocation transcript viewport with message cards, collapsible <think>,
code blocks and per-turn actions. Eval requests confirmation to run trusted Lisp in the desktop process."))

(defun %pill-width (label)
  (+ 12 (measure-text label :font :mono-small)))

(defun llm-transcript-rebuild (widget &key (width (if (plusp (ui-w widget)) (ui-w widget) 360)))
  "Pre-compute wrapped lines, card heights, and clickable pill rectangles so UI-RENDER allocates 0 B."
  (let* ((w (max 1 width))
         (scale (tv-scale widget))
         (gen (theme-generation))
         (lh (multiple-value-bind (_cw ch _asc) (font-metrics :font :ui)
               (declare (ignore _cw _asc))
               (max 17 (+ ch 4))))
         (mh (multiple-value-bind (_cw ch _asc) (font-metrics :font :mono-small)
               (declare (ignore _cw _asc))
               (max 15 (+ ch 3))))
         (msgs (tv-messages widget))
         (n (length msgs))
         (cards (make-array n))
         (zones nil)
         (card-x 10)
         (card-w (max 1 (- w 20)))
         (inner-w (max 1 (- card-w 28)))
         (cur-y 10))
    (loop for m in msgs for idx from 0 do
      (let* ((role (message-role m))
             (role-str (ecase role (:user "YOU") (:assistant "ASSISTANT") (:system "SYSTEM")))
             (meta-parts
               (remove nil
                       (list (message-model m)
                             (when (message-tok-per-sec m)
                               (format nil "~,1F tok/s" (message-tok-per-sec m)))
                             (when (message-completion-tokens m)
                               (format nil "~D tok" (message-completion-tokens m)))
                             (llm-format-clock (message-timestamp-ut m)))))
             (meta-str (format nil "~{~A~^ · ~}" meta-parts))
             (atts (message-attachments m))
             (attach-str (when atts
                           (format nil "Attached: ~{~A~^  ·  ~}"
                                   (mapcar (lambda (a)
                                             (format nil "[~A: ~A]"
                                                     (string-upcase (symbol-name (first a)))
                                                     (second a)))
                                           atts))))
             (meta-lines (%wrap-block-lines meta-str (- card-w 116) :mono-small scale))
             (attach-lines (%wrap-block-lines attach-str (- card-w 34) :mono-small scale))
             (cy (+ 26 (* mh (max 0 (1- (length meta-lines))))
                    (if atts (+ 5 (* mh (length attach-lines))) 0)))
             ;; Optional collapsible Thinking block
             (think-txt (or (message-thinking m) ""))
             (has-think (plusp (length think-txt)))
             (think-exp (and has-think (not (null (gethash (message-id m) (tv-expanded-think-ids widget))))))
             (think-hdr (if has-think
                            (format nil "~A Thinking (~D chars)"
                                    (if think-exp "▼" "▶") (length think-txt))
                            ""))
             (think-lines (if think-exp (%wrap-block-lines think-txt (- inner-w 16) :ui-small scale) #()))
             (think-y cy)
             (think-h (if has-think
                          (+ 22 (if think-exp (+ 8 (* (length think-lines) mh)) 0))
                          0)))
        (when has-think
          (push (make-llm-hit-zone
                 :x (+ card-x 12) :y (+ cur-y think-y) :w inner-w :h 22
                 :kind :toggle-think :msg-index idx :payload (message-id m))
                zones)
          (incf cy (+ think-h 8)))
        ;; Body segments: markdown text paragraphs & fenced code blocks
        (let* ((raw-segs (%split-markdown-segments (message-content m)))
               (seg-list nil)
               (code-idx 0))
          (dolist (seg raw-segs)
            (ecase (first seg)
              (:text
               (let* ((lines (%wrap-block-lines (second seg) inner-w :ui scale))
                      (sh (max lh (* (length lines) lh))))
                 (push (make-llm-card-seg :kind :text :y-off cy :height sh :lines lines) seg-list)
                 (incf cy (+ sh 6))))
              (:code
               (let* ((lang (or (second seg) ""))
                      (code (or (third seg) ""))
                      (lang-lbl (if (plusp (length lang)) (string-upcase lang) "CODE"))
                      (cb (make-llm-code-block :lang lang :code code :message-id (message-id m)))
                      (clines (%wrap-block-lines code (- inner-w 16) :mono-small scale))
                      (hdr-h 24)
                      (body-h (+ 10 (* (max 1 (length clines)) mh)))
                      (seg-h (+ hdr-h body-h))
                      (px-right (+ card-x 12 inner-w -6))
                      (pill-specs (list (list "Copy" :code-copy :normal)
                                        (list "Workbench" :code-workbench :normal)
                                        (list "Eval..." :code-eval :eval)))
                      (pills nil))
                 (incf code-idx)
                 (dolist (ps pill-specs)
                   (destructuring-bind (lbl kind style) ps
                     (let* ((pw (%pill-width lbl))
                            (px (- px-right pw))
                            (py (+ cy 3)))
                       (setf px-right (- px 6))
                       (push (make-llm-pill :x (- px card-x) :y py :w pw :h 18 :label lbl :kind style) pills)
                       (push (make-llm-hit-zone
                              :x px :y (+ cur-y py) :w pw :h 18
                              :kind kind :msg-index idx :payload cb)
                             zones))))
                 (push (make-llm-card-seg
                        :kind :code :y-off cy :height seg-h :lang-str lang-lbl
                        :lines clines :pills (coerce pills 'simple-vector) :code-block cb)
                       seg-list)
                 (incf cy (+ seg-h 8))))))
          ;; If streaming empty assistant reply, show placeholder height
          (when (and (null seg-list) (not has-think))
            (incf cy lh))
          ;; Reserve a line for the live indicator below the last wrapped row.
          (when (and (tv-streaming-p widget) (= idx (1- n)) (eq role :assistant))
            (incf cy mh))
          ;; Per-turn action bar (Fork, Speak, Illustrate, Inspect)
          (let ((action-pills nil)
                (ax (+ card-x 12))
                (ay (+ cy 2)))
            (dolist (spec (list (list "Fork" :turn-fork)
                                (list "Speak" :turn-speak)
                                (list "Illustrate" :turn-illustrate)
                                (list "Inspect" :turn-inspect)))
              (destructuring-bind (lbl kind) spec
                (let ((pw (%pill-width lbl)))
                  (push (make-llm-pill :x (- ax card-x) :y ay :w pw :h 18 :label lbl :kind :normal)
                        action-pills)
                  (push (make-llm-hit-zone :x ax :y (+ cur-y ay) :w pw :h 18
                                           :kind kind :msg-index idx :payload m)
                        zones)
                  (incf ax (+ pw 6)))))
            (incf cy 26)
            (let ((card-h (+ cy 6)))
              (setf (svref cards idx)
                    (make-llm-msg-card
                     :message m :msg-index idx :role role :role-str role-str
                     :meta-lines meta-lines :attach-lines attach-lines
                     :has-thinking-p has-think :thinking-expanded-p think-exp
                     :think-hdr-str think-hdr :think-y-off think-y :think-h think-h
                     :think-lines think-lines
                     :segments (coerce (nreverse seg-list) 'simple-vector)
                     :action-pills (coerce (nreverse action-pills) 'simple-vector)
                     :y-offset cur-y :height card-h))
              (incf cur-y (+ card-h 10)))))))
    (setf (tv-cards widget) cards
          (tv-hit-zones widget) (coerce (nreverse zones) 'simple-vector)
          (tv-cached-width widget) w
          (tv-cached-gen widget) gen
          (tv-font-size widget) *ui-font-size*
          (tv-line-h widget) lh
          (tv-mono-h widget) mh
          (tv-total-h widget) (max 140 (+ cur-y 16)))
    (ui-invalidate widget :layout t)))

(defun llm-transcript-set-messages (widget messages &key streaming-p)
  (setf (tv-messages widget) messages
        (tv-streaming-p widget) (not (null streaming-p)))
  (llm-transcript-rebuild widget))

(defmethod ui-measure ((w llm-transcript-view) width height)
  (declare (ignore height))
  (let ((avail (max 1 width)))
    (when (or (/= avail (tv-cached-width w))
              (not (eql *ui-font-size* (tv-font-size w)))
              (not (eql (theme-generation) (tv-cached-gen w))))
      (llm-transcript-rebuild w :width avail))
    (values (max (ui-min-w w) avail)
            (max (ui-min-h w) (tv-total-h w)))))

(defmethod ui-render ((w llm-transcript-view) c theme root)
  ;; Strictly 0 B steady-state rendering: iterates pre-computed simple-vectors only.
  (let* ((x (ui-draw-x w root))
         (y (ui-draw-y w root))
         (ww (ui-w w))
         (wh (ui-h w))
         (well-bg (theme-well-base theme))
         (fg (theme-well-fg theme))
         (muted (theme-muted-fg theme))
         (cards (tv-cards w))
         (n (length cards))
         (lh (tv-line-h w))
         (mh (tv-mono-h w))
         (card-x (+ x 10))
         (card-w (max 1 (- ww 20)))
         (streaming-p (tv-streaming-p w)))
    (canvas-fill-rect c x y ww wh well-bg)
    (when (zerop n)
      (canvas-draw-text c "Start a conversation below — or attach a Workbench buffer / screenshot."
                        (+ x 18) (+ y 22) muted :font :ui)
      (return-from ui-render nil))
    (dotimes (i n)
      (let* ((card (svref cards i))
             (cy (+ y (mcard-y-offset card)))
             (ch (mcard-height card)))
        (when (and (< cy (+ y wh)) (> (+ cy ch) y))
          (let* ((user-p (eq (mcard-role card) :user))
                 (cbg (%llm-color theme (if user-p :user-bg :asst-bg)))
                 (cbdr (%llm-color theme (if user-p :user-border :asst-border)))
                 (cacc (%llm-color theme (if user-p :user-accent :asst-accent)))
                 (is-live-tail (and streaming-p (= i (1- n)) (not user-p))))
            (%paint-card-surface c theme card-x cy card-w ch cbg cbdr)
            (canvas-fill-rect c card-x cy 4 ch (if is-live-tail (%llm-color theme :stream-accent) cacc))
            ;; Card header: role label + metadata
            (canvas-draw-text c (mcard-role-str card) (+ card-x 12) (+ cy 6) cacc :font :mono-bold)
            (let ((meta (mcard-meta-lines card))
                  (attachments (mcard-attach-lines card)))
              (dotimes (j (length meta))
                (canvas-draw-text c (svref meta j) (+ card-x 102) (+ cy 7 (* j mh))
                                  muted :font :mono-small))
              (when (plusp (length attachments))
                (let ((ay (+ cy 24 (* mh (max 0 (1- (length meta)))))))
                  (canvas-fill-rect c (+ card-x 12) ay (max 1 (- card-w 24))
                                    (+ 3 (* mh (length attachments))) (%llm-color theme :attach-bg))
                  (dotimes (j (length attachments))
                    (canvas-draw-text c (svref attachments j) (+ card-x 16) (+ ay 2 (* j mh))
                                      (%llm-color theme :attach-fg) :font :mono-small)))))
            ;; Optional collapsible Thinking block
            (when (mcard-has-thinking-p card)
              (let* ((ty (+ cy (mcard-think-y-off card)))
                     (th (mcard-think-h card))
                     (tw (max 20 (- card-w 24)))
                     (tbg (%llm-color theme :think-bg))
                     (tbdr (%llm-color theme :think-border))
                     (tfg (%llm-color theme :think-fg)))
                (canvas-fill-rect c (+ card-x 12) ty tw th tbg)
                (canvas-stroke-rect c (+ card-x 12) ty tw th 1 tbdr)
                (canvas-draw-text c (mcard-think-hdr-str card) (+ card-x 18) (+ ty 4) tfg :font :mono-small)
                (when (mcard-thinking-expanded-p card)
                  (let ((tlines (mcard-think-lines card)))
                    (dotimes (ti (length tlines))
                      (let ((ly (+ ty 24 (* ti mh))))
                        (when (and (< ly (+ y wh)) (> (+ ly mh) y))
                          (with-widget-clip (c (+ card-x 18) ly (max 0 (- tw 12)) (+ mh 2))
                            (canvas-draw-text c (svref tlines ti) (+ card-x 18) ly muted :font :ui-small)))))))))
            ;; Body segments: text paragraphs & fenced code blocks
            (let ((segs (mcard-segments card)))
              (dotimes (si (length segs))
                (let* ((seg (svref segs si))
                       (sy (+ cy (cseg-y-off seg))))
                  (if (eq (cseg-kind seg) :text)
                      (let ((lines (cseg-lines seg)))
                        (dotimes (li (length lines))
                          (let ((ly (+ sy (* li lh))))
                            (when (and (< ly (+ y wh)) (> (+ ly lh) y))
                              (with-widget-clip (c (+ card-x 12) ly (max 0 (- card-w 24)) (+ lh 2))
                                (canvas-draw-text c (svref lines li) (+ card-x 12) ly fg :font :ui))))))
                      ;; Fenced code block well with header & clickable pills
                      (let* ((sh (cseg-height seg))
                             (bw (max 20 (- card-w 24)))
                             (bx (+ card-x 12))
                             (code-bg (%llm-color theme :code-bg))
                             (hdr-bg (%llm-color theme :code-hdr-bg))
                             (bdr (%llm-color theme :code-border))
                             (code-fg (%llm-color theme :code-fg))
                             (pills (cseg-pills seg))
                             (clines (cseg-lines seg)))
                        (canvas-fill-rect c bx sy bw sh code-bg)
                        (canvas-fill-rect c bx sy bw 24 hdr-bg)
                        (canvas-stroke-rect c bx sy bw sh 1 bdr)
                        (canvas-draw-text c (cseg-lang-str seg) (+ bx 8) (+ sy 6) cacc :font :mono-bold)
                        ;; Inline action pills (Eval / Workbench / Copy)
                        (dotimes (pidx (length pills))
                          (let* ((p (svref pills pidx))
                                 (px (+ card-x (pill-x p)))
                                 (py (+ cy (pill-y p)))
                                 (eval-p (eq (pill-kind p) :eval))
                                 (pbg (%llm-color theme (if eval-p :pill-eval-bg :pill-bg)))
                                 (pfg (%llm-color theme (if eval-p :pill-eval-fg :pill-fg))))
                            (canvas-fill-rect c px py (pill-w p) (pill-h p) pbg)
                            (canvas-stroke-rect c px py (pill-w p) (pill-h p) 1 (%llm-color theme :pill-border))
                            (canvas-draw-text c (pill-label p) (+ px 6) (+ py 3) pfg :font :mono-small)))
                        ;; Code lines
                        (dotimes (li (length clines))
                          (let ((ly (+ sy 28 (* li mh))))
                            (when (and (< ly (+ y wh)) (> (+ ly mh) y))
                              (with-widget-clip (c (+ bx 8) ly (max 0 (- bw 16)) (+ mh 2))
                                (canvas-draw-text c (svref clines li) (+ bx 8) ly code-fg :font :mono-small))))))))))
            ;; Live streaming indicator inside active tail card
            (when is-live-tail
              (canvas-draw-text c "▌ streaming..." (+ card-x 12) (+ cy (- ch 44))
                                (%llm-color theme :stream-accent) :font :mono-small))
            ;; Per-turn action pills (Fork, Speak, Illustrate, Inspect)
            (let ((apills (mcard-action-pills card))
                  (pbg (%llm-color theme :pill-bg))
                  (pbdr (%llm-color theme :pill-border))
                  (pfg (%llm-color theme :pill-fg)))
              (dotimes (ai (length apills))
                (let* ((p (svref apills ai))
                       (px (+ card-x (pill-x p)))
                       (py (+ cy (pill-y p))))
                  (canvas-fill-rect c px py (pill-w p) (pill-h p) pbg)
                  (canvas-stroke-rect c px py (pill-w p) (pill-h p) 1 pbdr)
                  (canvas-draw-text c (pill-label p) (+ px 6) (+ py 3) pfg :font :mono-small))))))))))

(defmethod ui-pointer-action ((w llm-transcript-view) (button (eql 272)))
  (values :select "Eval asks before running trusted Lisp in the desktop process"))
(defmethod ui-pointer-action ((w llm-transcript-view) (button (eql 273)))
  (values :inspect "Inspect LLM-MESSAGE presentation"))

(defmethod ui-handle-pointer ((w llm-transcript-view) phase x y button mods)
  (declare (ignore mods))
  (when (eq phase :press)
    (let ((rx (- x (ui-x w)))
          (ry (- y (ui-y w))))
      (cond
        ((= button 272)
         (let ((zones (tv-hit-zones w)))
           (dotimes (i (length zones))
             (let ((z (svref zones i)))
               (when (and (<= (hzone-x z) rx) (< rx (+ (hzone-x z) (hzone-w z)))
                          (<= (hzone-y z) ry) (< ry (+ (hzone-y z) (hzone-h z))))
                 (if (eq (hzone-kind z) :toggle-think)
                     (let* ((id (hzone-payload z))
                            (ht (tv-expanded-think-ids w)))
                       (setf (gethash id ht) (not (gethash id ht)))
                       (llm-transcript-rebuild w)
                       (ui-play-sound :click))
                     (when (tv-on-action w)
                       (funcall (tv-on-action w) (hzone-kind z) (hzone-msg-index z) (hzone-payload z))))
                 (return-from ui-handle-pointer t)))))
         t)
        ((= button 273)
         (let ((cards (tv-cards w)))
           (dotimes (i (length cards))
             (let ((card (svref cards i)))
               (when (and (<= (mcard-y-offset card) ry)
                          (< ry (+ (mcard-y-offset card) (mcard-height card))))
                 (%inspect-llm-object (mcard-message card))
                 (return-from ui-handle-pointer t))))))))))

;;; ---------------------------------------------------------------------------
;;; 5. LLM Studio Desktop Application (LLM-CHAT-APP)
;;; ---------------------------------------------------------------------------

(defvar *active-llm-apps* nil)
(defvar *llm-chat-window* nil)
(defvar *initial-llm-backend* nil)
(defvar *initial-llm-endpoints* nil)

(defclass llm-chat-app (ui-window-app)
  ((endpoints :initarg :endpoints :initform nil :accessor llm-app-endpoints)
   (endpoint :initarg :endpoint :initform nil :accessor llm-app-endpoint)
   (backend :initarg :backend :initform nil :accessor llm-app-backend)
   (models :initform nil :accessor llm-app-models)
   (model :initform nil :accessor llm-app-model)
   (loading-model :initform nil :accessor %llm-loading-model)
   (preset-name :initform "Default Assistant" :accessor llm-app-preset-name)
   (telemetry :initform '(:probing-p t :status-text "Probing...") :accessor llm-app-telemetry)
   (conversations :initform nil :accessor llm-app-conversations)
   (conversation :initform nil :accessor llm-app-conversation)
   (pending-attachments :initform nil :accessor llm-app-pending-attachments)
   (streaming-p :initform nil :accessor llm-app-streaming-p)
   (last-eval-result :initform "" :accessor llm-app-last-eval-result)
   (cancel-cell :initform nil :accessor %llm-cancel-cell)
   (stream-seq :initform 0 :accessor %llm-stream-seq)
   (probe-seq :initform 0 :accessor %llm-probe-seq)
   (active-conversation :initform nil :accessor %llm-active-conversation)
   (active-assistant-msg :initform nil :accessor %llm-active-msg)
   (inbox :initform (async:make-async-channel) :reader llm-app-inbox)
   (closed-p :initform nil :accessor %llm-closed-p)
   ;; Widget refs
   (endpoint-btn :accessor %llm-endpoint-btn)
   (model-btn :accessor %llm-model-btn)
   (load-btn :accessor %llm-load-btn)
   (preset-btn :accessor %llm-preset-btn)
   (prompt-panel :accessor %llm-prompt-panel)
   (prompt-input :accessor %llm-prompt-input)
   (telemetry-led :accessor %llm-telemetry-led)
   (telemetry-lbl :accessor %llm-telemetry-lbl)
   (search-input :accessor %llm-search-input)
   (conv-list :accessor %llm-conv-list)
   (conv-scroll :accessor %llm-conv-scroll)
   (attach-lbl :accessor %llm-attach-lbl)
   (chat-title-lbl :accessor %llm-chat-title-lbl)
   (chat-sub-lbl :accessor %llm-chat-sub-lbl)
   (transcript :accessor %llm-transcript)
   (transcript-scroll :accessor %llm-transcript-scroll)
   (confirmation :initform (make-instance 'ui-confirm-banner :id :llm-confirm)
                 :reader %llm-confirmation)
   (eval-lbl :accessor %llm-eval-lbl)
   (status-lbl :accessor %llm-status-lbl)
   (composer :accessor %llm-composer)
   (split :accessor %llm-split)
   (send-btn :accessor %llm-send-btn)
   (stop-btn :accessor %llm-stop-btn))
  (:documentation "Native Generix LLM Studio desktop application."))

(defmethod win:app-title ((app llm-chat-app))
  (declare (ignore app))
  "LLM Studio")

(defclass llm-composer (generix.side2-ui:chat-composer-input)
  ((scale :initform +canvas-scale-fp-one+ :accessor composer-scale)))

(defun %scaled-input-lines (input width)
  ;; The shared composer uses (start end slice) rows for both painting and
  ;; cursor movement. Preserve absolute character positions, including newlines.
  (let ((pos 0) (rows nil))
    (dolist (line (uiop:split-string (ui-value input) :separator '(#\Newline)))
      (dolist (part (%wrap-text-line line width :ui (composer-scale input)))
        (push (list pos (incf pos (length part)) part) rows))
      (incf pos))
    (nreverse rows)))

(defmethod (setf ui-value) :after (value (input llm-composer))
  (declare (ignore value))
  ;; A scaled soft wrap can change height even if the 1x row count did not.
  (when (> (composer-scale input) +canvas-scale-fp-one+)
    (ui-invalidate input :layout t)))

(defmethod ui-measure ((input llm-composer) width height)
  ;; HSTACK offers every child the entire row. Reserve Send and Stop before
  ;; counting soft wraps. The preset editor occupies its whole row.
  (let* ((parent (ui-parent input))
         (buttons (when (typep parent 'ui-hstack) (rest (ui-children parent))))
         (avail (max 65 (- width (loop for button in buttons
                                       sum (+ 5 (ui-measure button width height)))))))
    (when (> (composer-scale input) +canvas-scale-fp-one+)
      ;; Prime the shared input's cache keys and metrics, then substitute rows
      ;; measured at the actual backing scale before it counts visible rows.
      (generix.side2-ui::%composer-ensure-wrap input avail)
      (setf (generix.side2-ui::composer-lines-cache input)
            (%scaled-input-lines input (generix.side2-ui::composer-cache-w input))))
    (call-next-method input avail height)))

(defmethod win:app-render :before ((app llm-chat-app) pane)
  ;; Measure with the same scaled glyph advances that the canvas will paint.
  (let ((tv (%llm-transcript app))
        (scale (canvas-scale-fp (win:pane-ctx-canvas pane))))
    (unless (eql scale (tv-scale tv))
      (setf (tv-scale tv) scale (tv-cached-width tv) -1
            (clist-scale (%llm-conv-list app)) scale)
      (dolist (input (list (%llm-composer app) (%llm-prompt-input app)))
        (setf (composer-scale input) scale
              (generix.side2-ui::composer-cache-w input) -1))
      (ui-invalidate tv :layout t))))

(defun llm-app-toggle-sidebar (app)
  "Hide or restore the saved conversations pane, preserving its sash and filter."
  (let ((split (%llm-split app))
        (root (ui-app-root app)))
    (setf (split-collapsed-p split) (not (split-collapsed-p split)))
    (ui-repair-root root)
    (unless (ui-focused-node root)
      (ui-focus root (%llm-composer app)))
    (not (split-collapsed-p split))))

(defun %llm-set-status (app text)
  (setf (ui-label-text (%llm-status-lbl app)) text))

(defun %llm-sync-backend-p (backend)
  (and (typep backend 'mock-llm-backend) (mock-sync-p backend)))

(defun %llm-update-attachments-label (app)
  (let ((atts (llm-app-pending-attachments app)))
    (setf (ui-label-text (%llm-attach-lbl app))
          (if (null atts)
              "None — use + Buffer or + Screenshot below"
              (format nil "~{~A~^ · ~}"
                      (mapcar (lambda (a)
                                (format nil "[~A: ~A]"
                                        (string-upcase (symbol-name (first a)))
                                        (second a)))
                              atts))))))

(defun %llm-model-loaded-p (app)
  (member (llm-app-model app) (getf (llm-app-telemetry app) :loaded-models) :test #'equal))

(defun %llm-update-model-controls (app)
  (let* ((tel (llm-app-telemetry app))
         (loading (%llm-loading-model app))
         (active (and (not loading) (not (llm-app-streaming-p app))))
         (can-load (and (getf tel :online-p) (member (getf tel :load-mode) '(:ollama :router)))))
    (setf (ui-button-hint (%llm-model-btn app))
          (format nil "~A · Click to cycle models, right-click to go back" (or (llm-app-model app) "auto"))
          (ui-enabled-p (%llm-model-btn app)) (and active (consp (rest (llm-app-models app))))
          (ui-visible-p (%llm-load-btn app)) (not (null can-load))
          (ui-enabled-p (%llm-load-btn app))
          (and active can-load (consp (llm-app-models app)) (not (%llm-model-loaded-p app))
               (not (member (llm-app-model app) (getf tel :loading-models) :test #'equal)))
          (ui-enabled-p (%llm-endpoint-btn app)) (not (llm-app-streaming-p app))
          (ui-enabled-p (%llm-send-btn app)) (not (or loading (getf tel :probing-p))))))

(defun %llm-model-description (app)
  (let ((tel (llm-app-telemetry app)))
    (cond ((%llm-loading-model app) "Loading model...")
          ((getf tel :probing-p) "Checking available models...")
          ((not (getf tel :online-p)) "Refresh to check available models")
          ((eq :single (getf tel :load-mode))
           (if (eq :avalon (endpoint-id (llm-app-endpoint app)))
               "Single model · switch with llm-switch on chungus2, then Refresh"
               "Single model · switch on the host, then Refresh"))
          ((member (llm-app-model app) (getf tel :loading-models) :test #'equal)
           "Loading · Refresh to check progress")
          ((%llm-model-loaded-p app) "Loaded")
          ((eq :router (getf tel :load-mode)) "Use Load to start this model")
          ((eq :ollama (getf tel :load-mode)) "Load now or send to start this model")
          (t "Selected for next message"))))

(defun %llm-update-telemetry-ui (app tel)
  (setf (llm-app-telemetry app) tel)
  (%llm-update-model-controls app)
  (let* ((online (getf tel :online-p))
         (busy (or (%llm-loading-model app) (llm-app-streaming-p app) (getf tel :busy-p)))
         (text (or (getf tel :status-text) (if online "ONLINE" "OFFLINE"))))
    (setf (led-state (%llm-telemetry-led app))
          (cond (busy :warn) (online :ok) (t :err))
          (ui-label-text (%llm-telemetry-lbl app))
          (if (llm-app-streaming-p app) (format nil "STREAMING · ~A" text) text))))

(defun %llm-update-conversation-header (app)
  (let ((c (llm-app-conversation app)))
    (if c
        (setf (ui-label-text (%llm-chat-title-lbl app))
              (if (conversation-parent-id c)
                  (format nil "↳ ~A" (conversation-title c))
                  (conversation-title c))
              (ui-label-text (%llm-chat-sub-lbl app))
              (format nil "~D message~:P  ·  ~A"
                      (length (conversation-messages c)) (%llm-model-description app)))
        (setf (ui-label-text (%llm-chat-title-lbl app)) "New Chat"
              (ui-label-text (%llm-chat-sub-lbl app)) ""))))

(defun %llm-refresh-sidebar (app)
  (let ((cur (llm-app-conversation app))
        (filter (ui-value (%llm-search-input app))))
    (llm-conversation-list-rebuild (%llm-conv-list app)
                                   (llm-app-conversations app)
                                   :selected-id (and cur (conversation-id cur))
                                   :filter filter)))

(defun %llm-refresh-transcript (app &key scroll-bottom)
  ;; Never carry approval for a block or turn into a different transcript.
  (when (ui-visible-p (%llm-confirmation app))
    (banner-close (%llm-confirmation app)))
  (let ((c (llm-app-conversation app)))
    (llm-transcript-set-messages (%llm-transcript app)
                                 (and c (conversation-messages c))
                                 :streaming-p (llm-app-streaming-p app))
    (%llm-update-conversation-header app)
    (when scroll-bottom
      ;; The scroll view clamps this to the NEW content height at layout.
      ;; UI-SCROLL-TO would clamp to the previous (often shorter) transcript.
      (setf (ui-scroll-y (%llm-transcript-scroll app)) most-positive-fixnum))))

(defun %llm-ensure-conv-in-list (app conv)
  (when conv
    (let ((existing (find (conversation-id conv) (llm-app-conversations app)
                          :key #'conversation-id :test #'equal)))
      (unless existing
        (push conv (llm-app-conversations app))))
    (setf (llm-app-conversations app)
          (sort (copy-list (llm-app-conversations app)) #'>
                :key (lambda (c) (or (conversation-updated-ut c) 0))))))

(defun %llm-apply-models-and-telemetry (app models telemetry)
  (let* ((default (endpoint-default-model (llm-app-endpoint app)))
         (selected (or (find (llm-app-model app) models :test #'equal)
                       (find default models :test #'equal)
                       (first models)
                       (llm-app-model app) default)))
    ;; Keep a configured fallback for APIs without discovery, but never offer
    ;; it as an installed model or preload target.
    (setf (llm-app-models app) models
          (llm-app-model app) selected
          (generix.ui::cycle-options (%llm-model-btn app)) models
          (ui-value (%llm-model-btn app)) (or selected "auto"))
    (when (llm-app-conversation app)
      (setf (conversation-model (llm-app-conversation app)) selected))
    (%llm-update-telemetry-ui app telemetry)
    (%llm-update-conversation-header app)
    (%llm-refresh-sidebar app)))

(defun %llm-probe (backend seq load-model)
  ;; Always re-read residency after a request. A router can acknowledge the
  ;; request before the worker is ready to serve it.
  (let* ((failure (when load-model
                    (handler-case (progn (llm-load-model backend load-model) nil)
                      (error (e) (princ-to-string e)))))
         (tel (or (ignore-errors (llm-probe-telemetry backend))
                  (list :online-p nil :status-text "OFFLINE")))
         (catalog (getf tel :available-models :unknown))
         (models (if (eq catalog :unknown) (ignore-errors (llm-list-models backend)) catalog)))
    (list :probe seq models tel load-model failure)))

(defun %llm-finish-probe (app msg)
  (destructuring-bind (_ seq models tel &optional requested failure) msg
    (declare (ignore _))
    (when (= seq (%llm-probe-seq app))
      (setf (%llm-loading-model app) nil)
      (%llm-apply-models-and-telemetry app models tel)
      (%llm-set-status
       app (cond (failure (format nil "Load failed: ~A" failure))
                 (requested (format nil "~A ~A"
                                    (if (member requested (getf tel :loaded-models) :test #'equal)
                                        "Loaded" "Load requested for")
                                    requested))
                 (t (format nil "~A: ~A" (endpoint-name (llm-app-endpoint app))
                            (or (getf tel :status-text) "ready")))))
      t)))

(defun %llm-request-probe (app &optional load-model)
  (let ((backend (llm-app-backend app))
        (seq (incf (%llm-probe-seq app)))
        (inbox (llm-app-inbox app)))
    (setf (%llm-loading-model app) load-model)
    (%llm-update-model-controls app)
    (%llm-update-conversation-header app)
    (%llm-set-status app (if load-model (format nil "Loading ~A..." load-model)
                             (format nil "Probing ~A..." (endpoint-name (llm-app-endpoint app)))))
    (if (%llm-sync-backend-p backend)
        (%llm-finish-probe app (%llm-probe backend seq load-model))
        (async:submit-async-job
         (lambda () (async:channel-post inbox (%llm-probe backend seq load-model)))
         :name "LLM Studio model probe"))))

(defun llm-app-refresh (app)
  "Query available models and live telemetry from the active endpoint backend."
  (unless (%llm-loading-model app) (%llm-request-probe app)))

(defun llm-app-load-model (app)
  "Preload the selected model when supported and no turn or load is in progress."
  (when (and (ui-enabled-p (%llm-load-btn app))
             (member (llm-app-model app) (llm-app-models app) :test #'equal))
    (%llm-request-probe app (llm-app-model app))))

(defun llm-app-select-endpoint (app endpoint-or-id)
  "Switch active endpoint (by LLM-ENDPOINT or ID), rebuild backend, and probe models/telemetry."
  (let ((ep (if (typep endpoint-or-id 'llm-endpoint)
                endpoint-or-id
                (find-llm-endpoint endpoint-or-id (llm-app-endpoints app)))))
    (when (and ep (not (llm-app-streaming-p app)))
      (setf (%llm-loading-model app) nil
            (llm-app-model app) nil
            (llm-app-endpoint app) ep
            (llm-app-backend app) (if (and *initial-llm-backend*
                                           (eq ep (backend-endpoint *initial-llm-backend*)))
                                      *initial-llm-backend*
                                      (make-backend-for-endpoint ep))
            (ui-value (%llm-endpoint-btn app)) (endpoint-id ep))
      (when (llm-app-conversation app)
        (setf (conversation-endpoint-id (llm-app-conversation app)) (endpoint-id ep)))
      (%llm-apply-models-and-telemetry app nil '(:probing-p t :status-text "Probing..."))
      (llm-app-refresh app)
      ep)))

(defun llm-app-select-model (app model-name)
  "Select a model for subsequent messages, respecting the advertised catalog if present."
  (when (and (not (%llm-loading-model app)) (not (llm-app-streaming-p app))
             (stringp model-name) (plusp (length model-name))
             (or (null (llm-app-models app)) (member model-name (llm-app-models app) :test #'equal)))
    (setf (llm-app-model app) model-name
          (ui-value (%llm-model-btn app)) model-name)
    (when (llm-app-conversation app)
      (setf (conversation-model (llm-app-conversation app)) model-name))
    (%llm-update-model-controls app)
    (%llm-update-conversation-header app)
    (%llm-refresh-sidebar app)
    (%llm-set-status app (format nil "Selected ~A" model-name))
    model-name))

(defun %close-prompt-editor (app)
  (when (ui-visible-p (%llm-prompt-panel app))
    (setf (ui-visible-p (%llm-prompt-panel app)) nil)
    (%llm-set-status app "Prompt editor closed")
    (ui-focus (ui-app-root app) (%llm-composer app))))

(defun %show-prompt-text (app text)
  (let ((input (%llm-prompt-input app)))
    (setf (ui-value input) text)
    (ui-text-set-caret input 0)
    (ui-invalidate input :layout t)
    (ui-focus (ui-app-root app) input)))

(defun %open-prompt-editor (app)
  (let ((preset (find (llm-app-preset-name app) *llm-presets* :key #'preset-name :test #'string-equal)))
    (cond ((null preset) (%llm-set-status app "Choose a registered preset to edit."))
          ((ui-visible-p (%llm-prompt-panel app))
           (ui-focus (ui-app-root app) (%llm-prompt-input app)))
          (t
           (setf (ui-visible-p (%llm-prompt-panel app)) t)
           (%show-prompt-text app (preset-system-prompt preset))
           (%llm-set-status app "Save updates this chat and future chats with this preset.")))))

(defun llm-app-select-preset (app preset-name)
  "Apply a registered preset to this chat. Leave other chats' prompts intact."
  (let* ((preset (find-llm-preset preset-name))
         (editing (ui-visible-p (%llm-prompt-panel app))))
    (when preset
      (when (and editing
                 (not (equal (ui-value (%llm-prompt-input app))
                             (preset-system-prompt (find-llm-preset (llm-app-preset-name app))))))
        (setf (ui-value (%llm-preset-btn app)) (llm-app-preset-name app))
        (%llm-set-status app "Save or cancel the current edit before changing presets.")
        (return-from llm-app-select-preset nil))
      (handler-case
          (when (llm-app-conversation app)
            (%apply-conversation-preset (llm-app-conversation app) preset))
        (error (e)
          (setf (ui-value (%llm-preset-btn app)) (llm-app-preset-name app))
          (%llm-set-status app (format nil "Could not update chat: ~A" e))
          (return-from llm-app-select-preset nil)))
      (setf (llm-app-preset-name app) (preset-name preset)
            (ui-value (%llm-preset-btn app)) (preset-name preset))
      (when editing (%show-prompt-text app (preset-system-prompt preset)))
      (%llm-update-conversation-header app)
      (%llm-set-status app (format nil "Preset: ~A" (preset-name preset)))
      preset)))

(defun %save-prompt-editor (app)
  (let ((preset (find-llm-preset (llm-app-preset-name app))))
    (handler-case
        (progn
          (%save-prompt-override preset (ui-value (%llm-prompt-input app)))
          (when (llm-app-select-preset app (preset-name preset))
            (%close-prompt-editor app)
            (%llm-set-status app (format nil "Saved prompt for ~A" (preset-name preset)))))
      (error (e) (%llm-set-status app (format nil "Could not save preset: ~A" e))))))

(defun llm-app-new-chat (app)
  "Start a fresh conversation with current endpoint, model, and preset."
  (%close-prompt-editor app)
  (when (llm-app-streaming-p app)
    (llm-app-cancel-stream app))
  (let* ((preset (find-llm-preset (llm-app-preset-name app)))
         (ep (llm-app-endpoint app))
         (conv (make-llm-conversation
                :title "New Chat"
                :endpoint-id (if ep (endpoint-id ep) :avalon)
                :model (or (llm-app-model app) (and ep (endpoint-default-model ep)))
                :preset-name (if preset (preset-name preset) "Default Assistant")
                :system-prompt (if preset (preset-system-prompt preset) ""))))
    (setf (llm-app-conversation app) conv)
    (%llm-ensure-conv-in-list app conv)
    (%llm-refresh-sidebar app)
    (%llm-refresh-transcript app)
    (%llm-set-status app "Started new conversation")
    conv))

(defun llm-app-select-conversation (app conv)
  "Switch the active transcript viewport to CONV."
  (when conv
    (%close-prompt-editor app)
    (when (llm-app-streaming-p app)
      (llm-app-cancel-stream app))
    (let ((ep (find-llm-endpoint (conversation-endpoint-id conv) (llm-app-endpoints app)))
          (model (conversation-model conv)))
      (setf (llm-app-conversation app) conv)
      (when (and ep (not (eq ep (llm-app-endpoint app))))
        (llm-app-select-endpoint app ep))
      (when model (setf (llm-app-model app) model))
      (%llm-apply-models-and-telemetry app (llm-app-models app) (llm-app-telemetry app)))
    (when (conversation-preset-name conv)
      (setf (llm-app-preset-name app) (conversation-preset-name conv)
            (ui-value (%llm-preset-btn app)) (conversation-preset-name conv)))
    (%llm-refresh-transcript app :scroll-bottom t)
    (%llm-set-status app (format nil "Opened: ~A" (conversation-title conv)))
    conv))

(defun llm-app-delete-conversation (app &optional (conv (llm-app-conversation app)))
  "Delete CONV from disk and sidebar, opening the next conversation or a fresh one."
  (when conv
    (let ((id (conversation-id conv)))
      (delete-conversation id)
      (setf (llm-app-conversations app)
            (remove id (llm-app-conversations app) :key #'conversation-id :test #'equal))
      (if (llm-app-conversations app)
          (llm-app-select-conversation app (first (llm-app-conversations app)))
          (llm-app-new-chat app))
      (%llm-set-status app "Deleted conversation")
      t)))

(defun llm-app-fork-conversation (app &optional message-index)
  "Branch the current conversation from MESSAGE-INDEX (default: end), save, and select it."
  (let ((cur (llm-app-conversation app)))
    (when cur
      (when (llm-app-streaming-p app)
        (llm-app-cancel-stream app))
      (let ((branch (fork-conversation cur message-index)))
        (save-conversation branch)
        (%close-prompt-editor app)
        (setf (llm-app-conversation app) branch)
        (%llm-ensure-conv-in-list app branch)
        (%llm-refresh-sidebar app)
        (%llm-refresh-transcript app :scroll-bottom t)
        (%llm-set-status app (format nil "Branched conversation (~D msgs)"
                                     (length (conversation-messages branch))))
        (ui-play-sound :click)
        branch))))

(defun llm-app-attach-buffer (app &optional wb-app)
  (let ((att (llm-attach-active-buffer wb-app)))
    (if att
        (progn
          (push att (llm-app-pending-attachments app))
          (%llm-update-attachments-label app)
          (%llm-set-status app (format nil "Attached buffer: ~A" (second att)))
          att)
        (progn
          (%llm-set-status app "No active Workbench buffer open")
          nil))))

(defun llm-app-attach-file (app path)
  (let ((att (llm-attach-file path)))
    (when att
      (push att (llm-app-pending-attachments app))
      (%llm-update-attachments-label app)
      (%llm-set-status app (format nil "Attached ~A: ~A"
                                   (string-downcase (symbol-name (first att))) (second att)))
      att)))

(defun llm-app-attach-screenshot (app &optional shot-or-path)
  (let ((att (llm-attach-latest-screenshot shot-or-path)))
    (if att
        (progn
          (push att (llm-app-pending-attachments app))
          (%llm-update-attachments-label app)
          (%llm-set-status app (format nil "Attached screenshot: ~A" (second att)))
          att)
        (progn
          (%llm-set-status app "No screenshot found in ~/Pictures/Screenshots/")
          nil))))

(defun llm-app-clear-attachments (app)
  (setf (llm-app-pending-attachments app) nil)
  (%llm-update-attachments-label app)
  (%llm-set-status app "Cleared pending attachments"))

(defun %llm-current-turn-p (app seq)
  ;; The compositor owns the turn. A sequence alone still matches after
  ;; Stop or the first terminal callback, until the next Send.
  (and (= seq (%llm-stream-seq app))
       (llm-app-streaming-p app)
       (%llm-active-msg app)
       (eq (%llm-active-conversation app) (llm-app-conversation app))))

(defun %llm-release-turn (app)
  (setf (llm-app-streaming-p app) nil
        (%llm-cancel-cell app) nil
        (%llm-active-conversation app) nil
        (%llm-active-msg app) nil))

(defun llm-app-cancel-stream (app)
  "Stop accepting replies immediately. Keep the displayed turn in memory without saving it."
  (when (llm-app-streaming-p app)
    (let ((cell (%llm-cancel-cell app))
          (msg (%llm-active-msg app)))
      (when cell (setf (car cell) t))
      (%llm-release-turn app)
      (when msg
        (setf (message-code-blocks msg) (parse-code-blocks (message-content msg)))))
    (%llm-update-telemetry-ui app (llm-app-telemetry app))
    (%llm-refresh-transcript app)
    (%llm-set-status app "Stopped · turn unsaved")
    t))

(defun %llm-finalize-stream-turn (app stats &optional error-text)
  (when (getf stats :cancelled-p)
    (return-from %llm-finalize-stream-turn (llm-app-cancel-stream app)))
  (let ((msg (%llm-active-msg app))
        (conv (%llm-active-conversation app)))
    (%llm-release-turn app)
    (when msg
      (when error-text
        (setf (message-content msg)
              (if (plusp (length (message-content msg)))
                  (format nil "~A~%~%[Error: ~A]" (message-content msg) error-text)
                  (format nil "[Error: ~A]" error-text))))
      (setf (message-code-blocks msg) (parse-code-blocks (message-content msg)))
      (when stats
        (when (getf stats :model) (setf (message-model msg) (getf stats :model)))
        (when (getf stats :tok-per-sec) (setf (message-tok-per-sec msg) (getf stats :tok-per-sec)))
        (when (getf stats :prompt-tokens) (setf (message-prompt-tokens msg) (getf stats :prompt-tokens)))
        (when (getf stats :completion-tokens)
          (setf (message-completion-tokens msg) (getf stats :completion-tokens)))))
    (when conv
      (setf (conversation-updated-ut conv) (get-universal-time))
      (%llm-ensure-conv-in-list app conv)
      (save-conversation conv))
    (%llm-update-telemetry-ui app (llm-app-telemetry app))
    (%llm-refresh-sidebar app)
    (%llm-refresh-transcript app :scroll-bottom t)
    (%llm-set-status app
      (cond
        (error-text (format nil "Error: ~A" (subseq error-text 0 (min 64 (length error-text)))))
        ((and stats (getf stats :tok-per-sec))
         (format nil "Done · ~,1F tok/s (~A tok)"
                 (getf stats :tok-per-sec) (or (getf stats :completion-tokens) "?")))
        (t "Done")))))

(defun %llm-run-stream-job (inbox seq thunk)
  ;; The worker unwinds before the compositor sees :ERROR. For stack
  ;; exhaustion, copy a bounded snapshot while the frames still exist.
  ;; Log only function names after unwinding, never arguments or chat text.
  (let ((frames nil))
    (handler-case
        (handler-bind ((sb-kernel::control-stack-exhausted
                         (lambda (c)
                           (setf frames
                                 (ignore-errors
                                   (getf (generix.workbench-eval:capture-incident c :llm-studio :stream)
                                         :frames))))))
          (funcall thunk))
      (serious-condition (c)
        (async:channel-post inbox (list :error seq (princ-to-string c)))
        (when frames
          (format *error-output* "~&[LLM Studio] Stream stack exhausted. Frames ~{~A~^ <- ~}~%"
                  (loop for frame in frames collect (getf frame :name))))))))

(defun llm-app-send-prompt (app &optional explicit-text)
  "Send EXPLICIT-TEXT (or composer text) plus pending attachments to the active LLM backend."
  ;; Do not submit the previous host's ID or an unverified configured default
  ;; while the first catalog for this endpoint is still in flight.
  (when (or (%llm-loading-model app) (getf (llm-app-telemetry app) :probing-p))
    (%llm-set-status app "Wait for the model check to finish.")
    (return-from llm-app-send-prompt nil))
  (let* ((raw (or explicit-text (ui-value (%llm-composer app)) ""))
         (text (string-trim '(#\Space #\Tab #\Newline #\Return) raw)))
    (when (zerop (length text))
      (return-from llm-app-send-prompt nil))
    (when (llm-app-streaming-p app)
      (llm-app-cancel-stream app))
    (unless (llm-app-conversation app)
      (llm-app-new-chat app))
    (let* ((conv (llm-app-conversation app))
           (ep (llm-app-endpoint app))
           (ep-id (if ep (endpoint-id ep) :avalon))
           (model (or (llm-app-model app) (and ep (endpoint-default-model ep)) "default"))
           (preset (find-llm-preset (llm-app-preset-name app)))
           (atts (nreverse (copy-list (llm-app-pending-attachments app))))
           (user-msg (make-llm-message
                      :role :user :content text :attachments atts
                      :endpoint-id ep-id :model model))
           (asst-msg (make-llm-message
                      :role :assistant :content "" :thinking ""
                      :endpoint-id ep-id :model model))
           (history (append (conversation-messages conv) (list user-msg)))
           (seq (incf (%llm-stream-seq app)))
           (cancel-cell (cons nil nil))
           (backend (llm-app-backend app)))
      ;; Clear composer & pending attachments
      (unless explicit-text
        (setf (ui-value (%llm-composer app)) ""))
      (setf (llm-app-pending-attachments app) nil)
      (%llm-update-attachments-label app)
      ;; Auto-title new chat from first prompt
      (when (and (null (conversation-messages conv))
                 (string= "New Chat" (conversation-title conv)))
        (let ((nl (position #\Newline text)))
          (setf (conversation-title conv)
                (subseq text 0 (min 44 (or nl (length text)))))))
      (setf (conversation-messages conv) (append history (list asst-msg))
            (conversation-endpoint-id conv) ep-id
            (conversation-model conv) model
            (conversation-updated-ut conv) (get-universal-time)
            (llm-app-streaming-p app) t
            (%llm-cancel-cell app) cancel-cell
            (%llm-active-conversation app) conv
            (%llm-active-msg app) asst-msg)
      (%llm-ensure-conv-in-list app conv)
      (%llm-update-telemetry-ui app (llm-app-telemetry app))
      (%llm-refresh-sidebar app)
      (%llm-refresh-transcript app :scroll-bottom t)
      (%llm-set-status app (format nil "Streaming from ~A..." model))
      ;; An empty saved prompt explicitly disables the system message.
      (let ((sys-prompt (conversation-system-prompt conv))
            (temp (if preset (preset-temperature preset) 0.7f0))
            (max-tok (if preset (preset-max-tokens preset) 2048)))
        (if (%llm-sync-backend-p backend)
            (let ((done-stats nil)
                  (err-msg nil))
              (llm-stream-chat
               backend history
               :model model :system-prompt sys-prompt :temperature temp :max-tokens max-tok
               :cancel-fn (lambda () (car cancel-cell))
               :on-thinking (lambda (chunk)
                              (when (%llm-current-turn-p app seq)
                                (setf (message-thinking asst-msg)
                                      (concatenate 'string (message-thinking asst-msg) chunk))))
               :on-token (lambda (chunk)
                           (when (%llm-current-turn-p app seq)
                             (setf (message-content asst-msg)
                                   (concatenate 'string (message-content asst-msg) chunk))))
               :on-done (lambda (st) (setf done-stats st))
               :on-error (lambda (e) (setf err-msg e)))
              (when (%llm-current-turn-p app seq)
                (%llm-finalize-stream-turn app done-stats err-msg)))
            (let ((inbox (llm-app-inbox app)))
              (async:submit-async-job
               (lambda ()
                 (%llm-run-stream-job
                  inbox seq
                  (lambda ()
                    (llm-stream-chat
                     backend history
                     :model model :system-prompt sys-prompt :temperature temp :max-tokens max-tok
                     :cancel-fn (lambda () (car cancel-cell))
                     :on-thinking (lambda (chunk) (async:channel-post inbox (list :think seq chunk)))
                     :on-token (lambda (chunk) (async:channel-post inbox (list :token seq chunk)))
                     :on-done (lambda (st) (async:channel-post inbox (list :done seq st)))
                     :on-error (lambda (e) (async:channel-post inbox (list :error seq e)))))))
               :name "LLM Studio stream"))))
      asst-msg)))

(defun llm-app-eval-code-block (app code-block)
  "Evaluate trusted Lisp in the desktop process. UI callers must confirm first."
  (multiple-value-bind (ok res) (llm-eval-code-block-in-sandbox code-block)
    (let ((line (format nil "Live Lisp [~A]  ~A" (if ok "OK" "ERR") res)))
      (setf (llm-app-last-eval-result app) res
            (ui-label-text (%llm-eval-lbl app))
            (substitute #\Space #\Newline (subseq line 0 (min 140 (length line)))))
      (%llm-set-status app (if ok "Ran Lisp in the desktop process" "Desktop Lisp evaluation error"))
      (ui-play-sound (if ok :eval :click))
      (values ok res))))

(defun llm-app-open-code-block (app code-block)
  (multiple-value-bind (ok name) (llm-open-code-block-in-workbench code-block)
    (%llm-set-status app (if ok (format nil "Opened ~A in Workbench" name) (princ-to-string name)))
    (ui-play-sound :click)
    (values ok name)))

(defun llm-app-speak-message (app msg)
  (let ((inbox (llm-app-inbox app)))
    (%llm-set-status app "Speaking via Kokoro TTS...")
    (llm-speak-text (message-content msg)
                    :on-done (lambda (info) (async:channel-post inbox (list :status info)))
                    :on-error (lambda (err) (async:channel-post inbox (list :status err))))))

(defun llm-app-illustrate-message (app msg)
  "Replace the prompt in an open Diffusion Studio without rendering."
  (multiple-value-bind (ok prompt info) (llm-illustrate-turn msg)
    (declare (ignore prompt))
    (%llm-set-status app info)
    (ui-play-sound :click)
    (values ok info)))

(defun llm-app-clip-notes (app &key directory)
  (let ((conv (llm-app-conversation app)))
    (when conv
      (multiple-value-bind (path md)
          (clip-conversation-to-notes conv :directory (or directory (resolve-llm-notes-directory)))
        (%llm-set-status app (format nil "Clipped chat to ~A" (file-namestring path)))
        (ui-play-sound :click)
        (values path md)))))

(defun llm-app-send-to-agent (app)
  (let ((conv (llm-app-conversation app)))
    (when conv
      (let ((rec (ignore-errors (agent:present-to-agent conv :notify nil))))
        (%llm-set-status app "Presented conversation to Agent Desk")
        (ui-play-sound :click)
        (values conv rec)))))

(defun llm-app-inspect-current (app)
  (let ((conv (llm-app-conversation app)))
    (when conv
      (%inspect-llm-object conv)
      (%llm-set-status app "Inspecting LLM-CONVERSATION")
      conv)))

(defun %llm-handle-transcript-action (app kind msg-index payload)
  (case kind
    (:code-eval
     (let ((code (copy-seq (code-block-code payload))))
       (banner-open (%llm-confirmation app)
                    "Run this trusted Lisp block in the desktop process?"
                    :confirm-label "Trust and run"
                    :on-confirm (lambda (text)
                                  (declare (ignore text))
                                  (llm-app-eval-code-block app code)))))
    (:code-workbench (llm-app-open-code-block app payload))
    (:code-copy
     (%llm-set-status app (if (%copy-text-to-clipboard (code-block-code payload))
                              "Copied code block to clipboard"
                              "Code block copy failed"))
     (ui-play-sound :click))
    (:turn-fork (llm-app-fork-conversation app msg-index))
    (:turn-speak (llm-app-speak-message app payload))
    (:turn-illustrate
     (banner-open (%llm-confirmation app)
                  "Replace the open Diffusion Studio prompt with up to 360 characters?"
                  :confirm-label "Replace prompt"
                  :on-confirm (lambda (text)
                                (declare (ignore text))
                                (llm-app-illustrate-message app payload))))
    (:turn-inspect (%inspect-llm-object payload))))

;;; ---------------------------------------------------------------------------
;;; 6. Async Mailbox Draining (0 B When Idle!)
;;; ---------------------------------------------------------------------------

(defun %llm-drain-inbox (app)
  "Drain async probe/stream/TTS messages on the compositor thread. 0 B when empty."
  (let ((inbox (llm-app-inbox app)))
    (when (symbol-value inbox)
      (let ((changed nil)
            (needs-transcript nil))
        (dolist (msg (async:channel-drain inbox))
          (case (first msg)
            (:probe
             (when (%llm-finish-probe app msg) (setf changed t)))
            (:think
             (destructuring-bind (_ seq chunk) msg
               (declare (ignore _))
               (when (%llm-current-turn-p app seq)
                 (let ((m (%llm-active-msg app)))
                   (setf (message-thinking m) (concatenate 'string (message-thinking m) chunk)
                         needs-transcript t changed t)))))
            (:token
             (destructuring-bind (_ seq chunk) msg
               (declare (ignore _))
               (when (%llm-current-turn-p app seq)
                 (let ((m (%llm-active-msg app)))
                   (setf (message-content m) (concatenate 'string (message-content m) chunk)
                         needs-transcript t changed t)))))
            (:done
             (destructuring-bind (_ seq stats) msg
               (declare (ignore _))
               (when (%llm-current-turn-p app seq)
                 (%llm-finalize-stream-turn app stats nil)
                 (setf needs-transcript nil changed t))))
            (:error
             (destructuring-bind (_ seq err) msg
               (declare (ignore _))
               (when (%llm-current-turn-p app seq)
                 (%llm-finalize-stream-turn app nil err)
                 (setf needs-transcript nil changed t))))
            (:status
             (destructuring-bind (_ text) msg
               (declare (ignore _))
               (%llm-set-status app text)
               (setf changed t)))))
        (when needs-transcript
          (%llm-refresh-transcript app :scroll-bottom t))
        changed))))

(defun poll-llm-chat (session)
  "Session poller draining LLM Studio async mailboxes. Strictly 0 B when idle."
  (when *active-llm-apps*
    (dolist (app *active-llm-apps*)
      (when (and (not (%llm-closed-p app))
                 (symbol-value (llm-app-inbox app)))
        (when (%llm-drain-inbox app)
          (dolist (w (session:session-native-windows session))
            (when (eq app (win:native-window-app w))
              (setf (win:native-window-dirty-p w) t)
              (return))))))))

(defmethod win:app-window-closing :after ((app llm-chat-app) win)
  (llm-app-cancel-stream app)
  (setf (%llm-closed-p app) t
        *active-llm-apps* (remove app *active-llm-apps*))
  (when (eq win *llm-chat-window*)
    (setf *llm-chat-window* nil))
  (unless *active-llm-apps*
    (session:unregister-session-poller :llm-chat)))

;;; ---------------------------------------------------------------------------
;;; 7. App Construction & Keyboard Shortcuts
;;; ---------------------------------------------------------------------------

;; Keep Load and Refresh reachable even for long repository-qualified IDs.
(defclass llm-model-button (ui-cycle-button) ())

(defmethod ui-measure ((button llm-model-button) width height)
  (multiple-value-bind (w h) (call-next-method)
    (values (min w (max 100 (floor width 3))) h)))

(defun %endpoint-cycle-options (endpoints)
  (mapcar (lambda (ep) (cons (endpoint-id ep) (endpoint-name ep))) endpoints))

(defun %preset-cycle-options ()
  (mapcar (lambda (p) (cons (preset-name p) (preset-name p))) (list-llm-presets)))

(defmethod initialize-instance :after ((app llm-chat-app) &key)
  (let* ((backend (or (llm-app-backend app) *initial-llm-backend* *llm-backend*))
         (ep (or (llm-app-endpoint app) (and backend (backend-endpoint backend)))))
    (unless (llm-app-endpoints app)
      (setf (llm-app-endpoints app)
            (or *initial-llm-endpoints* *llm-endpoints*
                (if ep (adjoin ep *default-llm-endpoints*) *default-llm-endpoints*))))
    (setf (llm-app-endpoint app) (or ep (first (llm-app-endpoints app)))
          (llm-app-backend app) (or backend (make-backend-for-endpoint (llm-app-endpoint app)))))
  (handler-case (%load-prompt-overrides)
    (error (e) (warn "LLM Studio: ~A" e)))
  (setf (llm-app-conversations app) (list-saved-conversations))
  (let* ((ep (llm-app-endpoint app))
         (endpoint-btn (make-instance 'ui-cycle-button
                         :id :llm-endpoint-btn
                         :prefix "Host: "
                         :options (%endpoint-cycle-options (llm-app-endpoints app))
                         :value (endpoint-id ep)
                         :hint "Cycle LLM backend endpoint"
                         :on-change (lambda (btn val)
                                      (declare (ignore btn))
                                      (llm-app-select-endpoint app val))))
         (model-btn (make-instance 'llm-model-button
                      :id :llm-model-btn
                      :prefix "Model: "
                      :options nil
                      :value (or (endpoint-default-model ep) "default")
                      :hint "Cycle model on active endpoint"
                      :on-change (lambda (btn val)
                                   (declare (ignore btn))
                                   (llm-app-select-model app val))))
         (load-btn (ui-btn "Load" (lambda () (llm-app-load-model app))
                           :id :llm-load-btn :visible-p nil :enabled-p nil
                           :hint "Preload the selected model without sending a message"))
         (preset-btn (make-instance 'ui-cycle-button
                       :id :llm-preset-btn
                       :prefix "Preset: "
                       :options (%preset-cycle-options)
                       :value (llm-app-preset-name app)
                       :hint "Cycle live system prompt preset"
                       :on-change (lambda (btn val)
                                    (declare (ignore btn))
                                    (llm-app-select-preset app val))))
         (tel-led (make-instance 'ui-status-led :id :llm-tel-led :state :warn))
         (tel-lbl (make-instance 'ui-label
                    :id :llm-tel-lbl :font :mono-small :color-role :well
                    :text "Probing..." :shrink-p t :weight 1))
         (tel-strip (make-instance 'ui-readout-strip :padding 3 :gap 5 :min-w 190 :weight 1
                      :children (list tel-led tel-lbl)))
         (refresh-btn (make-instance 'ui-button
                        :id :llm-refresh-btn :text "Refresh"
                        :hint "Refresh models & probe VRAM/ctx telemetry [Ctrl+R]"
                        :on-click (lambda () (llm-app-refresh app))))
         (new-btn (make-instance 'ui-button
                    :id :llm-new-btn :text "New Chat" :primary t
                    :hint "Start a new conversation [Ctrl+N]"
                    :on-click (lambda () (llm-app-new-chat app))))
         (sidebar-btn (ui-btn "Sidebar" (lambda () (llm-app-toggle-sidebar app))
                              :id :llm-sidebar-btn :hint "Show or hide conversations [Ctrl+Shift+B]"
                              :active-fn (lambda () (not (split-collapsed-p (%llm-split app))))))
         (header-strip (make-instance 'ui-hstack :raised-p t :gap 5 :padding 4
                         :children (list sidebar-btn new-btn endpoint-btn model-btn load-btn refresh-btn tel-strip)))
         ;; Left sidebar: Conversations + Attachments
         (search-in (make-instance 'ui-text-input
                      :id :llm-conv-search :min-w 140 :value ""
                      :on-change (lambda (inp val)
                                   (declare (ignore inp val))
                                   (%llm-refresh-sidebar app))))
         (conv-list (make-instance 'llm-conversation-list
                      :id :llm-conv-list
                      :on-select (lambda (c) (llm-app-select-conversation app c))))
         (conv-scroll (make-instance 'ui-scroll-view
                        :id :llm-conv-scroll :well-p t :shrink-p t :weight 1
                        :children (list conv-list)))
         (attach-lbl (make-instance 'ui-wrapped-label
                       :id :llm-attach-lbl :font :mono-small :color-role :well
                       :text "None — use + Buffer or + Screenshot below"))
         (attach-box (make-instance 'ui-vstack :well-p t :gap 3 :padding 5
                       :children (list (make-instance 'ui-hstack :gap 4 :padding 0
                                         :children (list (make-instance 'ui-label
                                                           :text "ATTACHMENTS" :font :mono-small
                                                           :color-role :kw :weight 1)
                                                         (make-instance 'ui-button
                                                           :id :llm-btn-clear-att :text "Clear"
                                                           :on-click (lambda () (llm-app-clear-attachments app)))))
                                       attach-lbl)))
         (left-pane (make-instance 'ui-vstack :gap 4 :padding 4 :min-w 235
                      :children (list (make-instance 'ui-hstack :well-p t :padding 4 :gap 4
                                        :children (list (make-instance 'ui-label
                                                          :text "CONVERSATIONS" :font :mono-small
                                                          :color-role :kw :weight 1)
                                                        (make-instance 'ui-button
                                                          :id :llm-btn-fork :text "Fork"
                                                          :hint "Branch active conversation [Ctrl+F]"
                                                          :on-click (lambda () (llm-app-fork-conversation app)))
                                                        (make-instance 'ui-button
                                                          :id :llm-btn-del :text "Del"
                                                          :hint "Delete active conversation"
                                                          :on-click (lambda () (llm-app-delete-conversation app)))))
                                      search-in
                                      conv-scroll
                                      attach-box)))
         ;; Right main pane: Chat title bar + transcript + eval strip + composer
         (chat-title (make-instance 'ui-label :id :llm-chat-title :font :ui-bold :color-role :well
                       :text "New Chat" :shrink-p t :weight 1))
         (chat-sub (make-instance 'ui-wrapped-label :id :llm-chat-sub :font :mono-small :color-role :num :text ""))
         (prompt-input (make-instance 'llm-composer
                         :id :llm-prompt-input :min-h 56
                         :placeholder "Empty prompt sends no system message"
                         :action (lambda (input) (ui-text-insert input (string #\Newline)))))
         (prompt-panel
           (ui-col :id :llm-prompt-panel :raised-p t :visible-p nil
             (ui-row :padding 0
               (ui-lbl "System prompt" :font :ui-bold :weight 1 :shrink-p t)
               (ui-btn "Reset" (lambda ()
                                 (%show-prompt-text
                                  app (preset-registered-prompt
                                       (find-llm-preset (llm-app-preset-name app)))))
                       :id :llm-prompt-reset :hint "Restore the original text for review before saving")
               (ui-btn "Cancel" (lambda () (%close-prompt-editor app))
                       :id :llm-prompt-cancel :hint "Discard changes [Esc]")
               (ui-btn "Save preset" (lambda () (%save-prompt-editor app))
                       :id :llm-prompt-save :primary t
                       :hint "Update this chat and future chats with the selected preset [Ctrl+Enter]"))
             prompt-input))
         (chat-hdr (make-instance 'ui-vstack :well-p t :gap 2 :padding 5
                     :children (list (make-instance 'ui-hstack :gap 6 :padding 0
                                       :children (list chat-title preset-btn
                                                       (ui-btn "Prompt..." (lambda () (%open-prompt-editor app))
                                                               :id :llm-prompt-btn
                                                               :hint "View and edit this preset's system prompt")
                                                       (make-instance 'ui-button
                                                         :id :llm-btn-inspect :text "Inspect"
                                                         :hint "Inspect LLM-CONVERSATION presentation"
                                                         :on-click (lambda () (llm-app-inspect-current app)))))
                                     chat-sub)))
         (transcript (make-instance 'llm-transcript-view
                       :id :llm-transcript
                       :on-action (lambda (kind idx payload)
                                    (%llm-handle-transcript-action app kind idx payload))))
         (transcript-scroll (make-instance 'ui-scroll-view
                              :id :llm-transcript-scroll :well-p t :shrink-p t :weight 1
                              :children (list transcript)))
         (eval-lbl (make-instance 'ui-label :id :llm-eval-lbl :font :mono-small :color-role :well
                     :text "Eval runs trusted Lisp in this desktop process. Review each block first." :weight 1))
         (eval-strip (make-instance 'ui-readout-strip :padding 3 :gap 4
                       :children (list eval-lbl)))
         (status-lbl (make-instance 'ui-label :id :llm-status-lbl :font :mono-small :color-role :well
                       :text "Ready" :shrink-p t :weight 1))
         (splice-bar (make-instance 'ui-hstack :gap 4 :padding 0
                       :children (list (make-instance 'ui-button
                                         :id :llm-btn-buf :text "+ Buffer"
                                         :hint "Attach active Super-Workbench Editor buffer [Ctrl+B]"
                                         :on-click (lambda () (llm-app-attach-buffer app)))
                                       (make-instance 'ui-button
                                         :id :llm-btn-shot :text "+ Screenshot"
                                         :hint "Attach latest generix-screenshot for vision"
                                         :on-click (lambda () (llm-app-attach-screenshot app)))
                                       (make-instance 'ui-button
                                         :id :llm-btn-clip :text "Clip Notes"
                                         :hint "Clip conversation to SilverBullet Notes"
                                         :on-click (lambda () (llm-app-clip-notes app)))
                                       (make-instance 'ui-button
                                         :id :llm-btn-agent :text "Present to Agent"
                                         :hint "Dispatch conversation to Generix Agent Desk"
                                         :on-click (lambda () (llm-app-send-to-agent app)))
                                       (make-instance 'ui-readout-strip :padding 2 :gap 4 :weight 1
                                         :children (list status-lbl)))))
         (composer (make-instance 'llm-composer
                     :id :llm-composer :weight 1 :min-h 42
                     :placeholder "Message…  Enter to send · Shift+Enter for a new line"
                     :action (lambda (inp)
                               (declare (ignore inp))
                               (llm-app-send-prompt app))))
         (send-btn (make-instance 'ui-button
                     :id :llm-btn-send :text "Send" :primary t
                     :hint "Send prompt [Enter / Ctrl+Enter]"
                     :on-click (lambda () (llm-app-send-prompt app))))
         (stop-btn (make-instance 'ui-button
                     :id :llm-btn-stop :text "Stop"
                     :hint "Cancel active stream [Esc]"
                     :on-click (lambda () (llm-app-cancel-stream app))))
         (composer-row (make-instance 'ui-hstack :gap 5 :padding 0
                         :children (list composer send-btn stop-btn)))
         (composer-dock (make-instance 'ui-vstack :raised-p t :gap 4 :padding 5
                          :children (list splice-bar composer-row)))
         (right-pane (make-instance 'ui-vstack :gap 4 :padding 4 :min-w 460
                       :children (list chat-hdr prompt-panel transcript-scroll eval-strip composer-dock)))
         (split (make-instance 'ui-split-pane :orientation :horizontal
                  :id :llm-split :collapse-side :first :hide-sash-when-collapsed-p t
                  :ratio 0.25f0 :preserve-ratio-p t :weight 1
                  :children (list left-pane right-pane)))
         (root-stack (make-instance 'ui-vstack :gap 4 :padding 4
                       :children (list header-strip (%llm-confirmation app) split))))
    (setf (%llm-endpoint-btn app) endpoint-btn
          (%llm-model-btn app) model-btn
          (%llm-load-btn app) load-btn
          (%llm-preset-btn app) preset-btn
          (%llm-prompt-panel app) prompt-panel
          (%llm-prompt-input app) prompt-input
          (%llm-telemetry-led app) tel-led
          (%llm-telemetry-lbl app) tel-lbl
          (%llm-search-input app) search-in
          (%llm-conv-list app) conv-list
          (%llm-conv-scroll app) conv-scroll
          (%llm-attach-lbl app) attach-lbl
          (%llm-chat-title-lbl app) chat-title
          (%llm-chat-sub-lbl app) chat-sub
          (%llm-transcript app) transcript
          (%llm-transcript-scroll app) transcript-scroll
          (%llm-eval-lbl app) eval-lbl
          (%llm-status-lbl app) status-lbl
          (%llm-composer app) composer
          (%llm-split app) split
          (%llm-send-btn app) send-btn
          (%llm-stop-btn app) stop-btn)
    (ui-attach (ui-app-root app) root-stack)
    (pushnew app *active-llm-apps*)
    (session:register-session-poller :llm-chat 'poll-llm-chat)
    (llm-app-refresh app)
    (if (llm-app-conversations app)
        (llm-app-select-conversation app (first (llm-app-conversations app)))
        (llm-app-new-chat app))
    (ui-focus (ui-app-root app) composer)))

(defmethod win:app-handle-key ((app llm-chat-app) win eng kc ks mods state)
  (let ((ctrl (logbitp 2 mods)))
    (when (= state 1)
      (cond
        ((and (= ks #xff1b) (zerop (logand mods #x4c)) (ui-visible-p (%llm-confirmation app)))
         (banner-close (%llm-confirmation app))
         (return-from win:app-handle-key t))
        ((and (= ks #xff1b) (zerop (logand mods #x4c)) (ui-visible-p (%llm-prompt-panel app)))
         (%close-prompt-editor app)
         (return-from win:app-handle-key t))
        ;; Escape cancels active stream
        ((and (= ks #xff1b) (zerop (logand mods #x4c)))
         (when (llm-app-streaming-p app)
           (llm-app-cancel-stream app)
           (return-from win:app-handle-key t)))
        ;; Never send the chat draft while accepting an edit.
        ((and ctrl (member ks '(#xff0d #xff8d)))
         (if (ui-visible-p (%llm-prompt-panel app))
             (%save-prompt-editor app)
             (llm-app-send-prompt app))
         (return-from win:app-handle-key t))
        ;; Ctrl+N -> New Chat
        ((and ctrl (member ks '(#x6e #x4e)))
         (llm-app-new-chat app)
         (ui-focus (ui-app-root app) (%llm-composer app))
         (return-from win:app-handle-key t))
        ;; Ctrl+R -> Refresh models & telemetry
        ((and ctrl (member ks '(#x72 #x52)))
         (llm-app-refresh app)
         (return-from win:app-handle-key t))
        ((and ctrl (logbitp 0 mods) (member ks '(#x62 #x42)))
         (llm-app-toggle-sidebar app)
         (return-from win:app-handle-key t))
        ;; Ctrl+B -> Attach active Workbench buffer
        ((and ctrl (member ks '(#x62 #x42)))
         (llm-app-attach-buffer app)
         (return-from win:app-handle-key t))
        ;; Ctrl+F -> Fork active conversation
        ((and ctrl (member ks '(#x66 #x46)))
         (llm-app-fork-conversation app)
         (return-from win:app-handle-key t)))))
  (call-next-method))

;;; ---------------------------------------------------------------------------
;;; 8. Application Registration & Commands
;;; ---------------------------------------------------------------------------

(define-application llm-chat (:title "LLM Studio" :default-activity :dev)
  "Native Common Lisp LLM Studio with multi-backend streaming, telemetry, vision splicing, and branching chats."
  (make-instance 'llm-chat-app
    :backend (or *initial-llm-backend* *llm-backend*)
    :endpoints (or *initial-llm-endpoints* *llm-endpoints*)))

(defun open-llm-chat (&key backend endpoints)
  "Open or focus the native Generix LLM Studio window."
  (let* ((*initial-llm-backend* backend)
         (*initial-llm-endpoints* endpoints)
         (win (session:open-session-tool 'llm-chat :existing *llm-chat-window*)))
    (when (win:native-window-live-p win)
      (setf *llm-chat-window* win)
      win)))

(define-command generix.front-panel::open-llm-chat ((object presentation-object)) ()
  "Open or focus the native Generix LLM Studio."
  (declare (ignore object))
  (open-llm-chat))
