(in-package #:generix.side2-ui)

(export '(chat-tool-card
          chat-tool-card-expanded-p
          toggle-chat-tool-card
          chat-toggle-all-tools
          chat-inline-image
          chat-inline-image-loaded-p
          chat-inline-image-dimensions
          chat-thinking-card
          chat-thinking-card-expanded-p
          toggle-chat-thinking-card
          chat-toggle-all-thinking
          *chat-thinking-default-expanded-p*
          side2-finder-open-p
          open-side2-finder
          close-side2-finder
          toggle-side2-finder
          chat-minimap-rail
          chat-jump-to-turn
          chat-stop-agent
          parse-inline-markdown
          chat-rich-text
          chat-blockquote
          chat-md-table
          chat-hr
          chat-composer-input
          *chat-input-max-lines*
          chat-composer-line-count
          chat-composer-visual-lines
          side2-prompt-custom-input
          *prompt-custom-input-max-lines*
          project-transcript-stream-entry
          project-transcript-stream-entries
          apply-transcript-stream-entries))

;;; ===========================================================================
;;; Side2 Moshi-Inspired Chat View (apps/side2/side2-chat-ui.lisp)
;;;
;;; Clean, scannable, low-noise conversation view modeled after Moshi's design:
;;;  - Contextual header with status glyph, display name, model/harness pill,
;;;    live turn counter, TOOLS (N) toggle, ↓ TAIL jump, and STOP (Ctrl+C).
;;;  - Elevated visual message cards (:user amber accent, :assistant cobalt
;;;    accent, :system error crimson alert, checkpoint horizontal divider).
;;;  - Markdown headings, bullets, and sunken fenced code blocks with automatic
;;;    unified diff coloring and one-click COPY.
;;;  - Compact collapsible tool activity cards with inline mini-diffs, output
;;;    snippets, and direct OPEN <file> jumps into Super-Workbench Editor.
;;;  - 16px interactive Prompt Minimap rail with clickable prompt/error ticks
;;;    and viewport thumb.
;;;  - Action-oriented proximity approval card directly above the composer.
;;;  - Strictly 0 B allocation on steady/idle UI frames.
;;; ===========================================================================

;;; ---------------------------------------------------------------------------
;;; 1. Theme-Aware Palette Helpers (0 B, dark well & light well)
;;; ---------------------------------------------------------------------------

(declaim (inline %chat-color))
(defun %chat-color (theme key)
  "Resolve a Moshi Chat surface or accent RGBA32 color for THEME (0 B allocation)."
  (if (theme-well-light-p theme)
      (case key
        (:header-bg      #xEDF1F7FF)
        (:header-border  #xCBD5E1FF)
        (:user-bg        #xF7F1E5FF)
        (:user-border    #xDECBA8FF)
        (:user-accent    #xD97706FF)
        (:asst-bg        #xFAFBFDFF)
        (:asst-border    #xCFD7E2FF)
        (:asst-accent    #x2563EBFF)
        (:sys-bg         #xEFF3F8FF)
        (:sys-border     #xCBD5E1FF)
        (:sys-accent     #x64748BFF)
        (:err-bg         #xFEE2E2FF)
        (:err-border     #xDC2626FF)
        (:err-accent     #xDC2626FF)
        (:err-fg         #x991B1BFF)
        (:tool-bg        #xEEF2F7FF)
        (:tool-hover     #xE2E8F0FF)
        (:tool-drawer-bg #xF5F7FAFF)
        (:tool-border    #xCBD5E1FF)
        (:tool-badge-bg  #xDBEAFEFF)
        (:tool-badge-fg  #x1D4ED8FF)
        (:tool-err-bg    #xFEE2E2FF)
        (:tool-err-fg    #xB91C1CFF)
        (:tool-ok-fg     #x15803DFF)
        (:code-bg        #xF1F4F8FF)
        (:code-hdr-bg    #xE2E8F0FF)
        (:code-border    #xCBD5E1FF)
        (:diff-add-bg    #xDCFCE7FF)
        (:diff-add-fg    #x15803DFF)
        (:diff-del-bg    #xFEE2E2FF)
        (:diff-del-fg    #xB91C1CFF)
        (:diff-hunk-bg   #xE0F2FEFF)
        (:diff-hunk-fg   #x0369A1FF)
        (:cp-rule        #xCBD5E1FF)
        (:cp-pill-bg     #xE2E8F0FF)
        (:cp-fg          #x475569FF)
        (:rail-bg        #xE8EDF4FF)
        (:rail-border    #xCBD5E1FF)
        (:rail-thumb     #x94A3B8FF)
        (:rail-prompt    #xD97706FF)
        (:rail-error     #xDC2626FF)
        (:prompt-bg      #xFEF2F2FF)
        (:prompt-border  #xDC2626FF)
        (:prompt-accent  #xD97706FF)
        (:pill-bg        #xE2E8F0FF)
        (:pill-border    #xCBD5E1FF)
        (:inline-code-bg #xE2E8F0FF)
        (:inline-code-border #xCBD5E1FF)
        (:inline-code-fg #x0F766EFF)
        (:italic-fg      #x475569FF)
        (:link-fg        #x2563EBFF)
        (:strike-fg      #x94A3B8FF)
        (:quote-bg       #xF1F5F9FF)
        (:quote-bar      #x64748BFF)
        (:quote-fg       #x475569FF)
        (:table-hdr-bg   #xE2E8F0FF)
        (:table-row-alt  #xF1F5F9FF)
        (:table-border   #xCBD5E1FF)
        (:h1-fg          #x0F172AFF)
        (:h1-rule        #xCBD5E1FF)
        (:h2-fg          #x1D4ED8FF)
        (:h3-fg          #x0F766EFF)
        (:checkbox-done  #x15803DFF)
        (:composer-ph    #x94A3B8FF)
        (:think-bg       #xF3F0FAFF)
        (:think-hover    #xEAE4F7FF)
        (:think-drawer-bg #xF8F6FCFF)
        (:think-border   #xD8CEEFFF)
        (:think-accent   #x6D28D9FF)
        (:think-pill-bg  #xEDE9FEFF)
        (:think-pill-fg  #x6D28D9FF)
        (:img-bg         #x141A24FF)
        (:img-cap-bg     #xE2E8F0FF)
        (:img-border     #xCBD5E1FF)
        (:finder-bg      #xF1F5F9FF)
        (:finder-border  #x94A3B8FF)
        (:finder-sel-bg  #xDBEAFEFF)
        (:finder-hover-bg #xE2E8F0FF)
        (:finder-accent  #x2563EBFF)
        (otherwise       (theme-well-base theme)))
      (case key
        (:header-bg      #x182028FF)
        (:header-border  #x2D3846FF)
        (:user-bg        #x242C37FF)
        (:user-border    #x3D495AFF)
        (:user-accent    #xF59E0BFF)
        (:asst-bg        #x1D252FFF)
        (:asst-border    #x2E3A4AFF)
        (:asst-accent    #x3B82F6FF)
        (:sys-bg         #x1A222BFF)
        (:sys-border     #x2E3A4AFF)
        (:sys-accent     #x64748BFF)
        (:err-bg         #x34171EFF)
        (:err-border     #xEF4444FF)
        (:err-accent     #xEF4444FF)
        (:err-fg         #xFCA5A5FF)
        (:tool-bg        #x182029FF)
        (:tool-hover     #x222D3AFF)
        (:tool-drawer-bg #x121820FF)
        (:tool-border    #x2C3847FF)
        (:tool-badge-bg  #x1E334EFF)
        (:tool-badge-fg  #x7DD3FCFF)
        (:tool-err-bg    #x451A22FF)
        (:tool-err-fg    #xFCA5A5FF)
        (:tool-ok-fg     #x4ADE80FF)
        (:code-bg        #x11171FFF)
        (:code-hdr-bg    #x1B2430FF)
        (:code-border    #x2C394AFF)
        (:diff-add-bg    #x123022FF)
        (:diff-add-fg    #x4ADE80FF)
        (:diff-del-bg    #x35171EFF)
        (:diff-del-fg    #xF87171FF)
        (:diff-hunk-bg   #x13273BFF)
        (:diff-hunk-fg   #x38BDF8FF)
        (:cp-rule        #x2F3B4BFF)
        (:cp-pill-bg     #x202935FF)
        (:cp-fg          #x94A3B8FF)
        (:rail-bg        #x131920FF)
        (:rail-border    #x273241FF)
        (:rail-thumb     #x384A60FF)
        (:rail-prompt    #xF59E0BFF)
        (:rail-error     #xEF4444FF)
        (:prompt-bg      #x2E1A20FF)
        (:prompt-border  #xEF4444FF)
        (:prompt-accent  #xF59E0BFF)
        (:pill-bg        #x232E3CFF)
        (:pill-border    #x344356FF)
        (:inline-code-bg #x121923FF)
        (:inline-code-border #x2C3A4DFF)
        (:inline-code-fg #x7DD3FCFF)
        (:italic-fg      #xCBD5E1FF)
        (:link-fg        #x60A5FAFF)
        (:strike-fg      #x64748BFF)
        (:quote-bg       #x161E28FF)
        (:quote-bar      #x4B6280FF)
        (:quote-fg       #x94A3B8FF)
        (:table-hdr-bg   #x16202CFF)
        (:table-row-alt  #x18212BFF)
        (:table-border   #x2D3B4EFF)
        (:h1-fg          #xF8FAFCFF)
        (:h1-rule        #x334155FF)
        (:h2-fg          #x7DD3FCFF)
        (:h3-fg          #x93C5FDFF)
        (:checkbox-done  #x4ADE80FF)
        (:composer-ph    #x64748BFF)
        (:think-bg       #x1C192BFF)
        (:think-hover    #x25213BFF)
        (:think-drawer-bg #x161322FF)
        (:think-border   #x352E54FF)
        (:think-accent   #x8B5CF6FF)
        (:think-pill-bg  #x2A2347FF)
        (:think-pill-fg  #xC4B5FDFF)
        (:img-bg         #x141A24FF)
        (:img-cap-bg     #x1B2430FF)
        (:img-border     #x2C394AFF)
        (:finder-bg      #x141B24FF)
        (:finder-border  #x3B4C63FF)
        (:finder-sel-bg  #x1E334EFF)
        (:finder-hover-bg #x1C2634FF)
        (:finder-accent  #x3B82F6FF)
        (otherwise       (theme-well-base theme)))))

(defun %chat-copy-to-clipboard (text)
  "Copy TEXT to the active desktop compositor clipboard (best-effort)."
  (when (and (stringp text) (plusp (length text)))
    (let* ((session (and (boundp 'generix.session:*active-session*)
                         (symbol-value 'generix.session:*active-session*)))
           (eng (and session (fboundp 'generix.session:session-engine)
                     (ignore-errors (funcall 'generix.session:session-engine session)))))
      (generix.hal:copy-clipboard-text (and eng (generix.tier1:engine-backend eng)) text))))

(defun %chat-open-image-path (path)
  "Honor a custom file hook, otherwise keep binary image cards out of the text editor."
  (when (and (stringp path) (plusp (length path))
             (not (and (>= (length path) 7) (string-equal "http://" path :end2 7)))
             (not (and (>= (length path) 8) (string-equal "https://" path :end2 8))))
    (cond
      ((and *side2-open-file-fn* (not (eq *side2-open-file-fn* 'default-side2-open-file)))
       (funcall *side2-open-file-fn* path 1 0))
      (t
       (let* ((pkg (find-package :generix.image-studio))
              (fn (and pkg (find-symbol "VIEW-IMAGE" pkg))))
         (when (and fn (fboundp fn))
           (ignore-errors (funcall fn path))))))))

;;; ---------------------------------------------------------------------------
;;; 1b. Pure-CL Base64 Decoder, Bounded Image Cache & chat-inline-image (0 B render)
;;; ---------------------------------------------------------------------------

(defparameter *chat-image-max-w* 440
  "Maximum logical pixel width for inline chat image cards.")
(defparameter *chat-image-max-h* 240
  "Maximum logical pixel height for inline chat image cards.")
(defparameter *chat-image-cache-max* 24
  "Maximum number of decoded scaled images retained in *CHAT-IMAGE-CACHE*.")

(defvar *chat-image-cache* (make-hash-table :test #'equal)
  "Bounded cache mapping image key -> (%CHAT-CACHED-IMAGE struct).")
(defvar *chat-image-cache-order* nil
  "FIFO/LRU key list bounding *CHAT-IMAGE-CACHE* to *CHAT-IMAGE-CACHE-MAX* entries.")
(defvar *chat-base-dir* ""
  "Terminal working directory captured when constructing chat widgets.")
(defvar *chat-remote-image-inflight* (make-hash-table :test #'equal)
  "Maps (:REMOTE daemon-id path) -> list of (WIDGET . LABEL) awaiting ImageFetch reply.")

(defstruct (%chat-cached-image (:conc-name cimg-))
  (orig-w 0 :type fixnum)
  (orig-h 0 :type fixnum)
  (disp-w 0 :type fixnum)
  (disp-h 0 :type fixnum)
  (pixels #() :type (simple-array (unsigned-byte 32) (*))))

(defvar *b64-decode-table*
  (let ((tbl (make-array 256 :element-type '(signed-byte 8) :initial-element -1)))
    ;; A-Z -> 0..25
    (loop for c from (char-code #\A) to (char-code #\Z) for v from 0 do (setf (aref tbl c) v))
    ;; a-z -> 26..51
    (loop for c from (char-code #\a) to (char-code #\z) for v from 26 do (setf (aref tbl c) v))
    ;; 0-9 -> 52..61
    (loop for c from (char-code #\0) to (char-code #\9) for v from 52 do (setf (aref tbl c) v))
    ;; standard + / and URL-safe - _
    (setf (aref tbl (char-code #\+)) 62
          (aref tbl (char-code #\-)) 62
          (aref tbl (char-code #\/)) 63
          (aref tbl (char-code #\_)) 63
          ;; whitespace -> -2, padding '=' -> -3
          (aref tbl (char-code #\Space)) -2
          (aref tbl (char-code #\Tab)) -2
          (aref tbl (char-code #\Newline)) -2
          (aref tbl (char-code #\Return)) -2
          (aref tbl (char-code #\=)) -3)
    tbl)
  "256-entry lookup table for fast pure-CL base64 decoding.")

(defun %decode-base64-octets (str)
  "Decode base64 (standard or URL-safe, whitespace-tolerant) string STR into (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*))."
  (unless (stringp str)
    (error "Base64 input must be a string"))
  (let* ((len (length str))
         (tbl *b64-decode-table*)
         (max-out (max 0 (* 3 (ceiling len 4))))
         (out (make-array max-out :element-type '(unsigned-byte 8)))
         (opos 0)
         (acc 0)
         (qcount 0)
         (pad-seen nil))
    (declare (type (simple-array (signed-byte 8) (256)) tbl)
             (type (simple-array (unsigned-byte 8) (*)) out)
             (type fixnum len max-out opos acc qcount))
    (dotimes (i len)
      (let ((code (char-code (char str i))))
        (when (>= code 256)
          (error "Invalid base64 character code ~D" code))
        (let ((v (aref tbl code)))
          (declare (type (signed-byte 8) v))
          (cond
            ((>= v 0)
             (when pad-seen (error "Unexpected data after base64 padding"))
             (setf acc (logior (ash acc 6) v))
             (incf qcount)
             (when (= qcount 4)
               (setf (aref out opos)       (logand #xFF (ash acc -16))
                     (aref out (+ opos 1)) (logand #xFF (ash acc -8))
                     (aref out (+ opos 2)) (logand #xFF acc))
               (incf opos 3)
               (setf acc 0 qcount 0)))
            ((= v -2) nil) ; whitespace
            ((= v -3) (setf pad-seen t)) ; '='
            (t (error "Invalid base64 character ~S" (char str i)))))))
    (case qcount
      (0 nil)
      (1 (error "Truncated base64 quantum"))
      (2
       (setf (aref out opos) (logand #xFF (ash acc -4)))
       (incf opos 1))
      (3
       (setf (aref out opos)       (logand #xFF (ash acc -10))
             (aref out (+ opos 1)) (logand #xFF (ash acc -2)))
       (incf opos 2)))
    (if (= opos max-out)
        out
        (let ((trimmed (make-array opos :element-type '(unsigned-byte 8))))
          (replace trimmed out :end1 opos :end2 opos)
          trimmed))))

(defun %b64-fingerprint (data)
  "Fast O(1) sampled hash of base64 string DATA for cache keys."
  (let* ((n (length data))
         (h 5381))
    (flet ((feed (a b)
             (loop for i from a below (min n b) do
               (setf h (logand #xFFFFFFFF (+ (* h 33) (char-code (char data i))))))))
      (if (<= n 1024)
          (feed 0 n)
          (progn
            (feed 0 256)
            (feed (floor n 2) (+ (floor n 2) 256))
            (feed (- n 256) n))))
    h))

(defun %fit-image-dimensions (orig-w orig-h &optional (max-w *chat-image-max-w*) (max-h *chat-image-max-h*))
  "Fit ORIG-W x ORIG-H within MAX-W x MAX-H preserving exact aspect ratio without upscaling."
  (cond
    ((or (<= orig-w 0) (<= orig-h 0)) (values 1 1))
    ((and (<= orig-w max-w) (<= orig-h max-h)) (values orig-w orig-h))
    (t
     (let* ((sx (/ (float max-w 1.0d0) (float orig-w 1.0d0)))
            (sy (/ (float max-h 1.0d0) (float orig-h 1.0d0)))
            (sc (min sx sy)))
       (values (max 1 (min max-w (round (* orig-w sc))))
               (max 1 (min max-h (round (* orig-h sc)))))))))

(defun %build-cached-image-pixels (img)
  "Convert GENERIX-IMAGE IMG into a scaled premultiplied ARGB32/BGRA32 %CHAT-CACHED-IMAGE."
  (let* ((sw (the fixnum (generix.image:image-width img)))
         (sh (the fixnum (generix.image:image-height img)))
         (src (the (simple-array (unsigned-byte 8) (*)) (generix.image:image-rgba img))))
    (multiple-value-bind (dw dh) (%fit-image-dimensions sw sh)
      (let ((pixels (make-array (* dw dh) :element-type '(unsigned-byte 32))))
        (declare (type fixnum sw sh dw dh)
                 (type (simple-array (unsigned-byte 32) (*)) pixels))
        (dotimes (dy dh)
          (let* ((sy (min (1- sh) (the fixnum (floor (* dy sh) dh))))
                 (srow (* sy sw))
                 (drow (* dy dw))
                 (ck-y (logand (ash dy -3) 1)))
            (dotimes (dx dw)
              (let* ((sx (min (1- sw) (the fixnum (floor (* dx sw) dw))))
                     (soff (* 4 (+ srow sx)))
                     (r (aref src soff))
                     (g (aref src (+ soff 1)))
                     (b (aref src (+ soff 2)))
                     (a (aref src (+ soff 3))))
                (setf (aref pixels (+ drow dx))
                      (if (= a 255)
                          (logior #xFF000000 (ash r 16) (ash g 8) b)
                          (let* ((dark-p (zerop (logxor ck-y (logand (ash dx -3) 1))))
                                 (br (if dark-p 26 36))
                                 (bg (if dark-p 32 44))
                                 (bb (if dark-p 43 58))
                                 (inv (- 255 a))
                                 (or-v (ash (+ (* r a) (* br inv) 127) -8))
                                 (og-v (ash (+ (* g a) (* bg inv) 127) -8))
                                 (ob-v (ash (+ (* b a) (* bb inv) 127) -8)))
                            (logior #xFF000000 (ash or-v 16) (ash og-v 8) ob-v))))))))
        (make-%chat-cached-image :orig-w sw :orig-h sh :disp-w dw :disp-h dh :pixels pixels)))))

(defun %decode-image-octets (bytes)
  "Decode raw PNG, BMP, or PPM octets into a GENERIX-IMAGE, or NIL."
  (when (and (typep bytes '(simple-array (unsigned-byte 8) (*)))
             (plusp (length bytes)))
    (let ((n (length bytes)))
      (cond
        ((and (>= n 8) (null (mismatch bytes #(137 80 78 71 13 10 26 10) :end1 8)))
         (generix.image:decode-png-octets bytes))
        ((and (>= n 2) (= (aref bytes 0) 66) (= (aref bytes 1) 77))
         (generix.image:decode-bmp-octets bytes))
        ((and (>= n 2) (= (aref bytes 0) 80) (member (aref bytes 1) '(53 54)))
         (generix.image:decode-ppm-octets bytes))
        (t nil)))))

(defun %cache-chat-image-entry (key entry)
  (when (and key entry)
    (unless (gethash key *chat-image-cache*)
      (loop while (>= (hash-table-count *chat-image-cache*) *chat-image-cache-max*)
            for evict = (pop *chat-image-cache-order*)
            while evict do (remhash evict *chat-image-cache*))
      (setf *chat-image-cache-order* (nconc *chat-image-cache-order* (list key))))
    (setf (gethash key *chat-image-cache*) entry)))

(defun %decode-image-spec-raw (spec)
  "Safely decode image SPEC plist into a GENERIX-IMAGE, returning NIL on any error."
  (handler-case
      (let ((kind (getf spec :kind)))
        (case kind
          (:path
           (let ((p (getf spec :path)))
             (when (and (stringp p) (plusp (length p))
                        (not (and (>= (length p) 7) (string-equal "http://" p :end2 7)))
                        (not (and (>= (length p) 8) (string-equal "https://" p :end2 8)))
                        (probe-file p))
               (generix.image:load-image-file p))))
          (:base64
           (let ((data (getf spec :data)))
             (when (and (stringp data) (plusp (length data)))
               (%decode-image-octets (%decode-base64-octets data)))))
          (otherwise nil)))
    (error () nil)))

(defun %load-cached-chat-image (spec)
  "Decode and cache SPEC in *CHAT-IMAGE-CACHE* (bounded to *CHAT-IMAGE-CACHE-MAX* entries).
Returns a %CHAT-CACHED-IMAGE or NIL."
  (let* ((kind (getf spec :kind))
         (key (case kind
                (:path
                 (let ((p (getf spec :path)))
                   (when (stringp p)
                     (let ((mtime (and (not (and (>= (length p) 7) (string-equal "http://" p :end2 7)))
                                       (not (and (>= (length p) 8) (string-equal "https://" p :end2 8)))
                                       (ignore-errors (file-write-date p)))))
                       (when mtime (list :path p mtime))))))
                (:base64
                 (let ((data (getf spec :data)))
                   (when (stringp data)
                     (list :base64 (or (getf spec :mime) "image/png")
                           (length data) (%b64-fingerprint data)))))
                (otherwise nil))))
    (when key
      (multiple-value-bind (cached found) (gethash key *chat-image-cache*)
        (when found
          (return-from %load-cached-chat-image cached)))
      (let* ((img (%decode-image-spec-raw spec))
             (entry (when img (%build-cached-image-pixels img))))
        (when entry
          (%cache-chat-image-entry key entry))
        entry))))

(defun %blit-cached-bgra32 (canvas pixels src-w src-h rx ry rw rh)
  "Blit premultiplied ARGB32/BGRA32 PIXELS (SRC-W x SRC-H) onto CANVAS at logical rect (RX, RY, RW, RH),
intersected with CANVAS's active physical clip bounds (0 B GC)."
  (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
           (type fixnum src-w src-h rx ry rw rh)
           (optimize (speed 3) (safety 1)))
  (let* ((dst (canvas-sap canvas))
         (sfp (canvas-scale-fp canvas))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (cw (the fixnum (canvas-pixel-width canvas)))
         (ch (the fixnum (canvas-pixel-height canvas)))
         (prx (if hi-p (canvas-scale-px rx sfp) rx))
         (pry (if hi-p (canvas-scale-px ry sfp) ry))
         (prx1 (if hi-p (canvas-scale-px (the fixnum (+ rx rw)) sfp) (the fixnum (+ rx rw))))
         (pry1 (if hi-p (canvas-scale-px (the fixnum (+ ry rh)) sfp) (the fixnum (+ ry rh))))
         (prw (the fixnum (- prx1 prx)))
         (prh (the fixnum (- pry1 pry))))
    (declare (type (unsigned-byte 32) sfp)
             (type fixnum cw ch prx pry prx1 pry1 prw prh))
    (multiple-value-bind (cleft ctop cright cbottom)
        (generix.canvas::%physical-clip-bounds canvas)
      (declare (type fixnum cleft ctop cright cbottom))
      (let ((x0 (max 0 cleft prx))
            (y0 (max 0 ctop pry))
            (x1 (min cw cright prx1))
            (y1 (min ch cbottom pry1)))
        (declare (type fixnum x0 y0 x1 y1))
        (when (and (< x0 x1) (< y0 y1) (plusp prw) (plusp prh) (plusp src-w) (plusp src-h))
          (let ((dl (generix.canvas::%canvas-gpu-dl canvas)))
            (when (and dl generix.canvas::*gpu-ui-blit-hook*)
              (funcall (the function generix.canvas::*gpu-ui-blit-hook*)
                       dl pixels t src-w src-h prx pry prw prh x0 y0 x1 y1 255 nil)
              (return-from %blit-cached-bgra32 nil)))
          (if (and (= prw src-w) (= prh src-h))
              (loop for py fixnum from y0 below y1
                    for sy fixnum = (the fixnum (- py pry))
                    for srow fixnum = (the fixnum (* sy src-w))
                    for drow fixnum = (the fixnum (* py cw)) do
                      (loop for px fixnum from x0 below x1
                            for sx fixnum = (the fixnum (- px prx))
                            for doff fixnum = (the fixnum (ash (the fixnum (+ drow px)) 2)) do
                              (setf (sb-sys:sap-ref-32 dst doff)
                                    (aref pixels (the fixnum (+ srow sx))))))
              (loop for py fixnum from y0 below y1
                    for sy fixnum = (min (1- src-h) (the fixnum (floor (the fixnum (* (- py pry) src-h)) prh)))
                    for srow fixnum = (the fixnum (* sy src-w))
                    for drow fixnum = (the fixnum (* py cw)) do
                      (loop for px fixnum from x0 below x1
                            for sx fixnum = (min (1- src-w) (the fixnum (floor (the fixnum (* (- px prx) src-w)) prw)))
                            for doff fixnum = (the fixnum (ash (the fixnum (+ drow px)) 2)) do
                              (setf (sb-sys:sap-ref-32 dst doff)
                                    (aref pixels (the fixnum (+ srow sx))))))))))))

(defun %image-display-label (spec)
  (let ((alt (getf spec :alt))
        (path (getf spec :path))
        (mime (getf spec :mime)))
    (cond
      ((and (stringp alt) (plusp (length (%trim-ws alt)))) (%trim-ws alt))
      ((and (stringp path) (plusp (length path)))
       (let ((slash (position #\/ path :from-end t)))
         (if (and slash (< (1+ slash) (length path)))
             (subseq path (1+ slash))
             path)))
      ((and (stringp mime) (plusp (length mime))) mime)
      (t "image"))))

(defclass chat-inline-image (ui-node)
  ((spec        :initarg :spec        :initform nil :reader inline-image-spec)
   (local-path  :initarg :local-path  :initform nil :reader inline-image-path)
   (cached      :initarg :cached      :initform nil :accessor inline-image-cached)
   (caption     :initarg :caption     :initform ""  :accessor inline-image-caption)
   (placeholder :initarg :placeholder :initform ""  :accessor inline-image-placeholder))
  (:default-initargs :min-w 80 :min-h 30)
  (:documentation "Retained inline chat image card with cached scaled BGRA32 buffer (0 B render)."))

(defun chat-inline-image-loaded-p (widget)
  "True when CHAT-INLINE-IMAGE WIDGET successfully decoded its image."
  (and (typep widget 'chat-inline-image)
       (not (null (inline-image-cached widget)))))

(defun chat-inline-image-dimensions (widget)
  "Return (VALUES orig-w orig-h disp-w disp-h) for a loaded CHAT-INLINE-IMAGE, or (VALUES NIL NIL)."
  (let ((c (and (typep widget 'chat-inline-image) (inline-image-cached widget))))
    (if c
        (values (cimg-orig-w c) (cimg-orig-h c) (cimg-disp-w c) (cimg-disp-h c))
        (values nil nil))))

(defun %invalidate-inline-image-widget (widget)
  (let ((root (ui-root-of widget)))
    (if root
        (ui-invalidate root :layout t)
        (ui-invalidate widget :layout t))))

(defun %request-remote-chat-image (widget daemon path cwd lbl)
  "Fetch PATH over side2d Protocol Rev 6 ImageFetch and update WIDGET in place."
  (let* ((key (list :remote (side2-daemon-id daemon) path))
         (waiting (gethash key *chat-remote-image-inflight*)))
    (setf (gethash key *chat-remote-image-inflight*)
          (cons (cons widget lbl) waiting))
    (unless waiting
      (side2-fetch-image
       daemon path :cwd (or cwd "")
       :continuation
       (lambda (ev)
         (let* ((waiters (gethash key *chat-remote-image-inflight*))
                (entry (when (eq (getf ev :kind) :image-data)
                         (let ((img (ignore-errors (%decode-image-octets (getf ev :octets)))))
                           (when img (%build-cached-image-pixels img))))))
           (remhash key *chat-remote-image-inflight*)
           (when entry
             (%cache-chat-image-entry key entry))
           (dolist (pair waiters)
             (let ((w (car pair))
                   (wlbl (cdr pair)))
               (if entry
                   (setf (inline-image-cached w) entry
                         (inline-image-caption w)
                         (format nil "~A · ~Dx~D" wlbl (cimg-orig-w entry) (cimg-orig-h entry))
                         (inline-image-placeholder w) "")
                   (setf (inline-image-placeholder w)
                         (format nil "[Image: ~A — unavailable]" wlbl)))
               (%invalidate-inline-image-widget w)))))))))

(defun make-chat-inline-image (spec &key (daemon *chat-source-daemon*)
                                      (cwd *chat-base-dir*))
  "Construct a CHAT-INLINE-IMAGE widget from SPEC (:kind :path|:base64 ...).
When a :path image is absent locally and DAEMON supports Protocol Rev 6 ImageFetch,
fetches it asynchronously from DAEMON and updates the widget in place."
  (let* ((cached (%load-cached-chat-image spec))
         (lbl (display-text (%image-display-label spec) 48))
         (path (when (eq (getf spec :kind) :path)
                 (let ((p (getf spec :path)))
                   (when (and (stringp p) (plusp (length p))
                              (not (and (>= (length p) 7) (string-equal "http://" p :end2 7)))
                              (not (and (>= (length p) 8) (string-equal "https://" p :end2 8))))
                     p))))
         (remote-p nil))
    (when (and (null cached) path daemon (side2-image-fetch-available-p daemon))
      (let ((rcached (gethash (list :remote (side2-daemon-id daemon) path) *chat-image-cache*)))
        (if rcached
            (setf cached rcached)
            (setf remote-p t))))
    (let* ((caption (if cached
                        (format nil "~A · ~Dx~D" lbl (cimg-orig-w cached) (cimg-orig-h cached))
                        ""))
           (placeholder (cond (cached "")
                              (remote-p (format nil "[Loading remote image: ~A...]" lbl))
                              (t (format nil "[Image: ~A — unavailable]" lbl))))
           (widget (make-instance 'chat-inline-image
                                  :spec spec
                                  :local-path path
                                  :cached cached
                                  :caption caption
                                  :placeholder placeholder)))
      (when remote-p
        (%request-remote-chat-image widget daemon path cwd lbl))
      widget)))

(defmethod ui-pointer-action ((n chat-inline-image) (button (eql 272)))
  (when (and (inline-image-path n) (chat-inline-image-loaded-p n))
    (values :open "Open image")))

(defmethod ui-measure ((n chat-inline-image) w h)
  (declare (ignore h))
  (let ((c (inline-image-cached n)))
    (if (null c)
        (values (min (if (and (integerp w) (> w 80)) w 360) 360) 30)
        (let* ((dw (cimg-disp-w c))
               (dh (cimg-disp-h c))
               (max-w (if (and (integerp w) (> w 40)) (- w 8) *chat-image-max-w*))
               (fit-w (min dw max-w))
               (fit-h (if (< fit-w dw) (max 1 (round (* dh fit-w) (max 1 dw))) dh)))
          (values (max 120 (+ fit-w 8)) (+ fit-h 8 20))))))

(defmethod ui-handle-pointer ((n chat-inline-image) phase x y button mods)
  (declare (ignore x y mods))
  (when (and (eq phase :press) (= button 272) (inline-image-path n))
    (play-sound :click)
    (%chat-open-image-path (inline-image-path n))
    t))

(defmethod ui-render ((n chat-inline-image) c theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (cached (inline-image-cached n)))
    (if (null cached)
        (let ((ty (+ y (max 2 (floor (- h generix.canvas:*ui-font-size*) 2)))))
          (canvas-fill-rect c x y w h (%chat-color theme :code-bg))
          (canvas-stroke-rect c x y w h 1 (%chat-color theme :img-border))
          (with-widget-clip (c (+ x 6) y (max 0 (- w 12)) h)
            (canvas-draw-text c (inline-image-placeholder n) (+ x 8) ty
                              (theme-muted-fg theme) :font :ui-small)))
        (let* ((dw (cimg-disp-w cached))
               (dh (cimg-disp-h cached))
               (avail-w (max 16 (- w 8)))
               (avail-h (max 16 (- h 28)))
               (draw-w (min dw avail-w))
               (draw-h (min dh avail-h))
               (card-w (min w (max 120 (+ draw-w 8))))
               (card-h (min h (+ draw-h 8 20)))
               (img-x (+ x 4))
               (img-y (+ y 4))
               (cap-y (+ y card-h -20))
               (cap-ty (+ cap-y (max 2 (floor (- 20 generix.canvas:*ui-font-size*) 2)))))
          ;; Dark backdrop behind image (great for transparent PNGs)
          (canvas-fill-rect c x y card-w card-h (%chat-color theme :img-bg))
          ;; Direct 0-B BGRA32 blit into canvas
          (%blit-cached-bgra32 c (cimg-pixels cached) dw dh img-x img-y draw-w draw-h)
          ;; Bottom caption bar
          (canvas-fill-rect c (+ x 1) cap-y (max 0 (- card-w 2)) 19 (%chat-color theme :img-cap-bg))
          (with-widget-clip (c (+ x 6) cap-y (max 0 (- card-w 12)) 19)
            (canvas-draw-text c (inline-image-caption n) (+ x 6) cap-ty
                              (theme-muted-fg theme) :font :ui-small))
          ;; Crisp 1 px outer border
          (canvas-stroke-rect c x y card-w card-h 1 (%chat-color theme :img-border))))))

;;; ---------------------------------------------------------------------------
;;; 2. Contextual Moshi Chat Header
;;; ---------------------------------------------------------------------------

(defclass chat-session-pill (ui-node)
  ((terminal :initform nil :accessor pill-terminal)
   (title    :initform "Chat" :accessor pill-title)
   (meta     :initform "" :accessor pill-meta)
   (turns    :initform "" :accessor pill-turns)
   (title-w  :initform 32 :accessor pill-title-w)
   (meta-w   :initform 0 :accessor pill-meta-w)
   (turns-w  :initform 0 :accessor pill-turns-w)
   (cached-h :initform 24 :accessor pill-cached-h))
  (:default-initargs :weight 1 :min-w 80 :min-h 24)
  (:documentation "0-B live session header showing colored status glyph, display name, model pill, and turn count."))

(defmethod ui-measure ((n chat-session-pill) w h)
  (declare (ignore w h))
  (let ((ch (max 24 (ui-control-height))))
    (setf (pill-cached-h n) ch)
    (values (max 80 (ui-min-w n)) ch)))

(defmethod ui-render ((n chat-session-pill) c theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (term (pill-terminal n))
         (dot (when term (side2-node-status-dot term)))
         (glyph (when dot (side2-status-glyph dot)))
         (title (pill-title n))
         (meta (pill-meta n))
         (turns (pill-turns n))
         (cx (+ x 6))
         (ty (+ y (max 2 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2))))
         (small-ty (+ y (max 2 (floor (- h generix.canvas:*ui-font-size*) 2)))))
    (with-widget-clip (c x y w h)
      (when glyph
        (canvas-draw-text c glyph cx ty (%dot-color dot theme nil) :font :mono-small)
        (incf cx 16))
      (when (plusp (length title))
        (canvas-draw-text c title cx ty (theme-well-fg theme) :font :ui-bold)
        (incf cx (+ (pill-title-w n) 8)))
      (when (and (plusp (length meta)) (< cx (+ x w -24)))
        (let* ((pw (+ (pill-meta-w n) 12))
               (ph (max 16 (- h 6)))
               (py (+ y (floor (- h ph) 2))))
          (canvas-fill-rect c cx py pw ph (%chat-color theme :pill-bg))
          (canvas-stroke-rect c cx py pw ph 1 (%chat-color theme :pill-border))
          (canvas-draw-text c meta (+ cx 6) small-ty (theme-muted-fg theme) :font :ui-small)
          (incf cx (+ pw 6))))
      (when (and (plusp (length turns)) (< cx (+ x w -16)))
        (let* ((pw (+ (pill-turns-w n) 10))
               (ph (max 16 (- h 6)))
               (py (+ y (floor (- h ph) 2))))
          (canvas-fill-rect c cx py pw ph (%chat-color theme :pill-bg))
          (canvas-draw-text c turns (+ cx 5) small-ty (theme-warn-fg theme) :font :ui-small))))))

(defclass chat-header-bar (ui-vstack) ()
  (:default-initargs :padding 4 :gap 2)
  (:documentation "Contextual Moshi header bar at the top of :CHAT-PANE."))

(defmethod ui-render :around ((node chat-header-bar) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((node chat-header-bar) c theme root)
  (let ((x (ui-draw-x node root))
        (y (ui-draw-y node root))
        (w (ui-w node))
        (h (ui-h node)))
    (canvas-fill-rect c x y w h (%chat-color theme :header-bg))
    (canvas-fill-rect c x (+ y h -1) w 1 (%chat-color theme :header-border))))

;;; ---------------------------------------------------------------------------
;;; 3. Fenced Code Block & Inline Mini-Diff Widgets (0 B render)
;;; ---------------------------------------------------------------------------

(defun %classify-code-line (line diff-mode-p)
  "Classify one code line for diff syntax coloring."
  (let ((len (length line)))
    (cond
      ((and (>= len 2) (eql 0 (search "@@" line))) :hunk)
      ((and diff-mode-p (>= len 1) (char= #\+ (char line 0))
            (not (and (>= len 3) (eql 0 (search "+++" line)))))
       :add)
      ((and diff-mode-p (>= len 1) (char= #\- (char line 0))
            (not (and (>= len 3) (eql 0 (search "---" line)))))
       :del)
      (t :normal))))

(defclass chat-code-body (ui-node)
  ((lines     :initarg :lines :initform #() :reader code-body-lines)
   (line-h    :initform 16 :accessor code-body-line-h)
   (cached-gen :initform nil :accessor code-body-cached-gen))
  (:default-initargs :min-w 80 :min-h 20)
  (:documentation "Monospace code/diff/output body with automatic diff row highlighting (0 B render)."))

(defun %ensure-code-body-metrics (node)
  (let ((gen (theme-generation)))
    (unless (eql gen (code-body-cached-gen node))
      (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font :mono-small)
        (declare (ignore _cw _asc))
        (setf (code-body-line-h node) (max 14 (+ ch 2))
              (code-body-cached-gen node) gen)))))

(defmethod ui-measure ((n chat-code-body) w h)
  (declare (ignore w h))
  (%ensure-code-body-metrics n)
  (let* ((count (max 1 (length (code-body-lines n))))
         (lh (code-body-line-h n)))
    (values (max 80 (ui-min-w n)) (+ 8 (* count lh)))))

(defmethod ui-render ((n chat-code-body) c theme root)
  (%ensure-code-body-metrics n)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (lh (code-body-line-h n))
         (lines (code-body-lines n))
         (count (length lines))
         (well-fg (theme-well-fg theme))
         (muted-fg (theme-muted-fg theme)))
    (canvas-fill-rect c x y w h (%chat-color theme :code-bg))
    (with-widget-clip (c x y w h)
      (dotimes (i count)
        (let* ((ly (+ y 4 (* i lh)))
               (pair (svref lines i))
               (kind (car pair))
               (txt (cdr pair)))
          (when (>= ly (+ y h)) (return))
          (case kind
            (:add
             (canvas-fill-rect c x ly w lh (%chat-color theme :diff-add-bg))
             (canvas-draw-text c txt (+ x 6) (+ ly 1) (%chat-color theme :diff-add-fg) :font :mono-small))
            (:del
             (canvas-fill-rect c x ly w lh (%chat-color theme :diff-del-bg))
             (canvas-draw-text c txt (+ x 6) (+ ly 1) (%chat-color theme :diff-del-fg) :font :mono-small))
            (:hunk
             (canvas-fill-rect c x ly w lh (%chat-color theme :diff-hunk-bg))
             (canvas-draw-text c txt (+ x 6) (+ ly 1) (%chat-color theme :diff-hunk-fg) :font :mono-small))
            (:ctx
             (canvas-draw-text c txt (+ x 6) (+ ly 1) muted-fg :font :mono-small))
            (otherwise
             (canvas-draw-text c txt (+ x 6) (+ ly 1) well-fg :font :mono-small))))))))

(defclass chat-code-block (ui-vstack)
  ((lang     :initarg :lang :initform "CODE" :reader code-block-lang)
   (raw-code :initarg :raw-code :initform "" :reader code-block-raw))
  (:default-initargs :padding 1 :gap 0)
  (:documentation "Sunken dark terminal code well with language header pill, diff coloring, and COPY button."))

(defmethod ui-render :around ((n chat-code-block) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n chat-code-block) c theme root)
  (let ((x (ui-draw-x n root))
        (y (ui-draw-y n root))
        (w (ui-w n))
        (h (ui-h n)))
    (canvas-fill-rect c x y w h (%chat-color theme :code-hdr-bg))
    (canvas-stroke-rect c x y w h 1 (%chat-color theme :code-border))))

(defun %build-chat-code-block (lang-raw raw-lines)
  "Construct a CHAT-CODE-BLOCK widget from LANG-RAW and RAW-LINES list."
  (let* ((trimmed-lang (%trim-ws (or lang-raw "")))
         (lang (if (plusp (length trimmed-lang))
                   (string-upcase (display-text trimmed-lang 16))
                   "CODE"))
         (diff-lang-p (or (string-equal lang "DIFF") (string-equal lang "PATCH")))
         (looks-diff-p (or diff-lang-p
                           (and (some (lambda (l) (and (> (length l) 1) (char= #\+ (char l 0)))) raw-lines)
                                (some (lambda (l) (and (> (length l) 1) (char= #\- (char l 0)))) raw-lines))))
         (total (length raw-lines))
         (limit 24)
         (shown-count (min total limit))
         (extra (max 0 (- total limit)))
         (vec (make-array (+ shown-count (if (plusp extra) 1 0))))
         (raw-str (format nil "~{~A~^~%~}" raw-lines)))
    (loop for ln in raw-lines
          for i from 0 below shown-count
          for clean = (display-text (string-right-trim '(#\Return) ln) 140)
          do (setf (svref vec i) (cons (%classify-code-line clean looks-diff-p) clean)))
    (when (plusp extra)
      (setf (svref vec shown-count)
            (cons :ctx (format nil "... (+~D more line~:P)" extra))))
    (let* ((copy-btn nil)
           (lbl (make-instance 'ui-label :text lang :font :ui-small :color-role :kw :weight 1 :shrink-p t)))
      (setf copy-btn
            (make-instance 'ui-button :label "COPY" :font :ui-small
                           :action (lambda (node)
                                     (declare (ignore node))
                                     (set-text copy-btn (if (%chat-copy-to-clipboard raw-str)
                                                            "COPIED" "COPY FAILED")))))
      (make-instance 'chat-code-block
                     :lang lang :raw-code raw-str
                     :children
                     (list (make-instance 'ui-hstack :padding 2 :gap 4
                                          :children (list lbl copy-btn))
                           (make-instance 'chat-code-body :lines vec))))))

(defun %build-mini-diff-widget (diff-pairs)
  "Build a sunken inline mini-diff CHAT-CODE-BODY from (KIND . TEXT) pairs."
  (when diff-pairs
    (let* ((limit 16)
           (n (min limit (length diff-pairs)))
           (vec (make-array n)))
      (loop for pair in diff-pairs
            for i from 0 below n
            for kind = (car pair)
            for txt = (cdr pair)
            for prefix = (case kind (:del "- ") (:add "+ ") (otherwise "  "))
            do (setf (svref vec i)
                     (cons kind (display-text (concatenate 'string prefix txt) 128))))
      (make-instance 'chat-code-body :lines vec))))

;;; ---------------------------------------------------------------------------
;;; 4. Collapsible Tool Activity Cards (chat-tool-card)
;;; ---------------------------------------------------------------------------

(defun %tool-badge-label (name)
  "Map a raw Antigravity/Claude/Codex tool name to a compact uppercase Moshi badge."
  (let ((low (string-downcase (if (stringp name) name "tool"))))
    (cond
      ((or (search "read" low) (search "view_file" low) (string= low "view")) "READ")
      ((or (search "edit" low) (search "replace" low)) "EDIT")
      ((search "write" low) "WRITE")
      ((or (search "run_command" low) (string= low "bash") (search "shell" low) (search "exec" low)) "RUN")
      ((or (search "grep" low) (search "search" low)) "GREP")
      ((or (search "list" low) (search "find" low) (search "glob" low)) "FIND")
      ((search "web" low) "WEB")
      (t (display-text (string-upcase low) 10)))))

(defun %diff-stat-text (diff-pairs)
  "Return a compact '+A/-D' stat string for DIFF-PAIRS, or empty string."
  (if (null diff-pairs)
      ""
      (let ((adds 0) (dels 0))
        (dolist (p diff-pairs)
          (case (car p)
            (:add (incf adds))
            (:del (incf dels))))
        (if (or (plusp adds) (plusp dels))
            (format nil "+~D/-~D" adds dels)
            ""))))

(defclass chat-tool-header (ui-node)
  ((owner-card  :initarg :owner-card  :reader tool-header-card)
   (badge-text  :initarg :badge-text  :initform "TOOL" :reader tool-header-badge)
   (summary     :initarg :summary     :initform "" :reader tool-header-summary)
   (diff-stat   :initarg :diff-stat   :initform "" :reader tool-header-diff-stat)
   (badge-w     :initform 32          :accessor tool-header-badge-w)
   (dstat-w     :initform 0           :accessor tool-header-dstat-w)
   (cached-gen  :initform nil         :accessor tool-header-cached-gen)
   (status-kind :initarg :status-kind :initform :neutral :accessor tool-header-status-kind)
   (pressed     :initform nil         :accessor tool-header-pressed-p))
  (:default-initargs :focusable-p t :min-w 100 :min-h 26)
  (:documentation "Compact clickable header bar of a CHAT-TOOL-CARD (0 B render)."))

(defun %ensure-tool-header-widths (n)
  (let ((gen (theme-generation)))
    (unless (eql gen (tool-header-cached-gen n))
      (setf (tool-header-badge-w n) (measure-text (tool-header-badge n) :font :ui-small)
            (tool-header-dstat-w n) (if (plusp (length (tool-header-diff-stat n)))
                                        (measure-text (tool-header-diff-stat n) :font :ui-small)
                                        0)
            (tool-header-cached-gen n) gen))))

(defmethod ui-pointer-action ((n chat-tool-header) (button (eql 272)))
  (values :activate "Expand or collapse tool details"))

(defmethod ui-measure ((n chat-tool-header) w h)
  (declare (ignore w h))
  (values (max 100 (ui-min-w n)) (max 26 (ui-control-height))))

(defun %activate-tool-header (n)
  (play-sound :click)
  (toggle-chat-tool-card (tool-header-card n)))

(defmethod ui-handle-pointer ((n chat-tool-header) phase x y button mods)
  (declare (ignore mods))
  (let ((inside (eq n (and (ui-root-of n) (ui-hit-test (ui-root-of n) x y)))))
    (case phase
      (:press
       (when (= button 272)
         (setf (tool-header-pressed-p n) t)
         (ui-invalidate n)
         (values t n)))
      (:motion
       (when (eq n generix.ui::*captured-target*)
         (unless (eq inside (tool-header-pressed-p n))
           (setf (tool-header-pressed-p n) inside)
           (ui-invalidate n))
         t))
      ((:release :cancel)
       (when (or (tool-header-pressed-p n) (eq n generix.ui::*captured-target*))
         (setf (tool-header-pressed-p n) nil)
         (ui-invalidate n)
         (when (and inside (eq phase :release) (= button 272))
           (%activate-tool-header n))
         t)))))

(defmethod ui-handle-key ((n chat-tool-header) kc ks mods state)
  (declare (ignore kc))
  (when (and (= state 1) (zerop mods) (member ks '(#x20 #xff0d)))
    (%activate-tool-header n)
    t))

(defmethod ui-render ((n chat-tool-header) c theme root)
  (%ensure-tool-header-widths n)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (card (tool-header-card n))
         (expanded (chat-tool-card-expanded-p card))
         (hovered (or (eq n (ui-hovered-node root)) (tool-header-pressed-p n)))
         (status (tool-header-status-kind n))
         (bg (%chat-color theme (if hovered :tool-hover :tool-bg)))
         (caret (if expanded "▾" "▸"))
         (sglyph (case status (:error "✗") (:ok "✓") (otherwise "•")))
         (scolor (case status
                   (:error (%chat-color theme :err-accent))
                   (:ok    (%chat-color theme :tool-ok-fg))
                   (otherwise (theme-muted-fg theme))))
         (badge (tool-header-badge n))
         (summary (tool-header-summary n))
         (dstat (tool-header-diff-stat n))
         (ty (+ y (max 2 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2))))
         (small-ty (+ y (max 2 (floor (- h generix.canvas:*ui-font-size*) 2))))
         (cx (+ x 6))
         (right-limit (+ x w -6)))
    (canvas-fill-rect c x y w h bg)
    (with-widget-clip (c x y w h)
      (canvas-draw-text c caret cx ty (theme-muted-fg theme) :font :mono-small)
      (incf cx 13)
      (canvas-draw-text c sglyph cx ty scolor :font :mono-small)
      (incf cx 14)
      ;; Compact bold tool badge pill
      (let* ((bw (+ (tool-header-badge-w n) 10))
             (bh (max 16 (- h 8)))
             (by (+ y (floor (- h bh) 2)))
             (bbg (%chat-color theme (if (eq status :error) :tool-err-bg :tool-badge-bg)))
             (bfg (%chat-color theme (if (eq status :error) :tool-err-fg :tool-badge-fg))))
        (canvas-fill-rect c cx by bw bh bbg)
        (canvas-draw-text c badge (+ cx 5) small-ty bfg :font :ui-small)
        (incf cx (+ bw 8)))
      ;; Right-aligned diff stat pill (+N/-M) if present
      (when (plusp (length dstat))
        (let* ((sw (tool-header-dstat-w n))
               (sx (- right-limit sw 2)))
          (when (> sx (+ cx 24))
            (canvas-draw-text c dstat sx small-ty (%chat-color theme :tool-ok-fg) :font :ui-small)
            (setf right-limit (- sx 8)))))
      ;; Concise target/command summary
      (when (and (plusp (length summary)) (> right-limit cx))
        (with-widget-clip (c cx y (max 0 (- right-limit cx)) h)
          (canvas-draw-text c summary cx ty (theme-well-fg theme) :font :ui))))))

(defclass chat-tool-card (ui-vstack)
  ((message    :initarg :message    :reader tool-card-message)
   (expanded-p :initarg :expanded-p :initform nil :accessor chat-tool-card-expanded-p)
   (error-p    :initarg :error-p    :initform nil :accessor tool-card-error-p)
   (header     :initform nil        :accessor tool-card-header)
   (drawer     :initform nil        :accessor tool-card-drawer))
  (:default-initargs :padding 1 :gap 0)
  (:documentation "Collapsible Moshi tool activity card with mini-diff, args, output, and file jump."))

(defmethod ui-render :around ((n chat-tool-card) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n chat-tool-card) c theme root)
  (let ((x (ui-draw-x n root))
        (y (ui-draw-y n root))
        (w (ui-w n))
        (h (ui-h n)))
    (canvas-fill-rect c x y w h (%chat-color theme :tool-drawer-bg))
    (canvas-stroke-rect c x y w h 1
                        (%chat-color theme (if (tool-card-error-p n) :err-border :tool-border)))
    (when (tool-card-error-p n)
      (canvas-fill-rect c x y 3 h (%chat-color theme :err-accent)))))

(defun toggle-chat-tool-card (card &optional (force-state :toggle))
  "Expand or collapse CHAT-TOOL-CARD CARD. Returns the new expanded state."
  (when (typep card 'chat-tool-card)
    (let* ((next (if (eq force-state :toggle)
                     (not (chat-tool-card-expanded-p card))
                     (not (null force-state))))
           (drawer (tool-card-drawer card)))
      (setf (chat-tool-card-expanded-p card) next)
      (when drawer
        (setf (ui-visible-p drawer) next))
      (ui-invalidate card :layout t)
      (let ((root (ui-root-of card)))
        (when root
          (ui-repair-root root)
          (ui-invalidate root :layout t)))
      next)))

(defun %build-tool-drawer-children (msg)
  "Build the detail drawer children for a CHAT-TOOL-CARD from MSG."
  (let ((kids nil)
        (args (chat-message-tool-args msg))
        (diff (chat-message-tool-diff msg))
        (out (chat-message-tool-output msg))
        (imgs (chat-message-images msg))
        (refs (chat-message-file-refs msg))
        (err-p (chat-message-tool-error-p msg)))
    (when (and (stringp args) (plusp (length args)))
      (push (make-instance 'ui-wrapped-label :text args :font :mono-small :color-role :muted)
            kids))
    (when diff
      (let ((diff-w (%build-mini-diff-widget diff)))
        (when diff-w (push diff-w kids))))
    (when (and (stringp out) (plusp (length out)))
      (let* ((lines (%split-lines-capped out 12 132))
             (vec (make-array (length lines))))
        (loop for ln in lines
              for i from 0
              do (setf (svref vec i) (cons (if err-p :del :normal) ln)))
        (push (make-instance 'chat-code-body :lines vec) kids)))
    (dolist (spec imgs)
      (push (make-chat-inline-image spec) kids))
    (when refs
      (let ((button (%reference-button (first refs) (format nil "OPEN ~A" (display-text (caar refs) 42)))))
        (push (make-instance 'ui-hstack :padding 0 :gap 4 :children (list button)) kids)))
    (when (null kids)
      (push (make-instance 'ui-label :text "No additional tool details recorded."
                           :font :ui-small :color-role :muted)
            kids))
    (nreverse kids)))

(defun %build-chat-tool-card (msg)
  "Construct a collapsed-by-default CHAT-TOOL-CARD for tool CHAT-MESSAGE MSG."
  (let* ((name (or (chat-message-tool-name msg) "tool"))
         (detail (or (chat-message-tool-detail msg) ""))
         (err-p (not (null (chat-message-tool-error-p msg))))
         (has-result (or (and (stringp (chat-message-tool-output msg))
                              (plusp (length (chat-message-tool-output msg))))
                         (not (null (chat-message-tool-diff msg)))
                         (not (null (chat-message-images msg)))))
         (status (cond (err-p :error)
                       (has-result :ok)
                       (t :neutral)))
         (card (make-instance 'chat-tool-card :message msg :expanded-p nil :error-p err-p))
         (hdr (make-instance 'chat-tool-header
                             :owner-card card
                             :badge-text (%tool-badge-label name)
                             :summary (display-text (if (plusp (length detail)) detail name) 78)
                             :diff-stat (%diff-stat-text (chat-message-tool-diff msg))
                             :status-kind status))
         (drawer (make-instance 'ui-vstack :padding 6 :gap 4 :visible-p nil
                                :children (%build-tool-drawer-children msg))))
    (setf (tool-card-header card) hdr
          (tool-card-drawer card) drawer)
    (ui-rebuild-children card (list hdr drawer))
    card))

(defun %chat-app-context (app &optional base-dir)
  "Return the daemon and working directory for transcript links and images."
  (let* ((term (or (chat-watch-terminal app)
                   (let ((tv (widget app :terminal-view))) (and tv (term-terminal tv)))))
         (daemon (or (chat-watch-daemon app)
                     (and term (side2-object-daemon term))))
         (cwd (or base-dir (%terminal-base-dir term) "")))
    (values daemon cwd)))

(defstruct chat-stream-state
  epoch source tail (turns 0)
  (messages (make-hash-table :test #'equal))
  (positions (make-hash-table :test #'eq))
  (widgets (make-hash-table :test #'eq)))

(defun %chat-stream-state (app)
  ;; Seed once for existing views, including those populated before a reload.
  (let ((state (chat-stream-index app)) (messages (chat-messages-data app)))
    (if (and state (eq (chat-stream-state-source state) messages))
        state
        (let* ((new (make-chat-stream-state :source messages :tail (last messages)))
               (box (widget app :chat-messages))
               (cards (and box (ui-children box))))
          (dolist (m messages)
            (when (chat-message-uid m)
              (setf (gethash (chat-message-uid m) (chat-stream-state-messages new)) m))
            (when (eq (chat-message-role m) :user) (incf (chat-stream-state-turns new)))
            (when cards (setf (gethash m (chat-stream-state-widgets new)) (pop cards))))
          (setf (chat-stream-index app) new)))))

(defun refresh-moshi-tool-card-for-message (app msg)
  "Update an existing CHAT-TOOL-CARD in APP when a live tool output/error arrives in a later chunk."
  (multiple-value-bind (*chat-source-daemon* *chat-base-dir*)
      (%chat-app-context app)
    (let ((box (widget app :chat-messages)))
      (when box
        (let ((card (gethash msg (chat-stream-state-widgets (%chat-stream-state app)))))
          (when (typep card 'chat-tool-card)
            (let* ((err-p (not (null (chat-message-tool-error-p msg))))
                   (has-res (or (and (stringp (chat-message-tool-output msg))
                                     (plusp (length (chat-message-tool-output msg))))
                                (not (null (chat-message-tool-diff msg)))
                                (not (null (chat-message-images msg)))))
                   (hdr (tool-card-header card))
                   (drawer (tool-card-drawer card)))
              (setf (tool-card-error-p card) err-p)
              (when hdr
                (setf (tool-header-status-kind hdr)
                      (cond (err-p :error) (has-res :ok) (t :neutral))))
              (when drawer
                (ui-rebuild-children drawer (%build-tool-drawer-children msg)))
              (ui-invalidate card :layout t)
              (when (widget app :chat-minimap)
                (ui-invalidate (widget app :chat-minimap)))))))
      (when (and (activity-overlay-open-p app) (fboundp 'refresh-side2-activity-overlay))
        (funcall 'refresh-side2-activity-overlay app)))))

;;; ---------------------------------------------------------------------------
;;; 5. Visual Message Cards & Checkpoint Divider (0 B render)
;;; ---------------------------------------------------------------------------

(defclass chat-message-card (ui-vstack)
  ((role       :initarg :role       :initform :assistant :reader card-role)
   (error-p    :initarg :error-p    :initform nil        :reader card-error-p)
   (turn-index :initarg :turn-index :initform nil        :reader card-turn-index)
   (model      :initarg :model      :initform nil        :reader card-model))
  (:default-initargs :padding 8 :gap 4)
  (:documentation "Elevated Moshi message card with 3px role accent bar (0 B render)."))

(defmethod ui-render :around ((n chat-message-card) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n chat-message-card) c theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (role (card-role n))
         (err (card-error-p n))
         (bg (cond (err (%chat-color theme :err-bg))
                   ((eq role :user) (%chat-color theme :user-bg))
                   ((eq role :assistant) (%chat-color theme :asst-bg))
                   (t (%chat-color theme :sys-bg))))
         (border (cond (err (%chat-color theme :err-border))
                       ((eq role :user) (%chat-color theme :user-border))
                       ((eq role :assistant) (%chat-color theme :asst-border))
                       (t (%chat-color theme :sys-border))))
         (accent (cond (err (%chat-color theme :err-accent))
                       ((eq role :user) (%chat-color theme :user-accent))
                       ((eq role :assistant) (%chat-color theme :asst-accent))
                       (t (%chat-color theme :sys-accent)))))
    (canvas-fill-rect c x y w h bg)
    (canvas-stroke-rect c x y w h 1 border)
    (canvas-fill-rect c x y 3 h accent)))

(defclass chat-checkpoint-divider (ui-node)
  ((caption    :initarg :caption :initform "Context compacted" :reader checkpoint-caption)
   (cap-w      :initform 96      :accessor checkpoint-cap-w)
   (cached-gen :initform nil     :accessor checkpoint-cached-gen))
  (:default-initargs :min-w 80 :min-h 22)
  (:documentation "Sleek horizontal rule with centered muted pill for context compaction checkpoints (0 B render)."))

(defmethod ui-measure ((n chat-checkpoint-divider) w h)
  (declare (ignore w h))
  (values (max 80 (ui-min-w n)) 22))

(defmethod ui-render ((n chat-checkpoint-divider) c theme root)
  (let ((gen (theme-generation)))
    (unless (eql gen (checkpoint-cached-gen n))
      (setf (checkpoint-cap-w n) (measure-text (checkpoint-caption n) :font :ui-small)
            (checkpoint-cached-gen n) gen)))
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (mid-y (+ y (floor h 2)))
         (cap (checkpoint-caption n))
         (pw (+ (checkpoint-cap-w n) 16))
         (px (+ x (max 4 (floor (- w pw) 2))))
         (py (+ y 2))
         (ph (max 16 (- h 4)))
         (ty (+ y (max 2 (floor (- h generix.canvas:*ui-font-size*) 2)))))
    (canvas-fill-rect c (+ x 6) mid-y (max 0 (- w 12)) 1 (%chat-color theme :cp-rule))
    (canvas-fill-rect c px py pw ph (%chat-color theme :cp-pill-bg))
    (canvas-stroke-rect c px py pw ph 1 (%chat-color theme :cp-rule))
    (canvas-draw-text c cap (+ px 8) ty (%chat-color theme :cp-fg) :font :ui-small)))

;;; Rich Markdown parser & retained rich-text / table / blockquote / hr widgets

(defun %chat-open-url-or-file (target &optional base-dir origin)
  "Resolve and activate a transcript link relative to its original terminal."
  (when (and (stringp target) (plusp (length target)))
    (multiple-value-call #'%open-side2-target (%resolve-side2-link target base-dir origin))))

(defun %linkify-runs (runs base-dir origin)
  "Recognize bare references once when constructing the card, never while rewrapping."
  (let ((result nil))
    (dolist (run runs)
      (destructuring-bind (kind text &optional target) run
        (cond
          (target (push run result))
          ((and (eq kind :code) (find #\Space text) (%link-candidate-p text 0 (length text))
                (%resolve-side2-link text base-dir origin))
           (push (list :code text text) result))
          (t
            (let ((offset 0))
              (%map-side2-links
               (lambda (start end destination line col suffix source)
                 (declare (ignore destination line col suffix source))
                 (when (< offset start)
                   (push (list kind (subseq text offset start)) result))
                 (let ((label (subseq text start end)))
                   (push (list (if (eq kind :code) :code :link) label label) result))
                 (setf offset end))
               text base-dir :origin origin)
              (when (< offset (length text))
                (push (if (zerop offset) run (list kind (subseq text offset))) result)))))))
    (nreverse result)))

(defun %md-word-char-p (ch)
  (and (characterp ch) (or (alphanumericp ch) (char= ch #\_))))

(defun %md-find-closing (text delim start)
  "Find DELIM in TEXT starting at START, ignoring escaped occurrences."
  (let ((dlen (length delim))
        (len (length text)))
    (loop for i from start to (- len dlen)
          when (and (string= text delim :start1 i :end1 (+ i dlen))
                    (or (zerop i) (not (char= #\\ (char text (1- i))))))
            return i)))

(defun parse-inline-markdown (text)
  "Parse inline Markdown in TEXT into a list of spans:
  (:TEXT str) | (:BOLD str) | (:ITALIC str) | (:CODE str)
  (:STRIKE str) | (:LINK label target).
Preserves unmatched markers verbatim and never drops characters."
  (let* ((s (if (stringp text) text ""))
         (len (length s))
         (runs nil)
         (buf (make-string-output-stream))
         (i 0))
    (flet ((flush-text ()
             (let ((chunk (get-output-stream-string buf)))
               (when (plusp (length chunk))
                 (push (list :text chunk) runs)))))
      (loop while (< i len) do
        (let ((ch (char s i)))
          (cond
            ;; Backslash escape for punctuation
            ((and (char= ch #\\) (< (1+ i) len)
                  (find (char s (1+ i)) "\\`*_{}[]()#+-.!~"))
             (write-char (char s (1+ i)) buf)
             (incf i 2))
            ;; Inline code: `...` or ``...``
            ((char= ch #\`)
             (let* ((ticks (loop for j from i below len
                                 while (char= #\` (char s j)) count 1))
                    (delim (subseq s i (+ i ticks)))
                    (close (search delim s :start2 (+ i ticks))))
               (if close
                   (let ((inner (subseq s (+ i ticks) close)))
                     (flush-text)
                     (push (list :code (if (and (> (length inner) 1)
                                                (char= #\Space (char inner 0))
                                                (char= #\Space (char inner (1- (length inner)))))
                                           (subseq inner 1 (1- (length inner)))
                                           inner))
                           runs)
                     (setf i (+ close ticks)))
                   (progn
                     (write-string delim buf)
                     (incf i ticks)))))
            ;; Markdown link: [label](target)
            ((char= ch #\[)
             (let* ((rb (position #\] s :start (1+ i)))
                    (lp (and rb (< (1+ rb) len) (char= #\( (char s (1+ rb))) (1+ rb)))
                    (rp (and lp (%link-token-end s (1+ lp) :markdown t))))
               (if (and rb lp rp (> rb (1+ i)) (> rp (1+ lp)))
                   (let ((label (subseq s (1+ i) rb))
                         (target (%strip-md-link-target (subseq s (1+ lp) rp))))
                     (flush-text)
                     (push (list :link label target) runs)
                     (setf i (1+ rp)))
                   (progn
                     (write-char ch buf)
                     (incf i)))))
            ;; Bold: **...** or __...__
            ((and (< (1+ i) len)
                  (or (and (char= ch #\*) (char= #\* (char s (1+ i))))
                      (and (char= ch #\_) (char= #\_ (char s (1+ i)))
                           (or (zerop i) (not (%md-word-char-p (char s (1- i))))))))
             (let* ((delim (subseq s i (+ i 2)))
                    (close (%md-find-closing s delim (+ i 2))))
               (if (and close (> close (+ i 2))
                        (not (char= #\Space (char s (+ i 2)))))
                   (progn
                     (flush-text)
                     (push (list :bold (subseq s (+ i 2) close)) runs)
                     (setf i (+ close 2)))
                   (progn
                     (write-string delim buf)
                     (incf i 2)))))
            ;; Strikethrough: ~~...~~
            ((and (< (1+ i) len) (char= ch #\~) (char= #\~ (char s (1+ i))))
             (let ((close (%md-find-closing s "~~" (+ i 2))))
               (if (and close (> close (+ i 2)))
                   (progn
                     (flush-text)
                     (push (list :strike (subseq s (+ i 2) close)) runs)
                     (setf i (+ close 2)))
                   (progn
                     (write-string "~~" buf)
                     (incf i 2)))))
            ;; Italic: *...* or _..._ (underscore requires non-word boundary so foo_bar_baz stays plain)
            ((or (and (char= ch #\*) (< (1+ i) len) (not (char= #\Space (char s (1+ i)))))
                 (and (char= ch #\_) (< (1+ i) len) (not (char= #\Space (char s (1+ i))))
                      (or (zerop i) (not (%md-word-char-p (char s (1- i)))))))
             (let* ((delim (string ch))
                    (close (%md-find-closing s delim (1+ i))))
               (if (and close (> close (1+ i))
                        (not (char= #\Space (char s (1- close))))
                        (or (char= ch #\*)
                            (>= (1+ close) len)
                            (not (%md-word-char-p (char s (1+ close))))))
                   (progn
                     (flush-text)
                     (push (list :italic (subseq s (1+ i) close)) runs)
                     (setf i (1+ close)))
                   (progn
                     (write-char ch buf)
                     (incf i)))))
            (t
             (write-char ch buf)
             (incf i)))))
      (flush-text))
    (nreverse runs)))

(defun %strip-inline-md (text)
  "Flatten inline Markdown spans into plain text (for table cells and summaries)."
  (with-output-to-string (out)
    (dolist (run (parse-inline-markdown text))
      (write-string (second run) out))))

;;; Cached rich-text font helpers (0 B on steady frames)
(declaim (type fixnum *md-font-cache-sz*))
(defvar *md-font-cache-sz* -1)
(defvar *md-font-h1* :ui-bold)
(defvar *md-font-h2* :ui-bold)
(defvar *md-font-code* :mono-small)

(defun %ensure-md-fonts ()
  (let ((sz (if (boundp 'generix.canvas:*ui-font-size*)
                (the fixnum generix.canvas:*ui-font-size*)
                13)))
    (unless (= sz *md-font-cache-sz*)
      (setf *md-font-h1* (cons :ui-bold (min 26 (+ sz 3)))
            *md-font-h2* (cons :ui-bold (min 24 (+ sz 1)))
            *md-font-code* (cons :mono (max 10 (1- sz)))
            *md-font-cache-sz* sz))))

(defun %rich-span-font (kind heading-level)
  (%ensure-md-fonts)
  (cond
    ((eql heading-level 1) *md-font-h1*)
    ((eql heading-level 2) *md-font-h2*)
    ((integerp heading-level) :ui-bold)
    ((eq kind :bold) :ui-bold)
    ((eq kind :code) *md-font-code*)
    (t :ui)))

(defclass chat-rich-text (ui-node)
  ((raw-text      :initarg :text          :initform ""  :reader rich-raw-text)
   (runs          :initarg :runs          :initform nil :accessor rich-runs)
   (base-dir      :initform *chat-base-dir* :reader rich-base-dir)
   (origin        :initform (%markdown-origin *chat-source-daemon* *chat-base-dir*)
                  :reader rich-origin)
   (active-link   :initform nil :accessor rich-active-link)
   (prefix        :initarg :prefix        :initform nil :reader rich-prefix)
   (prefix-kind   :initarg :prefix-kind   :initform nil :reader rich-prefix-kind)
   (indent-px     :initarg :indent-px     :initform 0   :reader rich-indent-px)
   (heading-level :initarg :heading-level :initform nil :reader rich-heading-level)
   (error-p       :initarg :error-p       :initform nil :reader rich-error-p)
   (quote-p       :initarg :quote-p       :initform nil :reader rich-quote-p)
   ;; Cached layout (recomputed only when width or font-size changes -> 0 B render)
   (wrapped-lines :initform nil :accessor rich-wrapped-lines)
   (link-rects    :initform nil :accessor rich-link-rects)
   (prefix-w      :initform 0   :accessor rich-prefix-w)
   (line-h        :initform 18  :accessor rich-line-h)
   (wrap-w        :initform -1  :accessor rich-wrap-w)
   (wrap-fs       :initform -1  :accessor rich-wrap-fs))
  (:default-initargs :min-w 40 :min-h 18)
  (:documentation "Rich inline Markdown block (bold, italic, inline code pills, links, strike, headings, hanging-indent lists). 0 B render."))

(defmethod initialize-instance :after ((node chat-rich-text) &key)
  (let* ((runs (%linkify-runs (or (rich-runs node) (parse-inline-markdown (rich-raw-text node)))
                              (rich-base-dir node) (rich-origin node)))
         (first-link (some #'third runs)))
    (setf (rich-runs node) runs)
    (when first-link
      (setf (rich-active-link node) first-link (ui-focusable-p node) t))))

(defmethod ui-pointer-action ((n chat-rich-text) (button (eql 272)))
  (when (rich-link-rects n)
    (values :open "Open link · Left/Right select · Enter opens")))

(defun %tokenize-rich-runs (runs)
  "Split text/bold/italic/strike/link runs into word+space tokens; keep :code pills atomic."
  (let ((tokens nil))
    (dolist (run runs)
      (destructuring-bind (kind text &optional target) run
        (if (eq kind :code)
            (push (list :code text target) tokens)
            (let ((len (length text)) (i 0))
              (loop while (< i len) do
                (let ((ws (char= #\Space (char text i))))
                  (let ((j (loop for k from (1+ i) below len
                                 while (eq ws (char= #\Space (char text k)))
                                 finally (return k))))
                    (push (list kind (subseq text i j) target) tokens)
                    (setf i j))))))))
    (nreverse tokens)))

(defun %ensure-rich-layout (node avail-w)
  "Recompute wrapped visual lines and link hit-rects only when width or font size changes."
  (%ensure-md-fonts)
  (let* ((sz (if (boundp 'generix.canvas:*ui-font-size*)
                 (the fixnum generix.canvas:*ui-font-size*)
                 13))
         (w (max 80 avail-w)))
    (when (or (/= w (rich-wrap-w node)) (/= sz (rich-wrap-fs node)))
      (let* ((hl (rich-heading-level node))
             (base-font (%rich-span-font :text hl))
             (lh (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font base-font)
                   (declare (ignore _cw _asc))
                   (max (+ ch 5) (cond ((eql hl 1) (+ sz 11))
                                       ((eql hl 2) (+ sz 8))
                                       (t (+ sz 6))))))
             (pref (rich-prefix node))
             (pref-w (if (and (stringp pref) (plusp (length pref)))
                         (+ (measure-text pref :font :ui-bold) 4)
                         0))
             (content-x (+ (rich-indent-px node) pref-w))
             (max-w (max 48 (- w content-x 2)))
             (tokens (%tokenize-rich-runs (rich-runs node)))
             (lines nil)
             (cur-segs nil)
             (cur-x 0)
             (links nil))
        (flet ((flush-line ()
                 (push (nreverse cur-segs) lines)
                 (setf cur-segs nil cur-x 0)))
          (dolist (tok tokens)
            (destructuring-bind (kind txt target) tok
              (let* ((space-only (and (not (eq kind :code))
                                      (plusp (length txt))
                                      (every (lambda (ch) (char= #\Space ch)) txt)))
                     (font (%rich-span-font kind hl))
                     (tw (measure-text txt :font font))
                     (seg-w (if (eq kind :code) (+ tw 8) tw)))
                (cond
                  ((and space-only (zerop cur-x))
                   nil)
                  ((and (plusp cur-x) (> (+ cur-x seg-w) max-w))
                   (flush-line)
                   (unless space-only
                     (push (list cur-x seg-w kind txt target font) cur-segs)
                     (incf cur-x seg-w)))
                  (t
                   (push (list cur-x seg-w kind txt target font) cur-segs)
                   (incf cur-x seg-w))))))
          (when (or cur-segs (null lines))
            (flush-line)))
        (let ((ordered (nreverse lines)))
          (loop for line in ordered for row from 0
                for ly = (* row lh) do
                  (dolist (seg line)
                    (destructuring-bind (sx sw kind txt target font) seg
                      (declare (ignore kind txt font))
                      (when (and (stringp target) (plusp (length target)))
                        (push (list (+ content-x sx) ly sw lh target) links)))))
          (setf (rich-wrapped-lines node) ordered
                (rich-link-rects node) (nreverse links)
                (rich-prefix-w node) pref-w
                (rich-line-h node) lh
                (rich-wrap-w node) w
                (rich-wrap-fs node) sz))))))

(defmethod ui-measure ((n chat-rich-text) w h)
  (declare (ignore h))
  (%ensure-rich-layout n (if (and (integerp w) (> w 60)) w 520))
  (let* ((nlines (max 1 (length (rich-wrapped-lines n))))
         (extra (if (eql (rich-heading-level n) 1) 6 2)))
    (values (min (max 80 (if (integerp w) w 520)) (max 80 (rich-wrap-w n)))
            (+ (* nlines (rich-line-h n)) extra))))

(defmethod ui-layout ((n chat-rich-text) x y w h)
  (declare (ignore x y h))
  (%ensure-rich-layout n w))

(defmethod ui-handle-pointer ((n chat-rich-text) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272) (rich-link-rects n))
    (let ((lx (- x (ui-x n)))
          (ly (- y (ui-y n))))
      (dolist (rect (rich-link-rects n))
        (destructuring-bind (rx ry rw rh target) rect
          (when (and (<= rx lx) (< lx (+ rx rw)) (<= ry ly) (< ly (+ ry rh)))
            (setf (rich-active-link n) target)
            (ui-invalidate n)
            (play-sound :click)
            (%chat-open-url-or-file target (rich-base-dir n) (rich-origin n))
            (return-from ui-handle-pointer t)))))))

(defmethod ui-handle-key ((n chat-rich-text) kc ks mods state)
  (declare (ignore kc))
  (when (and (= state 1) (zerop (logand mods #x4d)) (rich-active-link n))
    (case ks
      ((#xff0d #xff8d #x20)
       (%chat-open-url-or-file (rich-active-link n) (rich-base-dir n) (rich-origin n))
       t)
      ((#xff51 #xff53)
       (let* ((links (loop for run in (rich-runs n) when (third run) collect (third run)))
              (step (if (= ks #xff51) -1 1))
              (index (position (rich-active-link n) links)))
         (setf (rich-active-link n) (nth (mod (+ index step) (length links)) links))
         (ui-invalidate n)
         t)))))

(defmethod ui-render ((n chat-rich-text) c theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (lh (rich-line-h n))
         (hl (rich-heading-level n))
         (indent (rich-indent-px n))
         (pref (rich-prefix n))
         (pref-w (rich-prefix-w n))
         (content-x (+ x indent pref-w))
         (base-fg (cond ((rich-error-p n) (%chat-color theme :err-fg))
                        ((eql hl 1) (%chat-color theme :h1-fg))
                        ((eql hl 2) (%chat-color theme :h2-fg))
                        ((eql hl 3) (%chat-color theme :h3-fg))
                        ((integerp hl) (theme-syn-kw theme))
                        ((rich-quote-p n) (%chat-color theme :quote-fg))
                        (t (theme-well-fg theme)))))
    (generix.ui::with-widget-clip (c x y w h)
      ;; Hanging bullet / number / checkbox prefix on line 0
      (when (and (stringp pref) (plusp (length pref)))
        (let ((pcol (case (rich-prefix-kind n)
                      (:check-done (%chat-color theme :checkbox-done))
                      (:check-open (theme-muted-fg theme))
                      (t (theme-syn-kw theme)))))
          (canvas-draw-text c pref (+ x indent) (+ y 2) pcol :font :ui-bold)))
      ;; Wrapped rich spans (0 B steady-state)
      (loop for line in (rich-wrapped-lines n)
            for row from 0
            for ly = (+ y (* row lh)) do
              (dolist (seg line)
                (destructuring-bind (sx sw kind txt target font) seg
                  (let ((px (+ content-x sx)))
                    (case kind
                      (:code
                       (let ((ph (max 14 (- lh 3))))
                         (canvas-fill-rect c px (+ ly 1) sw ph (%chat-color theme :inline-code-bg))
                         (canvas-stroke-rect c px (+ ly 1) sw ph 1 (%chat-color theme :inline-code-border))
                         (canvas-draw-text c txt (+ px 4) (+ ly 2)
                                           (%chat-color theme (if target :link-fg :inline-code-fg)) :font font)))
                      (:link
                       (let ((lcol (%chat-color theme :link-fg)))
                         (canvas-draw-text c txt px (+ ly 2) lcol :font font)))
                      (:strike
                       (let ((scol (%chat-color theme :strike-fg)))
                         (canvas-draw-text c txt px (+ ly 2) scol :font font)
                         (canvas-fill-rect c px (+ ly (floor lh 2)) (max 1 sw) 1 scol)))
                      (:italic
                       (canvas-draw-text c txt px (+ ly 2) (%chat-color theme :italic-fg) :font font))
                      (t
                       (canvas-draw-text c txt px (+ ly 2) base-fg :font font)))
                    (when target
                      (canvas-fill-rect c px (+ ly lh -3) (max 1 sw)
                                        (if (and (eq n (ui-focused-node root))
                                                 (eq target (rich-active-link n))) 3 1)
                                        (%chat-color theme :link-fg)))))))
      ;; Subtle hairline under H1 headings
      (when (eql hl 1)
        (canvas-fill-rect c x (+ y h -2) w 1 (%chat-color theme :h1-rule))))))

(defclass chat-blockquote (ui-vstack) ()
  (:default-initargs :padding 6 :gap 3)
  (:documentation "Left-accented Markdown blockquote container (0 B render)."))

(defmethod ui-render :before ((n chat-blockquote) c theme root)
  (let ((x (ui-draw-x n root)) (y (ui-draw-y n root))
        (w (ui-w n)) (h (ui-h n)))
    (canvas-fill-rect c x y w h (%chat-color theme :quote-bg))
    (canvas-fill-rect c x y 3 h (%chat-color theme :quote-bar))))

(defclass chat-hr (ui-node) ()
  (:default-initargs :min-w 40 :min-h 9)
  (:documentation "Sleek horizontal rule for Markdown --- / *** dividers (0 B render)."))

(defmethod ui-measure ((n chat-hr) w h)
  (declare (ignore h))
  (values (max 40 (if (integerp w) w 240)) 9))

(defmethod ui-render ((n chat-hr) c theme root)
  (let ((x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n)) (h (ui-h n)))
    (canvas-fill-rect c x (+ y (floor h 2)) w 1 (%chat-color theme :cp-rule))))

(defclass chat-md-table (ui-node)
  ((headers    :initarg :headers :initform nil :reader md-table-headers)
   (rows       :initarg :rows    :initform nil :reader md-table-rows)
   (col-widths :initform nil :accessor md-table-col-widths)
   (row-h      :initform 22  :accessor md-table-row-h)
   (cached-w   :initform -1  :accessor md-table-cached-w)
   (cached-fs  :initform -1  :accessor md-table-cached-fs))
  (:default-initargs :min-w 120 :min-h 44)
  (:documentation "Bordered GFM Markdown table with bold header and zebra rows (0 B render)."))

(defun %ensure-md-table-layout (n avail-w)
  (let* ((sz (if (boundp 'generix.canvas:*ui-font-size*)
                 (the fixnum generix.canvas:*ui-font-size*)
                 13))
         (w (max 120 avail-w))
         (ncols (max 1 (length (md-table-headers n)))))
    (when (or (/= w (md-table-cached-w n)) (/= sz (md-table-cached-fs n)))
      (let ((nat (make-array ncols :initial-element 40)))
        (loop for h in (md-table-headers n) for i from 0 below ncols do
          (setf (aref nat i) (max (aref nat i) (+ 16 (measure-text h :font :ui-bold)))))
        (dolist (row (md-table-rows n))
          (loop for cell in row for i from 0 below ncols do
            (setf (aref nat i) (max (aref nat i) (+ 16 (measure-text cell :font :ui))))))
        (let* ((total (max 1 (loop for cw across nat sum cw)))
               (scaled (make-array ncols :initial-element 40))
               (used 0))
          (dotimes (i ncols)
            (let ((cw (if (= i (1- ncols))
                          (max 28 (- w used))
                          (max 28 (floor (* w (aref nat i)) total)))))
              (setf (aref scaled i) cw)
              (incf used cw)))
          (setf (md-table-col-widths n) scaled
                (md-table-row-h n) (max 22 (+ sz 9))
                (md-table-cached-w n) w
                (md-table-cached-fs n) sz))))))

(defmethod ui-measure ((n chat-md-table) w h)
  (declare (ignore h))
  (%ensure-md-table-layout n (if (and (integerp w) (> w 80)) w 480))
  (values (md-table-cached-w n)
          (+ 2 (* (1+ (length (md-table-rows n))) (md-table-row-h n)))))

(defmethod ui-layout ((n chat-md-table) x y w h)
  (declare (ignore x y h))
  (%ensure-md-table-layout n w))

(defmethod ui-render ((n chat-md-table) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root))
         (w (ui-w n)) (h (ui-h n))
         (rh (md-table-row-h n))
         (widths (md-table-col-widths n))
         (ncols (if widths (length widths) 0))
         (border (%chat-color theme :table-border))
         (hdr-bg (%chat-color theme :table-hdr-bg))
         (alt-bg (%chat-color theme :table-row-alt))
         (fg (theme-well-fg theme))
         (ty-off (max 2 (floor (- rh 15) 2))))
    (when (plusp ncols)
      (canvas-fill-rect c x y w h (theme-well-base theme))
      ;; Header row
      (canvas-fill-rect c x y w rh hdr-bg)
      (let ((cx x))
        (loop for cell in (md-table-headers n) for i from 0 below ncols
              for cw = (aref widths i) do
                (generix.ui::with-widget-clip (c (+ cx 6) y (max 0 (- cw 10)) rh)
                  (canvas-draw-text c cell (+ cx 6) (+ y ty-off) fg :font :ui-bold))
                (when (< i (1- ncols))
                  (canvas-fill-rect c (+ cx cw -1) y 1 h border))
                (incf cx cw)))
      (canvas-fill-rect c x (+ y rh -1) w 1 border)
      ;; Body rows
      (loop for row in (md-table-rows n) for ri from 0
            for ry = (+ y (* (1+ ri) rh)) do
              (when (oddp ri)
                (canvas-fill-rect c x ry w rh alt-bg))
              (let ((cx x))
                (loop for cell in row for i from 0 below ncols
                      for cw = (aref widths i) do
                        (generix.ui::with-widget-clip (c (+ cx 6) ry (max 0 (- cw 10)) rh)
                          (canvas-draw-text c cell (+ cx 6) (+ ry ty-off) fg :font :ui))
                        (incf cx cw)))
              (canvas-fill-rect c x (+ ry rh -1) w 1 border))
      (canvas-stroke-rect c x y w h 1 border))))

(defun %heading-parts (trimmed)
  "If TRIMMED starts with 1..4 '#' followed by space, return (VALUES level text)."
  (let ((len (length trimmed)))
    (when (and (> len 2) (char= #\# (char trimmed 0)))
      (let ((hashes (loop for i from 0 below (min 5 len)
                          while (char= #\# (char trimmed i))
                          count 1)))
        (when (and (<= 1 hashes 4) (< hashes len) (char= #\Space (char trimmed hashes)))
          (values hashes (%trim-ws (subseq trimmed (1+ hashes)))))))))

(defun %hr-line-p (trimmed)
  (and (>= (length trimmed) 3)
       (let ((ch (char trimmed 0)))
         (and (member ch '(#\- #\* #\_))
              (every (lambda (c) (or (char= c ch) (char= c #\Space))) trimmed)
              (>= (count ch trimmed) 3)))))

(defun %table-row-cells (trimmed)
  "Split a Markdown pipe-table row into cleaned cell strings, or NIL if not a pipe row."
  (when (and (>= (length trimmed) 3) (find #\| trimmed))
    (let* ((s (string-trim '(#\Space #\Tab) trimmed))
           (s (if (and (plusp (length s)) (char= #\| (char s 0))) (subseq s 1) s))
           (s (if (and (plusp (length s)) (char= #\| (char s (1- (length s)))))
                  (subseq s 0 (1- (length s)))
                  s))
           (parts (uiop:split-string s :separator '(#\|))))
      (when (>= (length parts) 2)
        (mapcar (lambda (c) (%strip-inline-md (%trim-ws c))) parts)))))

(defun %table-sep-line-p (trimmed)
  (let ((cells (%table-row-cells trimmed)))
    (and cells
         (every (lambda (c)
                  (and (plusp (length c))
                       (every (lambda (ch) (member ch '(#\- #\: #\Space))) c)
                       (find #\- c)))
                cells))))

(defun %list-item-parts (raw)
  "Parse a Markdown list item (bullet, nested bullet, task checkbox, or numbered list).
Returns (VALUES prefix prefix-kind indent-px body-text) or NIL."
  (let* ((lead-spaces (loop for ch across raw while (char= ch #\Space) count 1))
         (level (min 3 (floor lead-spaces 2)))
         (trimmed (%trim-ws raw))
         (len (length trimmed))
         (indent (+ 4 (* level 14))))
    (cond
      ;; Task checkbox: - [x] ... or - [ ] ...
      ((and (>= len 6)
            (member (char trimmed 0) '(#\- #\*))
            (char= #\Space (char trimmed 1))
            (char= #\[ (char trimmed 2))
            (member (char trimmed 3) '(#\Space #\x #\X))
            (char= #\] (char trimmed 4))
            (char= #\Space (char trimmed 5)))
       (let ((done (not (char= #\Space (char trimmed 3)))))
         (values (if done "☑" "☐") (if done :check-done :check-open)
                 indent (%trim-ws (subseq trimmed 6)))))
      ;; Unordered bullet: - , * , • 
      ((and (>= len 2)
            (member (char trimmed 0) '(#\- #\*))
            (char= #\Space (char trimmed 1)))
       (values (case level (0 "•") (1 "◦") (t "▪")) :bullet indent
               (%trim-ws (subseq trimmed 2))))
      ((and (>= len 2) (eql 0 (search "• " trimmed)))
       (values "•" :bullet indent (%trim-ws (subseq trimmed 2))))
      ;; Ordered numbered list: 1. foo, 12. bar
      ((and (>= len 3) (digit-char-p (char trimmed 0)))
       (let ((dot (position #\. trimmed)))
         (when (and dot (<= 1 dot 3)
                    (< (1+ dot) len)
                    (char= #\Space (char trimmed (1+ dot)))
                    (every #'digit-char-p (subseq trimmed 0 dot)))
           (values (subseq trimmed 0 (1+ dot)) :number indent
                   (%trim-ws (subseq trimmed (+ dot 2)))))))
      (t nil))))

(defun %blockquote-line-text (trimmed)
  (when (and (plusp (length trimmed)) (char= #\> (char trimmed 0)))
    (if (and (> (length trimmed) 1) (char= #\Space (char trimmed 1)))
        (subseq trimmed 2)
        (subseq trimmed 1))))

(defun %make-rich-widget (text &key prefix prefix-kind (indent-px 0) heading-level error-p quote-p)
  (let ((capped (if (> (length text) 8000) (concatenate 'string (subseq text 0 7997) "...") text)))
    (make-instance 'chat-rich-text
                   :text capped
                   :prefix prefix :prefix-kind prefix-kind
                   :indent-px indent-px :heading-level heading-level
                   :error-p error-p :quote-p quote-p)))

(defun %split-line-markdown-images (line)
  "Split LINE into (:TEXT . str) and (:IMAGE . spec) segments, ignoring inline backtick code.
Returns NIL when LINE contains no Markdown image specs."
  (when (and (stringp line) (search "![" line))
    (let ((len (length line))
          (i 0)
          (buf (make-string-output-stream))
          (parts nil)
          (found nil))
      (flet ((flush ()
               (let ((chunk (%trim-ws (get-output-stream-string buf))))
                 (when (plusp (length chunk))
                   (push (cons :text chunk) parts)))))
        (loop while (< i len) do
          (let ((ch (char line i)))
            (cond
              ((char= ch #\`)
               (let* ((ticks (loop for j from i below len
                                   while (char= #\` (char line j)) count 1))
                      (delim (subseq line i (+ i ticks)))
                      (close (search delim line :start2 (+ i ticks)))
                      (end (if close (+ close ticks) (+ i ticks))))
                 (write-string (subseq line i end) buf)
                 (setf i end)))
              ((and (char= ch #\!) (< (1+ i) len) (char= #\[ (char line (1+ i))))
               (let* ((rb (position #\] line :start (+ i 2)))
                      (lp (and rb (< (1+ rb) len) (char= #\( (char line (1+ rb))) (1+ rb)))
                      (rp (and lp (%link-token-end line (1+ lp) :markdown t))))
                 (if (and rb lp rp (> rp (1+ lp)))
                     (let* ((alt (subseq line (+ i 2) rb))
                            (target (%strip-md-link-target (subseq line (1+ lp) rp)))
                            (spec (%make-image-spec-from-uri target :alt alt)))
                       (if spec
                           (progn
                             (flush)
                             (push (cons :image spec) parts)
                             (setf found t i (1+ rp)))
                           (progn
                             (write-char ch buf)
                             (incf i))))
                     (progn
                       (write-char ch buf)
                       (incf i)))))
              (t
               (write-char ch buf)
               (incf i)))))
        (flush))
      (when found (nreverse parts)))))

(defun %build-moshi-markdown-widgets (text &key error-p quote-p)
  "Turn Markdown TEXT into rich inline blocks (bold/italic/code-pills/links/strike),
multi-level headings, hanging-indent lists/checkboxes, blockquotes, GFM tables, HRs,
inline images, and sunken diff-aware CHAT-CODE-BLOCKs."
  (let* ((widgets nil)
         (in-code nil)
         (code-lang "")
         (code-lines nil)
         (para-lines nil)
         (quote-lines nil)
         (vec (coerce (uiop:split-string (or text "") :separator '(#\Newline)) 'vector))
         (n (length vec))
         (idx 0))
    (flet ((flush-para ()
             (when para-lines
               (let ((joined (format nil "~{~A~^ ~}" (nreverse para-lines))))
                 (when (plusp (length joined))
                   (push (%make-rich-widget joined :error-p error-p :quote-p quote-p) widgets)))
               (setf para-lines nil)))
           (flush-quote ()
             (when quote-lines
               (let* ((qtext (format nil "~{~A~^~%~}" (nreverse quote-lines)))
                      (children (%build-moshi-markdown-widgets qtext :error-p error-p :quote-p t)))
                 (when children
                   (push (make-instance 'chat-blockquote :children children) widgets)))
               (setf quote-lines nil)))
           (flush-code ()
             (when code-lines
               (push (%build-chat-code-block code-lang (nreverse code-lines)) widgets)
               (setf code-lines nil code-lang ""))))
      (loop while (< idx n) do
        (let* ((raw (string-right-trim '(#\Return) (aref vec idx)))
               (trimmed (%trim-ws raw)))
          (cond
            ((eql 0 (search "```" trimmed))
             (cond
               (in-code
                (flush-code)
                (setf in-code nil))
               (t
                (flush-para)
                (flush-quote)
                (setf in-code t
                      code-lang (%trim-ws (subseq trimmed 3))
                      code-lines nil)))
             (incf idx))
            (in-code
             (push raw code-lines)
             (incf idx))
            ((zerop (length trimmed))
             (flush-para)
             (flush-quote)
             (incf idx))
            ;; Blockquote lines (> ...)
            ((and (not quote-p) (%blockquote-line-text trimmed))
             (flush-para)
             (push (%blockquote-line-text trimmed) quote-lines)
             (incf idx))
            ;; GFM Markdown Table (header row + |---| separator row + body rows)
            ((and (< (1+ idx) n)
                  (%table-row-cells trimmed)
                  (%table-sep-line-p (%trim-ws (string-right-trim '(#\Return) (aref vec (1+ idx))))))
             (flush-para)
             (flush-quote)
             (let ((headers (%table-row-cells trimmed))
                   (rows nil))
               (incf idx 2)
               (loop while (< idx n)
                     for next-t = (%trim-ws (string-right-trim '(#\Return) (aref vec idx)))
                     for cells = (and (plusp (length next-t)) (%table-row-cells next-t))
                     while cells do
                       (push cells rows)
                       (incf idx))
               (push (make-instance 'chat-md-table :headers headers :rows (nreverse rows)) widgets)))
            ;; Horizontal rule (--- / ***)
            ((%hr-line-p trimmed)
             (flush-para)
             (flush-quote)
             (push (make-instance 'chat-hr) widgets)
             (incf idx))
            ;; Inline Markdown image(s): ![alt](/abs/path.png) or ![alt](file:///...)
            ((%split-line-markdown-images trimmed)
             (flush-para)
             (flush-quote)
             (dolist (seg (%split-line-markdown-images trimmed))
               (if (eq (car seg) :image)
                   (push (make-chat-inline-image (cdr seg)) widgets)
                   (push (%make-rich-widget (cdr seg) :error-p error-p :quote-p quote-p) widgets)))
             (incf idx))
            (t
             (flush-quote)
             (multiple-value-bind (hl htext) (%heading-parts trimmed)
               (if hl
                   (progn
                     (flush-para)
                     (push (%make-rich-widget htext :heading-level hl :error-p error-p :quote-p quote-p)
                           widgets))
                   (multiple-value-bind (pref pkind indent body) (%list-item-parts raw)
                     (if pref
                         (progn
                           (flush-para)
                           (push (%make-rich-widget body :prefix pref :prefix-kind pkind
                                                         :indent-px indent :error-p error-p :quote-p quote-p)
                                 widgets))
                         (push trimmed para-lines)))))
             (incf idx)))))
      (flush-quote)
      (if in-code (flush-code) (flush-para)))
    (nreverse widgets)))

;;; ---------------------------------------------------------------------------
;;; 5b. Collapsible Thinking Cards (chat-thinking-card, 0 B render)
;;; ---------------------------------------------------------------------------

(defparameter *chat-thinking-default-expanded-p* nil
  "When NIL (default), CHAT-THINKING-CARDs start collapsed to keep transcripts scannable.")

(defun %thinking-word-count (text)
  (let ((n 0) (in-word nil))
    (when (stringp text)
      (loop for ch across text do
        (if (member ch '(#\Space #\Tab #\Newline #\Return))
            (setf in-word nil)
            (unless in-word
              (setf in-word t)
              (incf n)))))
    n))

(defun %thinking-preview-snippet (text)
  (if (not (stringp text))
      ""
      (let* ((trimmed (%trim-ws text))
             (nl (position #\Newline trimmed))
             (first-ln (if nl (%trim-ws (subseq trimmed 0 nl)) trimmed)))
        (display-text (%strip-inline-md first-ln) 72))))

(defclass chat-thinking-header (ui-node)
  ((owner-card :initarg :owner-card :reader thinking-header-card)
   (preview    :initarg :preview    :initform "" :reader thinking-header-preview)
   (words-text :initarg :words-text :initform "(0w)" :reader thinking-header-words)
   (pill-w     :initform 56 :accessor thinking-header-pill-w)
   (words-w    :initform 32 :accessor thinking-header-words-w)
   (cached-gen :initform nil :accessor thinking-header-cached-gen)
   (pressed    :initform nil :accessor thinking-header-pressed-p))
  (:default-initargs :focusable-p t :min-w 100 :min-h 26)
  (:documentation "Single-row clickable header for CHAT-THINKING-CARD (0 B render)."))

(defun %ensure-thinking-header-widths (n)
  (let ((gen (theme-generation)))
    (unless (eql gen (thinking-header-cached-gen n))
      (setf (thinking-header-pill-w n) (measure-text "THINKING" :font :ui-small)
            (thinking-header-words-w n) (measure-text (thinking-header-words n) :font :ui-small)
            (thinking-header-cached-gen n) gen))))

(defmethod ui-pointer-action ((n chat-thinking-header) (button (eql 272)))
  (values :activate "Expand or collapse thinking block"))

(defmethod ui-measure ((n chat-thinking-header) w h)
  (declare (ignore w h))
  (values (max 100 (ui-min-w n)) (max 26 (ui-control-height))))

(defun %activate-thinking-header (n)
  (play-sound :click)
  (toggle-chat-thinking-card (thinking-header-card n)))

(defmethod ui-handle-pointer ((n chat-thinking-header) phase x y button mods)
  (declare (ignore mods))
  (let ((inside (eq n (and (ui-root-of n) (ui-hit-test (ui-root-of n) x y)))))
    (case phase
      (:press
       (when (= button 272)
         (setf (thinking-header-pressed-p n) t)
         (ui-invalidate n)
         (values t n)))
      (:motion
       (when (eq n generix.ui::*captured-target*)
         (unless (eq inside (thinking-header-pressed-p n))
           (setf (thinking-header-pressed-p n) inside)
           (ui-invalidate n))
         t))
      ((:release :cancel)
       (when (or (thinking-header-pressed-p n) (eq n generix.ui::*captured-target*))
         (setf (thinking-header-pressed-p n) nil)
         (ui-invalidate n)
         (when (and inside (eq phase :release) (= button 272))
           (%activate-thinking-header n))
         t)))))

(defmethod ui-handle-key ((n chat-thinking-header) kc ks mods state)
  (declare (ignore kc))
  (when (and (= state 1) (zerop mods) (member ks '(#x20 #xff0d)))
    (%activate-thinking-header n)
    t))

(defmethod ui-render ((n chat-thinking-header) c theme root)
  (%ensure-thinking-header-widths n)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (card (thinking-header-card n))
         (expanded (chat-thinking-card-expanded-p card))
         (hovered (or (eq n (ui-hovered-node root)) (thinking-header-pressed-p n)))
         (bg (%chat-color theme (if hovered :think-hover :think-bg)))
         (caret (if expanded "▾" "▸"))
         (preview (thinking-header-preview n))
         (wtxt (thinking-header-words n))
         (ty (+ y (max 2 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2))))
         (small-ty (+ y (max 2 (floor (- h generix.canvas:*ui-font-size*) 2))))
         (cx (+ x 8))
         (right-limit (+ x w -6)))
    (canvas-fill-rect c x y w h bg)
    (with-widget-clip (c x y w h)
      (canvas-draw-text c caret cx ty (%chat-color theme :think-accent) :font :mono-small)
      (incf cx 14)
      ;; THINKING pill
      (let* ((pw (+ (thinking-header-pill-w n) 10))
             (ph (max 16 (- h 8)))
             (py (+ y (floor (- h ph) 2))))
        (canvas-fill-rect c cx py pw ph (%chat-color theme :think-pill-bg))
        (canvas-draw-text c "THINKING" (+ cx 5) small-ty (%chat-color theme :think-pill-fg) :font :ui-small)
        (incf cx (+ pw 8)))
      ;; Right-aligned word count pill
      (let* ((ww (thinking-header-words-w n))
             (wx (- right-limit ww 2)))
        (when (> wx (+ cx 20))
          (canvas-draw-text c wtxt wx small-ty (theme-muted-fg theme) :font :ui-small)
          (setf right-limit (- wx 8))))
      ;; 1-line muted preview snippet
      (when (and (plusp (length preview)) (> right-limit cx))
        (with-widget-clip (c cx y (max 0 (- right-limit cx)) h)
          (canvas-draw-text c preview cx ty (%chat-color theme :italic-fg) :font :ui))))))

(defclass chat-thinking-card (ui-vstack)
  ((message    :initarg :message    :reader thinking-card-message)
   (expanded-p :initarg :expanded-p :initform nil :accessor chat-thinking-card-expanded-p)
   (header     :initform nil        :accessor thinking-card-header)
   (drawer     :initform nil        :accessor thinking-card-drawer))
  (:default-initargs :padding 1 :gap 0)
  (:documentation "Collapsible low-noise Moshi thinking card with violet left accent stripe (0 B render)."))

(defmethod ui-render :around ((n chat-thinking-card) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n chat-thinking-card) c theme root)
  (let ((x (ui-draw-x n root))
        (y (ui-draw-y n root))
        (w (ui-w n))
        (h (ui-h n)))
    (canvas-fill-rect c x y w h (%chat-color theme :think-drawer-bg))
    (canvas-stroke-rect c x y w h 1 (%chat-color theme :think-border))
    (canvas-fill-rect c x y 3 h (%chat-color theme :think-accent))))

(defun %app-for-ui-node (node)
  "Find the MISSION-CONTROL-APP owning NODE (if any), for live header refreshes."
  (loop for p = node then (ui-parent p)
        while p
        when (typep p 'workbench-mission-control)
          return (embedded-control p)
        finally (let ((root (ui-root-of node)))
                  (when root
                    (let* ((win (generix.ui::root-window root))
                           (wapp (and win (ignore-errors (native-window-app win)))))
                      (when (typep wapp 'mission-control-app)
                        (return wapp)))
                    (dolist (app (%live-mission-control-apps))
                      (when (eq root (ui-app-root app))
                        (return app)))))))

(defun toggle-chat-thinking-card (card &optional (force-state :toggle))
  "Expand or collapse CHAT-THINKING-CARD CARD. Returns the new expanded state."
  (when (typep card 'chat-thinking-card)
    (let* ((next (if (eq force-state :toggle)
                     (not (chat-thinking-card-expanded-p card))
                     (not (null force-state))))
           (drawer (thinking-card-drawer card)))
      (setf (chat-thinking-card-expanded-p card) next)
      (when drawer
        (setf (ui-visible-p drawer) next))
      (let ((owner (%app-for-ui-node card)))
        (when owner (refresh-moshi-chat-header owner)))
      (ui-invalidate card :layout t)
      (let ((root (ui-root-of card)))
        (when root
          (ui-repair-root root)
          (ui-invalidate root :layout t)))
      next)))

(defun %build-chat-thinking-card (msg)
  "Construct a CHAT-THINKING-CARD for a :THINKING CHAT-MESSAGE."
  (let* ((text (or (chat-message-text msg) ""))
         (expanded (not (null *chat-thinking-default-expanded-p*)))
         (words (%thinking-word-count text))
         (preview (%thinking-preview-snippet text))
         (card (make-instance 'chat-thinking-card :message msg :expanded-p expanded))
         (hdr (make-instance 'chat-thinking-header
                             :owner-card card
                             :preview preview
                             :words-text (format nil "(~Dw)" words)))
         (body (%build-moshi-markdown-widgets text :quote-p t))
         (drawer (make-instance 'ui-vstack :padding 6 :gap 4 :visible-p expanded
                                :children (or body
                                              (list (make-instance 'ui-label :text "(empty)"
                                                                   :font :ui-small :color-role :muted))))))
    (setf (thinking-card-header card) hdr
          (thinking-card-drawer card) drawer)
    (ui-rebuild-children card (list hdr drawer))
    card))

(defun %system-error-p (text)
  (and (stringp text)
       (or (and (>= (length text) 6) (string-equal "Error:" text :end2 6))
           (search "permission denied" (string-downcase text)))))

(defun %checkpoint-text-p (text)
  (and (stringp text)
       (>= (length text) 17)
       (string-equal "Context compacted" text :end2 17)))

(defun build-moshi-chat-message-widget (msg)
  "Build one Moshi-styled retained widget for CHAT-MESSAGE MSG."
  (let* ((role (chat-message-role msg))
         (text (or (chat-message-text msg) ""))
         (refs (chat-message-file-refs msg))
         (imgs (chat-message-images msg))
         (model (chat-message-model msg))
         (turn (chat-message-turn-index msg)))
    (cond
      ((eq role :tool)
       (%build-chat-tool-card msg))
      ((eq role :thinking)
       (%build-chat-thinking-card msg))
      ((and (eq role :system) (%checkpoint-text-p text))
       (make-instance 'chat-checkpoint-divider :caption text))
      (t
       (let* ((err-p (and (eq role :system) (%system-error-p text)))
              (hdr-text (cond
                          ((eq role :user)
                           (if (integerp turn)
                               (format nil "YOU · Turn ~D" turn)
                               "YOU"))
                          ((eq role :assistant) "ASSISTANT")
                          (err-p "! ERROR")
                          (t "SYSTEM")))
              (hdr-role (cond
                          ((eq role :user) :warn)
                          ((eq role :assistant) :kw)
                          (err-p :err)
                          (t :muted)))
              (hdr-children
                (append (list (make-instance 'ui-label :text hdr-text
                                             :font :ui-bold :color-role hdr-role))
                        (when (and (eq role :assistant) (stringp model) (plusp (length model)))
                          (list (make-instance 'ui-label :text (display-text model 36)
                                               :font :ui-small :color-role :muted)))))
              (hdr-row (make-instance 'ui-hstack :padding 0 :gap 6 :children hdr-children))
              (body-widgets (%build-moshi-markdown-widgets text :error-p err-p))
              (md-img-paths (loop for w in body-widgets
                                  when (and (typep w 'chat-inline-image) (inline-image-path w))
                                    collect (inline-image-path w)))
              (attached-img-widgets
                (loop for spec in imgs
                      unless (and (eq (getf spec :kind) :path)
                                  (member (getf spec :path) md-img-paths :test #'equal))
                        collect (make-chat-inline-image spec)))
              (ref-strip
                (when refs
                  (make-instance
                   'ui-hstack :padding 0 :gap 4
                   :children (loop for ref in refs repeat 4 collect (%reference-button ref))))))
         (make-instance 'chat-message-card
                        :role role :error-p err-p :turn-index turn :model model
                        :children (append (list hdr-row)
                                          body-widgets
                                          attached-img-widgets
                                          (when ref-strip (list ref-strip)))))))))

;;; ---------------------------------------------------------------------------
;;; 6. Moshi Prompt Minimap Rail (16px wide, clickable & draggable, 0 B render)
;;; ---------------------------------------------------------------------------

(defclass chat-minimap-rail (ui-node)
  ((scroll-view  :initarg :scroll-view  :initform nil :accessor minimap-scroll-view)
   (messages-box :initarg :messages-box :initform nil :accessor minimap-messages-box))
  (:default-initargs :min-w 16 :min-h 48)
  (:documentation "16px Moshi Prompt Minimap rail with clickable prompt/error ticks and viewport thumb (0 B render)."))

(defmethod ui-pointer-action ((n chat-minimap-rail) (button (eql 272)))
  (values :scroll "Jump to prompt turn"))

(defmethod ui-measure ((n chat-minimap-rail) w h)
  (declare (ignore w h))
  (values 16 (max 48 (ui-min-h n))))

(defmethod ui-render ((n chat-minimap-rail) c theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (scroll (minimap-scroll-view n))
         (box (minimap-messages-box n)))
    (canvas-fill-rect c x y w h (%chat-color theme :rail-bg))
    (canvas-stroke-rect c x y w h 1 (%chat-color theme :rail-border))
    (when (and scroll box (> h 8))
      (let* ((content-h (max 1 (generix.ui::scroll-content-h scroll)))
             (vh (max 1 (generix.ui::viewport-height scroll)))
             (sy (ui-scroll-y scroll))
             (inner-h (max 1 (- h 6)))
             (thumb-h (min inner-h (max 10 (floor (* inner-h vh) content-h))))
             (max-sy (max 1 (- content-h vh)))
             (thumb-y (+ y 3 (if (<= content-h vh)
                                 0
                                 (floor (* (max 0 (- inner-h thumb-h)) sy) max-sy))))
             (box-y (ui-y box))
             (prompt-col (%chat-color theme :rail-prompt))
             (err-col (%chat-color theme :rail-error)))
        ;; Subtle viewport thumb
        (canvas-fill-rect c (+ x 2) thumb-y (max 2 (- w 4)) thumb-h (%chat-color theme :rail-thumb))
        ;; Prompt and error tick marks (0 B loop over retained children)
        (dolist (child (ui-children box))
          (when (ui-visible-p child)
            (let ((tick-col
                    (cond
                      ((and (typep child 'chat-message-card) (eq (card-role child) :user))
                       prompt-col)
                      ((or (and (typep child 'chat-message-card) (card-error-p child))
                           (and (typep child 'chat-tool-card) (tool-card-error-p child)))
                       err-col)
                      (t nil))))
              (when tick-col
                (let* ((rel-y (max 0 (- (ui-y child) box-y)))
                       (ty (+ y 3 (min (max 0 (- inner-h 3))
                                       (floor (* inner-h rel-y) content-h)))))
                  (canvas-fill-rect c (+ x 3) ty (max 4 (- w 6)) 3 tick-col))))))))))

(defun %minimap-jump-at (rail y snap-prompt-p)
  (let ((scroll (minimap-scroll-view rail))
        (box (minimap-messages-box rail)))
    (when (and scroll box (plusp (ui-h rail)))
      (let* ((rh (max 1 (ui-h rail)))
             (inner-h (max 1 (- rh 6)))
             (ly (max 0 (min inner-h (- y (ui-y rail) 3))))
             (content-h (max 1 (generix.ui::scroll-content-h scroll)))
             (box-y (ui-y box))
             (best-y nil)
             (best-dist 7))
        (when snap-prompt-p
          (dolist (child (ui-children box))
            (when (and (ui-visible-p child)
                       (typep child 'chat-message-card)
                       (eq (card-role child) :user))
              (let* ((rel-y (max 0 (- (ui-y child) box-y)))
                     (tick-ly (floor (* inner-h rel-y) content-h))
                     (dist (abs (- ly tick-ly))))
                (when (< dist best-dist)
                  (setf best-dist dist
                        best-y rel-y))))))
        (let ((target (or best-y
                          (max 0 (- (floor (* ly content-h) inner-h)
                                    (floor (generix.ui::viewport-height scroll) 4))))))
          (ui-scroll-to scroll :y target)
          (ui-invalidate scroll)
          (ui-invalidate rail)
          target)))))

(defmethod ui-handle-pointer ((n chat-minimap-rail) phase x y button mods)
  (declare (ignore x mods))
  (case phase
    (:press
     (when (= button 272)
       (play-sound :click)
       (%minimap-jump-at n y t)
       (values t n)))
    (:motion
     (when (eq n generix.ui::*captured-target*)
       (%minimap-jump-at n y nil)
       t))
    ((:release :cancel)
     (when (eq n generix.ui::*captured-target*) t))))

;;; ---------------------------------------------------------------------------
;;; 7. Action-Oriented Proximity Approval Card (:chat-prompt-bar)
;;; ---------------------------------------------------------------------------

(defclass chat-approval-card (ui-vstack) ()
  (:default-initargs :padding 6 :gap 4 :visible-p nil)
  (:documentation "Crimson/amber accented approval card positioned right above the Chat composer (0 B render)."))

(defmethod ui-render :around ((n chat-approval-card) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n chat-approval-card) c theme root)
  (let ((x (ui-draw-x n root))
        (y (ui-draw-y n root))
        (w (ui-w n))
        (h (ui-h n)))
    (canvas-fill-rect c x y w h (%chat-color theme :prompt-bg))
    (canvas-stroke-rect c x y w h 1 (%chat-color theme :prompt-border))
    (canvas-fill-rect c x y 3 h (%chat-color theme :prompt-accent))))

;;; ---------------------------------------------------------------------------
;;; 8. Exported Chat Controls & Lifecycle Hooks
;;; ---------------------------------------------------------------------------

(defun chat-toggle-all-tools (target &optional (force-state :toggle))
  "Expand or collapse all CHAT-TOOL-CARD widgets in TARGET's Chat view.
When FORCE-STATE is :TOGGLE, expands all if any tool card is collapsed, else collapses all.
Returns the new expanded state (T or NIL)."
  (let* ((app (%resolve-mc-app target))
         (box (and app (widget app :chat-messages))))
    (when box
      (let* ((cards (loop for child in (ui-children box)
                          when (typep child 'chat-tool-card) collect child))
             (next (cond
                     ((not (eq force-state :toggle)) (not (null force-state)))
                     ((some (lambda (c) (not (chat-tool-card-expanded-p c))) cards) t)
                     (t nil))))
        (dolist (card cards)
          (setf (chat-tool-card-expanded-p card) next)
          (when (tool-card-drawer card)
            (setf (ui-visible-p (tool-card-drawer card)) next)))
        (refresh-moshi-chat-header app)
        (ui-invalidate box :layout t)
        (let* ((body (widget app :body))
               (root (or (and body (ui-root-of body)) (ui-app-root app))))
          (when root
            (ui-repair-root root)
            (ui-invalidate root :layout t)))
        next))))

(defun chat-jump-to-turn (target turn-index)
  "Scroll TARGET's Chat view directly to the 1-based user prompt TURN-INDEX.
Returns the matched CHAT-MESSAGE-CARD or NIL."
  (let* ((app (%resolve-mc-app target))
         (box (and app (widget app :chat-messages)))
         (scroll (and app (widget app :chat-scroll)))
         (rail (and app (widget app :chat-minimap))))
    (when (and box scroll (integerp turn-index) (plusp turn-index))
      (let ((seen 0) (found nil))
        (dolist (child (ui-children box))
          (when (and (typep child 'chat-message-card) (eq (card-role child) :user))
            (incf seen)
            (when (or (eql turn-index (card-turn-index child))
                      (= seen turn-index))
              (setf found child)
              (return))))
        (when found
          (let ((rel-y (max 0 (- (ui-y found) (ui-y box)))))
            (if (generix.ui::scroll-laid-out-p scroll)
                (ui-scroll-to scroll :y rel-y)
                (setf (ui-scroll-y scroll) rel-y))
            (ui-invalidate scroll)
            (when rail (ui-invalidate rail)))
          found)))))

(defun chat-stop-agent (target)
  "Send Ctrl+C to TARGET's active terminal to interrupt a running agent turn."
  (let* ((app (%resolve-mc-app target))
         (node (and app (widget app :terminal-view)))
         (terminal (and node (term-terminal node))))
    (when (and terminal (side2-terminal-alive-p terminal))
      (multiple-value-bind (sent problem)
          (side2-send-terminal-key terminal #x63 4)
        (unless sent
          (setf (chat-status-text app) (or problem "Could not send interrupt"))
          (refresh-chat-ui app))
        (values sent problem)))))

(defun %chat-latest-model (messages)
  (let ((found nil))
    (dolist (m messages found)
      (let ((mdl (chat-message-model m)))
        (when (and (stringp mdl) (plusp (length mdl)))
          (setf found mdl))))))

(defun chat-toggle-all-thinking (target &optional (force-state :toggle))
  "Expand or collapse all CHAT-THINKING-CARD widgets in TARGET's Chat view.
When FORCE-STATE is :TOGGLE, expands all if any thinking card is collapsed, else collapses all.
Returns the new expanded state (T or NIL)."
  (let* ((app (%resolve-mc-app target))
         (box (and app (widget app :chat-messages))))
    (when box
      (let* ((cards (loop for child in (ui-children box)
                          when (typep child 'chat-thinking-card) collect child))
             (next (cond
                     ((not (eq force-state :toggle)) (not (null force-state)))
                     ((some (lambda (c) (not (chat-thinking-card-expanded-p c))) cards) t)
                     (t nil))))
        (dolist (card cards)
          (setf (chat-thinking-card-expanded-p card) next)
          (when (thinking-card-drawer card)
            (setf (ui-visible-p (thinking-card-drawer card)) next)))
        (refresh-moshi-chat-header app)
        (ui-invalidate box :layout t)
        (let* ((body (widget app :body))
               (root (or (and body (ui-root-of body)) (ui-app-root app))))
          (when root
            (ui-repair-root root)
            (ui-invalidate root :layout t)))
        next))))

(defun %chat-turn-and-tool-counts (app)
  "Return (VALUES user-turns tool-count any-tool-expanded-p think-count any-think-expanded-p)."
  (let ((turns 0) (tools 0) (any-exp nil) (thinks 0) (any-think-exp nil)
        (box (widget app :chat-messages)))
    (dolist (m (chat-messages-data app))
      (when (eq (chat-message-role m) :user)
        (incf turns)))
    (when box
      (dolist (child (ui-children box))
        (cond
          ((typep child 'chat-tool-card)
           (incf tools)
           (when (chat-tool-card-expanded-p child)
             (setf any-exp t)))
          ((typep child 'chat-thinking-card)
           (incf thinks)
           (when (chat-thinking-card-expanded-p child)
             (setf any-think-exp t))))))
    (values turns tools any-exp thinks any-think-exp)))

(defun refresh-moshi-chat-header (app)
  "Update contextual header pill, TOOLS (N), THINK (N) toggles, and STOP button from live model state."
  (let* ((pill (widget app :chat-session-pill))
         (tools-btn (widget app :chat-tools-toggle))
         (think-btn (widget app :chat-thinking-toggle))
         (stop-btn (widget app :chat-stop-btn))
         (node (widget app :terminal-view))
         (terminal (and node (term-terminal node)))
         (agent (and terminal (side2-terminal-agent terminal)))
         (astate (side2-session-display-state terminal))
         (working-p (and agent (eq (side2-agent-state agent) :working)))
         (model (%chat-latest-model (chat-messages-data app)))
         (harness (and agent (side2-agent-harness agent))))
    (multiple-value-bind (turns tool-count any-exp think-count any-think-exp)
        (%chat-turn-and-tool-counts app)
      (when pill
        (let* ((title (if terminal (display-text (terminal-name terminal) 28) "Chat"))
               (state-word (case astate
                             (:working "WORKING")
                             (:blocked "BLOCKED")
                             (:idle "IDLE")
                             (otherwise nil)))
               (meta (cond
                       ((and model state-word) (format nil "~A · ~A" (display-text model 24) state-word))
                       (model (display-text model 28))
                       ((and (stringp harness) (plusp (length harness)) state-word)
                        (format nil "~A · ~A" harness state-word))
                       (state-word state-word)
                       (t "")))
               (turn-str (if (plusp turns) (format nil "Turn ~D/~D" turns turns) "")))
          (unless (and (eq terminal (pill-terminal pill))
                       (string= title (pill-title pill))
                       (string= meta (pill-meta pill))
                       (string= turn-str (pill-turns pill)))
            (setf (pill-terminal pill) terminal
                  (pill-title pill) title
                  (pill-meta pill) meta
                  (pill-turns pill) turn-str
                  (pill-title-w pill) (if (plusp (length title))
                                          (measure-text title :font :ui-bold)
                                          0)
                  (pill-meta-w pill) (if (plusp (length meta))
                                         (measure-text meta :font :ui-small)
                                         0)
                  (pill-turns-w pill) (if (plusp (length turn-str))
                                          (measure-text turn-str :font :ui-small)
                                          0))
            (ui-invalidate pill))))
      (when tools-btn
        (set-text tools-btn (if any-exp
                                (format nil "TOOLS (~D) ▴" tool-count)
                                (format nil "TOOLS (~D) ▾" tool-count)))
        (set-enabled tools-btn (plusp tool-count)))
      (when think-btn
        (setf (ui-visible-p think-btn) (plusp think-count))
        (set-text think-btn (if any-think-exp
                                (format nil "THINK (~D) ▴" think-count)
                                (format nil "THINK (~D) ▾" think-count)))
        (set-enabled think-btn (plusp think-count)))
      (when stop-btn
        (setf (ui-visible-p stop-btn) working-p)
        (set-enabled stop-btn (and working-p terminal (side2-terminal-alive-p terminal)))))))

(defun refresh-moshi-chat-prompt-bar (app)
  "Keep the legacy proximity chat prompt bar hidden; the unified content-sized bottom docked prompt sheet serves both PTY and Chat without double-rendering."
  (let ((bar (widget app :chat-prompt-bar)))
    (when bar
      (unless (eq (chat-prompt-key app) :unified)
        (setf (chat-prompt-key app) :unified)
        (when (ui-children bar)
          (ui-rebuild-children bar nil))
        (when (ui-visible-p bar)
          (setf (ui-visible-p bar) nil)
          (ui-invalidate bar :layout t))))))

(defun refresh-moshi-chat-ui (app &key scroll-to-end)
  (let ((status (widget app :chat-status))
        (box (widget app :chat-messages))
        (scroll (widget app :chat-scroll))
        (rail (widget app :chat-minimap)))
    (when status
      (set-text status (if (plusp (length (chat-status-text app)))
                           (display-text (chat-status-text app) 120)
                           "Chat view")))
    (refresh-moshi-chat-header app)
    (when (and box scroll-to-end scroll)
      (setf (ui-scroll-y scroll) 1000000)
      (ui-invalidate scroll :layout t))
    (when rail (ui-invalidate rail))
    (refresh-moshi-chat-prompt-bar app))
  (when (and (activity-overlay-open-p app) (fboundp 'refresh-side2-activity-overlay))
    (funcall 'refresh-side2-activity-overlay app :scroll-to-end scroll-to-end)))

(defun %chat-following-p (app)
  (let ((scroll (widget app :chat-scroll)))
    (or (null scroll) (not (generix.ui::scroll-laid-out-p scroll))
        (>= (+ (ui-scroll-y scroll) (generix.ui::viewport-height scroll) 2)
            (generix.ui::scroll-content-h scroll)))))

(defun append-moshi-chat-messages (app new-messages &key (follow (%chat-following-p app)) base-dir)
  (when new-messages
    (let ((state (%chat-stream-state app)) (box (widget app :chat-messages)))
      (multiple-value-bind (*chat-source-daemon* *chat-base-dir*)
          (%chat-app-context app base-dir)
        (dolist (m new-messages)
          (when (eq (chat-message-role m) :user)
            (setf (chat-message-turn-index m) (incf (chat-stream-state-turns state))))
          (when (chat-message-uid m)
            (setf (gethash (chat-message-uid m) (chat-stream-state-messages state)) m))
          (when box
            (let ((card (build-moshi-chat-message-widget m)))
              (setf (gethash m (chat-stream-state-widgets state)) card)
              (ui-attach box card)))))
      (if (chat-stream-state-tail state)
          (setf (cdr (chat-stream-state-tail state)) new-messages)
          (setf (chat-messages-data app) new-messages))
      (setf (chat-stream-state-source state) (chat-messages-data app)
            (chat-stream-state-tail state) (last new-messages)))
    (refresh-moshi-chat-ui app :scroll-to-end follow)))

(defun clear-moshi-chat-messages (app)
  (setf (chat-stream-index app) nil (chat-messages-data app) nil
        (chat-pending-line app) "")
  (let ((box (widget app :chat-messages))
        (rail (widget app :chat-minimap)))
    (when box
      (ui-rebuild-children box nil)
      (ui-invalidate box :layout t))
    (when rail (ui-invalidate rail)))
  (refresh-moshi-chat-header app)
  (when (and (activity-overlay-open-p app) (fboundp 'refresh-side2-activity-overlay))
    (funcall 'refresh-side2-activity-overlay app :force t)))

;;; ---------------------------------------------------------------------------
;;; 8a. Daemon-Side TranscriptStream Projection (side2.v2 monotonic rev upserts)
;;; ---------------------------------------------------------------------------

(defun %ts-entry-field (entry slot-name plist-key &optional default)
  "Read field from either a cl-side2:side2-chat-entry CLOS object or a plist."
  (cond
    ((listp entry)
     (getf entry plist-key default))
    ((typep entry 'cl-side2:side2-chat-entry)
     (case slot-name
       (:uid         (cl-side2:chat-entry-uid entry))
       (:display-pos (cl-side2:chat-entry-display-pos entry))
       (:rev         (cl-side2:chat-entry-rev entry))
       (:role        (cl-side2:chat-entry-role entry))
       (:kind        (cl-side2:chat-entry-kind entry))
       (:status      (cl-side2:chat-entry-status entry))
       (:text        (cl-side2:chat-entry-text entry))
       (:detail      (cl-side2:chat-entry-detail entry))
       (:tool-name   (cl-side2:chat-entry-tool-name entry))
       (:exit-code   (cl-side2:chat-entry-exit-code entry))
       (:attachments (cl-side2:chat-entry-attachments entry))
       (otherwise    default)))
    (t default)))

(defun %ts-role-keyword (role kind)
  (let ((r (if (stringp role) (string-downcase role) ""))
        (k (if (stringp kind) (string-downcase kind) "")))
    (cond
      ((or (string= r "tool") (string= k "tool") (string= k "tool_call")) :tool)
      ((or (string= r "thinking") (string= r "reasoning") (string= k "thinking")) :thinking)
      ((string= r "user") :user)
      ((string= r "system") :system)
      (t :assistant))))

(defun %ts-status-keyword (status)
  (let ((s (if (stringp status) (string-downcase status) "complete")))
    (cond
      ((string= s "running") :running)
      ((or (string= s "failed") (string= s "error")) :failed)
      ((string= s "interrupted") :interrupted)
      (t :complete))))

(defun project-transcript-stream-entry (entry &optional base-dir)
  "Project one daemon-side TranscriptStream entry (cl-side2:side2-chat-entry or plist)
into a CHAT-MESSAGE struct preserving UID, REV, STATUS, and tool RUNNING/DONE state."
  (let* ((uid (%ts-entry-field entry :uid :uid ""))
         (rev (or (%ts-entry-field entry :rev :rev 1) 1))
         (role-kw (%ts-role-keyword (%ts-entry-field entry :role :role "")
                                    (%ts-entry-field entry :kind :kind "")))
         (status-kw (%ts-status-keyword (%ts-entry-field entry :status :status "complete")))
         (text (or (%ts-entry-field entry :text :text "") ""))
         (detail (or (%ts-entry-field entry :detail :detail "") ""))
         (tool-name (or (%ts-entry-field entry :tool-name :tool-name "") ""))
         (exit-code (%ts-entry-field entry :exit-code :exit-code nil))
         (err-p (or (eq status-kw :failed)
                    (and (integerp exit-code) (/= exit-code 0))))
         (tool-p (eq role-kw :tool))
         (tool-out (when (and tool-p (not (eq status-kw :running)) (plusp (length text)))
                     text))
         (refs (extract-file-refs (if tool-p detail text) base-dir)))
    (make-chat-message :role role-kw
                       :text (if tool-p "" text)
                       :tool-name (when tool-p (if (plusp (length tool-name)) tool-name "tool"))
                       :tool-detail (when tool-p detail)
                       :tool-output tool-out
                       :tool-error-p err-p
                       :file-refs refs
                       :uid (and (stringp uid) (plusp (length uid)) uid)
                       :rev rev
                       :status status-kw)))

(defun project-transcript-stream-entries (entries &optional base-dir)
  "Project an ordered list of TranscriptStream entries into CHAT-MESSAGE structs."
  (loop for e in entries collect (project-transcript-stream-entry e base-dir)))

(defun %reconcile-chat-cards (app state follow &key reorder)
  "Reuse retained cards, preserving the reader's offset when the prefix rolls off."
  (let* ((box (widget app :chat-messages))
         (scroll (widget app :chat-scroll))
         (widgets (chat-stream-state-widgets state))
         (positions (chat-stream-state-positions state))
         (index (chat-stream-state-messages state))
         (messages (delete-if (lambda (m) (and (chat-message-uid m)
                                               (not (gethash (chat-message-uid m) index))))
                              (chat-messages-data app))))
    (when reorder
      (setf messages (stable-sort messages #'< :key (lambda (m) (gethash m positions 0)))))
    (setf (chat-messages-data app) messages
          (chat-stream-state-source state) messages
          (chat-stream-state-tail state) (last messages))
    (when box
      (let* ((old (first (ui-children box)))
             (next (and messages (gethash (first messages) widgets))))
        (when (and scroll (not follow) old next (> (ui-y next) (ui-y old)))
          (setf (ui-scroll-y scroll) (max 0 (- (ui-scroll-y scroll) (- (ui-y next) (ui-y old)))))))
      (ui-rebuild-children box (loop for m in messages for w = (gethash m widgets) when w collect w))
      (ui-invalidate box :layout t))))

(defun apply-transcript-stream-entries (app entries &optional base-dir event)
  "Apply one stream event. Existing UIDs are looked up before any text projection."
  (multiple-value-bind (*chat-source-daemon* *chat-base-dir*) (%chat-app-context app base-dir)
    (%apply-stream-entries app entries event)))

(defun %apply-stream-entries (app entries event)
  (let* ((epoch (or (getf event :epoch)
                    (when (typep (first entries) 'cl-side2:side2-chat-entry)
                      (cl-side2:chat-entry-epoch (first entries)))))
         (old (chat-stream-index app))
         (reset (or (getf event :reset)
                    (and old epoch (chat-stream-state-epoch old)
                         (not (eql epoch (chat-stream-state-epoch old))))))
         (follow (or reset (%chat-following-p app))))
    (when reset (clear-moshi-chat-messages app))
    (let* ((state (%chat-stream-state app))
           (index (chat-stream-state-messages state))
           (positions (chat-stream-state-positions state))
           (widgets (chat-stream-state-widgets state))
           (last (gethash (car (chat-stream-state-tail state)) positions))
           (new nil) (changed nil) (reconcile nil) (reorder nil))
      (when epoch (setf (chat-stream-state-epoch state) epoch))
      (when event
        (setf (chat-status-text app) (if (getf event :truncated) "Transcript · recent history" "Transcript")))
      (dolist (uid (getf event :removed))
        (let ((m (gethash uid index)))
          (when m
            (remhash uid index)
            (remhash m positions)
            (remhash m widgets)
            (setf reconcile t))))
      (dolist (entry entries)
        (let* ((uid (%ts-entry-field entry :uid :uid))
               (existing (and uid (gethash uid index)))
               (rev (or (%ts-entry-field entry :rev :rev) 1)))
          (when (or (null existing) (> rev (chat-message-rev existing)))
            (let ((projected (project-transcript-stream-entry entry *chat-base-dir*)))
              (cond
                ((null existing)
                 (when (chat-message-uid projected) (setf (gethash uid index) projected))
                 (let ((pos (%ts-entry-field entry :display-pos :display-pos)))
                   (when pos
                     (when (and last (< pos last)) (setf reorder t))
                     (setf last pos (gethash projected positions) pos)))
                 (push projected new))
                (t
                 (setf (chat-message-rev existing) rev
                       (chat-message-status existing) (chat-message-status projected)
                       (chat-message-text existing) (chat-message-text projected)
                       (chat-message-tool-detail existing) (chat-message-tool-detail projected)
                       (chat-message-tool-output existing) (chat-message-tool-output projected)
                       (chat-message-tool-error-p existing) (chat-message-tool-error-p projected)
                       (chat-message-file-refs existing) (chat-message-file-refs projected))
                 (when (gethash existing widgets)
                   (if (eq (chat-message-role existing) :tool)
                       (refresh-moshi-tool-card-for-message app existing)
                       (setf (gethash existing widgets) (build-moshi-chat-message-widget existing)
                             reconcile t)))
                 (setf changed t)))))))
      (when new (append-moshi-chat-messages app (nreverse new) :follow follow :base-dir *chat-base-dir*))
      (when (or reconcile reorder)
        (%reconcile-chat-cards app state follow :reorder reorder))
      (when (or changed reconcile reorder (and reset (null new)))
        (refresh-moshi-chat-ui app :scroll-to-end follow))
      (chat-messages-data app))))

;;; ---------------------------------------------------------------------------
;;; 8b. Auto-Expanding Multi-Line Chat Composer Input (1..*chat-input-max-lines*)
;;; ---------------------------------------------------------------------------

(defparameter *chat-input-max-lines* 6
  "Maximum visible lines CHAT-COMPOSER-INPUT grows to vertically before scrolling internally.")

(defconstant +composer-pad-x+ 6)
(defconstant +composer-pad-y+ 5)

(defclass chat-composer-input (ui-text-input)
  ((placeholder   :initarg :placeholder :initform "Message agent… (Enter send · Shift+Enter newline)"
                  :reader composer-placeholder)
   (wrapped-lines :initform nil :accessor composer-lines-cache)
   (cache-text    :initform nil :accessor composer-cache-text)
   (cache-w       :initform -1  :accessor composer-cache-w)
   (cache-fs      :initform -1  :accessor composer-cache-fs)
   (line-h        :initform 18  :accessor composer-line-h)
   (scroll-line   :initform 0   :accessor composer-scroll-line)
   (last-vis-rows :initform 1   :accessor composer-last-vis-rows)
   (goal-x        :initform nil :accessor composer-goal-x))
  (:default-initargs :value "" :font :ui :min-w 64 :min-h 28)
  (:documentation "Auto-wrapping, vertically auto-expanding multi-line chat input (subclass of UI-TEXT-INPUT, 0 B idle)."))

(defmethod ui-pointer-action ((n chat-composer-input) (button (eql 272)))
  (values :select "Place cursor or select message text"))

(defmethod ui-repeatable-key-p ((n chat-composer-input) ks mods)
  (and (zerop (logand mods #x48))
       (or (<= #x20 ks #x7e)
           (member ks '(#xff08 #xffff #xff51 #xff52 #xff53 #xff54)))))

(defun %composer-wrap-text (text max-w font)
  "Wrap TEXT across explicit #\\Newline boundaries and soft word/char wraps to fit MAX-W.
Returns a list of (START END SLICE) triples where indices are into TEXT."
  (let* ((s (if (stringp text) text ""))
         (len (length s))
         (limit (max 40 max-w))
         (out nil)
         (p 0))
    (flet ((wrap-segment (seg-start seg-end)
             (if (= seg-start seg-end)
                 (push (list seg-start seg-end "") out)
                 (let ((cur seg-start))
                   (loop while (< cur seg-end) do
                     (let* ((slice (subseq s cur seg-end))
                            (sw (measure-text slice :font font)))
                       (if (<= sw limit)
                           (progn
                             (push (list cur seg-end slice) out)
                             (setf cur seg-end))
                           ;; Binary search longest prefix fitting LIMIT, then back up to word space.
                           (let ((lo 1) (hi (- seg-end cur)))
                             (loop while (< lo hi)
                                   for mid = (ash (+ lo hi 1) -1) do
                                     (if (<= (measure-text (subseq s cur (+ cur mid)) :font font) limit)
                                         (setf lo mid)
                                         (setf hi (1- mid))))
                             (let* ((hard-end (+ cur (max 1 lo)))
                                    (sp (position #\Space s :start cur :end hard-end :from-end t))
                                    (brk (if (and sp (> sp cur)) (1+ sp) hard-end)))
                               (push (list cur brk (subseq s cur brk)) out)
                               (setf cur brk))))))))))
      (loop
        (let ((nl (position #\Newline s :start p)))
          (if nl
              (progn
                (wrap-segment p nl)
                (setf p (1+ nl))
                (when (= p len)
                  (push (list len len "") out)
                  (return)))
              (progn
                (wrap-segment p len)
                (return))))))
    (nreverse out)))

(defun %composer-ensure-wrap (n &optional avail-w)
  (let* ((val (ui-value n))
         (font (generix.ui::text-input-font n))
         (sz (if (boundp 'generix.canvas:*ui-font-size*)
                 (the fixnum generix.canvas:*ui-font-size*)
                 13))
         (raw-w (or avail-w (and (plusp (ui-w n)) (ui-w n)) 360))
         (inner-w (max 48 (- raw-w (* 2 +composer-pad-x+) 2))))
    (when (or (not (eq val (composer-cache-text n)))
              (/= inner-w (composer-cache-w n))
              (/= sz (composer-cache-fs n)))
      (let ((lh (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font font)
                  (declare (ignore _cw _asc))
                  (max 16 (+ ch 4)))))
        (setf (composer-lines-cache n) (%composer-wrap-text val inner-w font)
              (composer-cache-text n) val
              (composer-cache-w n) inner-w
              (composer-cache-fs n) sz
              (composer-line-h n) lh)))
    (composer-lines-cache n)))

(defun chat-composer-visual-lines (input)
  "Return the current wrapped visual lines of INPUT as a list of strings."
  (mapcar #'third (%composer-ensure-wrap input)))

(defun chat-composer-line-count (input)
  "Return the current wrapped visual line count of INPUT (>= 1)."
  (max 1 (length (%composer-ensure-wrap input))))

(defun %composer-cursor-line-and-x (n pos &optional canvas)
  "Locate character index POS in wrapped lines; return (VALUES line-idx start end px)."
  (let* ((lines (%composer-ensure-wrap n))
         (font (generix.ui::text-input-font n))
         (sfp (if canvas (generix.canvas:canvas-scale-fp canvas) (generix.ui::input-last-scale-fp n)))
         (total (length lines)))
    (loop for entry in lines for li from 0
          for st = (first entry)
          for en = (second entry)
          for sl = (third entry)
          when (or (and (<= st pos) (< pos en))
                   (and (= pos en)
                        (or (= li (1- total))
                            (< en (first (nth (1+ li) lines))))))
            do (let* ((rel (max 0 (min (- pos st) (length sl))))
                      (px (if (zerop rel)
                              0
                              (measure-text-at-scale sl sfp :font font :end rel))))
                 (return-from %composer-cursor-line-and-x (values li st en px))))
    (let* ((last-idx (max 0 (1- total)))
           (entry (nth last-idx lines))
           (sl (if entry (third entry) "")))
      (values last-idx (if entry (first entry) 0) (if entry (second entry) 0)
              (if (plusp (length sl))
                  (generix.canvas:measure-text-at-scale sl sfp :font font)
                  0)))))

(defun %composer-index-in-line (n entry target-px)
  "Binary search character index inside wrapped line ENTRY closest to TARGET-PX."
  (destructuring-bind (st en sl) entry
    (let* ((len (length sl))
           (font (generix.ui::text-input-font n))
           (sfp (generix.ui::input-last-scale-fp n))
           (lo 0) (hi len)
           (two-px (* 2 (max 0 target-px))))
      (loop while (< lo hi)
            for mid = (ash (+ lo hi) -1)
            for w0 = (if (zerop mid) 0
                         (measure-text-at-scale sl sfp :font font :end mid))
            for w1 = (measure-text-at-scale sl sfp :font font :end (1+ mid))
            do (if (< two-px (+ w0 w1))
                   (setf hi mid)
                   (setf lo (1+ mid))))
      (min en (+ st lo)))))

(defun %composer-keep-cursor-visible (n)
  (let* ((lines (%composer-ensure-wrap n))
         (total (max 1 (length lines)))
         (vis (min *chat-input-max-lines* total)))
    (multiple-value-bind (li) (%composer-cursor-line-and-x n (generix.ui::text-cursor n))
      (let ((sl (composer-scroll-line n)))
        (when (< li sl) (setf sl li))
        (when (>= li (+ sl vis)) (setf sl (- li vis -1)))
        (setf (composer-scroll-line n) (max 0 (min sl (max 0 (- total vis)))))))))

(defun %composer-sync-height (n)
  (let* ((lines (%composer-ensure-wrap n))
         (vis (min *chat-input-max-lines* (max 1 (length lines)))))
    (%composer-keep-cursor-visible n)
    (unless (= vis (composer-last-vis-rows n))
      (setf (composer-last-vis-rows n) vis)
      (ui-invalidate n :layout t)
      (let ((root (ui-root-of n)))
        (when root
          (ui-repair-root root)
          (ui-invalidate root :layout t))))))

(defmethod (setf ui-value) :after (value (n chat-composer-input))
  (declare (ignore value))
  (setf (composer-goal-x n) nil)
  (%composer-sync-height n))

(defmethod ui-measure ((n chat-composer-input) w h)
  (declare (ignore h))
  (let* ((avail (if (and (integerp w) (> w 64)) w (if (plusp (ui-w n)) (ui-w n) 360)))
         (lines (%composer-ensure-wrap n avail))
         (vis (min *chat-input-max-lines* (max 1 (length lines))))
         (lh (composer-line-h n))
         (pref-h (max 28 (+ (* vis lh) (* 2 +composer-pad-y+)))))
    (setf (composer-last-vis-rows n) vis)
    (values (max (ui-min-w n) 64) pref-h)))

(defmethod ui-layout ((n chat-composer-input) x y w h)
  (declare (ignore x y h))
  (%composer-ensure-wrap n w)
  (%composer-keep-cursor-visible n))

(defmethod ui-handle-scroll ((n chat-composer-input) dx dy discrete)
  (declare (ignore dx discrete))
  (let* ((total (max 1 (length (%composer-ensure-wrap n))))
         (vis (min *chat-input-max-lines* total)))
    (when (> total vis)
      (let* ((step (cond ((plusp dy) 1) ((minusp dy) -1) (t 0)))
             (next (max 0 (min (- total vis) (+ (composer-scroll-line n) step)))))
        (unless (= next (composer-scroll-line n))
          (setf (composer-scroll-line n) next)
          (ui-invalidate n)))
      t)))

(defun %composer-first-row (n total visible)
  (max 0 (min (composer-scroll-line n) (- total visible))))

(defmethod ui-handle-pointer ((n chat-composer-input) phase x y button mods)
  (when (or (and (= button 272) (eq phase :press))
            (and (eq n generix.ui::*captured-target*) (eq phase :motion)))
    (let* ((lines (%composer-ensure-wrap n))
           (total (length lines))
           (vis (min *chat-input-max-lines* total))
           (first (%composer-first-row n total vis))
           (rel-y (max 0 (- y (ui-y n) +composer-pad-y+)))
           ;; Padding belongs to the nearest painted row. A captured drag
           ;; outside the widget can still extend into the next hidden line.
           (row (floor rel-y (composer-line-h n)))
           (limit (if (< y (+ (ui-y n) (ui-h n))) (1- vis) (- total first 1)))
           (entry (nth (+ first (min limit row)) lines))
           (px (max 0 (- x (ui-x n) +composer-pad-x+)))
           (idx (if entry (%composer-index-in-line n entry px) 0)))
      (setf (composer-goal-x n) nil)
      (ui-text-set-caret n idx (or (eq phase :motion) (logbitp 0 mods)))
      (%composer-keep-cursor-visible n)
      (values t (when (eq phase :press) n)))))

(defun %composer-word-left (s pos)
  (let ((i (max 0 (min pos (length s)))))
    (loop while (and (plusp i) (not (alphanumericp (char s (1- i))))) do (decf i))
    (loop while (and (plusp i) (alphanumericp (char s (1- i)))) do (decf i))
    i))

(defun %composer-word-right (s pos)
  (let ((len (length s)) (i (max 0 (min pos (length s)))))
    (loop while (and (< i len) (alphanumericp (char s i))) do (incf i))
    (loop while (and (< i len) (not (alphanumericp (char s i)))) do (incf i))
    i))

(defmethod ui-handle-key ((n chat-composer-input) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let* ((shift (logbitp 0 mods))
           (ctrl (logbitp 2 mods))
           (alt (logbitp 3 mods))
           (pos (generix.ui::text-cursor n))
           (anc (generix.ui::text-anchor n))
           (s (ui-value n))
           (len (length s)))
      (cond
        ;; Shift+Enter, Alt+Enter, or Ctrl+J -> insert literal newline & expand!
        ((or (and (member ks '(#xff0d #xff8d)) (or shift alt))
             (and ctrl (member ks '(#x6a #x4a))))
         (setf (composer-goal-x n) nil)
         (generix.ui::text-replace n (string #\Newline))
         t)
        ;; Plain Enter -> send message!
        ((member ks '(#xff0d #xff8d))
         (setf (composer-goal-x n) nil)
         (generix.ui::notify-control n)
         t)
        ;; Ctrl+A -> select all
        ((and ctrl (member ks '(#x61 #x41)) (not shift))
         (setf (composer-goal-x n) nil
               (generix.ui::text-anchor n) 0)
         (generix.ui::text-move n len t)
         (%composer-keep-cursor-visible n)
         t)
        ;; Ctrl+C -> copy selection
        ((and ctrl (member ks '(#x63 #x43)))
         (when (/= pos anc)
           (%chat-copy-to-clipboard (subseq s (min pos anc) (max pos anc))))
         t)
        ;; Ctrl+X -> cut selection
        ((and ctrl (member ks '(#x78 #x58)))
         (when (and (/= pos anc) (%chat-copy-to-clipboard (subseq s (min pos anc) (max pos anc))))
           (generix.ui::text-replace n ""))
         t)
        ;; Ctrl+V -> paste (preserving newlines!)
        ((and ctrl (member ks '(#x76 #x56)))
         (let ((clip (and generix.ui::*input-engine*
                          (ignore-errors
                            (generix.hal:backend-clipboard-get
                             (generix.tier1:engine-backend generix.ui::*input-engine*))))))
           (when (and (stringp clip) (plusp (length clip)))
             (let ((clean (remove #\Return clip)))
               (setf (composer-goal-x n) nil)
               (generix.ui::text-replace n clean))))
         t)
        ;; Ctrl+W -> rubout word
        ((and ctrl (member ks '(#x77 #x57)))
         (setf (composer-goal-x n) nil)
         (when (= pos anc)
           (generix.ui::text-move n (%composer-word-left s pos) t))
         (generix.ui::text-replace n "")
         t)
        ;; Ctrl+U -> kill to start of current line
        ((and ctrl (member ks '(#x75 #x55)))
         (setf (composer-goal-x n) nil)
         (multiple-value-bind (li st) (%composer-cursor-line-and-x n pos)
           (declare (ignore li))
           (setf (generix.ui::text-anchor n) st)
           (generix.ui::text-replace n ""))
         t)
        ;; Ctrl+K -> toggle Side2 thread fuzzy finder (or kill to end of line if standalone)
        ((and ctrl (not alt) (member ks '(#x6b #x4b)))
         (unless (and (fboundp 'side2-handle-finder-shortcut)
                      (funcall 'side2-handle-finder-shortcut n))
           (setf (composer-goal-x n) nil)
           (multiple-value-bind (li st en) (%composer-cursor-line-and-x n pos)
             (declare (ignore li st))
             (setf (generix.ui::text-anchor n) en)
             (generix.ui::text-replace n "")))
         t)
        ;; Up / Down -> navigate wrapped visual lines preserving horizontal pixel column
        ((member ks '(#xff52 #xff54))
         (let ((lines (%composer-ensure-wrap n)))
           (multiple-value-bind (li st en px) (%composer-cursor-line-and-x n pos)
             (declare (ignore st en))
             (let* ((gx (or (composer-goal-x n) (setf (composer-goal-x n) px)))
                    (next-li (if (= ks #xff52) (1- li) (1+ li))))
               (cond
                 ((<= 0 next-li (1- (length lines)))
                  (generix.ui::text-move n (%composer-index-in-line n (nth next-li lines) gx) shift))
                 ((= ks #xff52) (generix.ui::text-move n 0 shift))
                 (t (generix.ui::text-move n len shift)))
               (%composer-keep-cursor-visible n))))
         t)
        ;; Home / End (visual line; Ctrl+Home/End for full buffer)
        ((= ks #xff50)
         (setf (composer-goal-x n) nil)
         (if ctrl
             (generix.ui::text-move n 0 shift)
             (multiple-value-bind (li st) (%composer-cursor-line-and-x n pos)
               (declare (ignore li))
               (generix.ui::text-move n st shift)))
         (%composer-keep-cursor-visible n)
         t)
        ((= ks #xff57)
         (setf (composer-goal-x n) nil)
         (if ctrl
             (generix.ui::text-move n len shift)
             (multiple-value-bind (li st en) (%composer-cursor-line-and-x n pos)
               (declare (ignore li st))
               (generix.ui::text-move n en shift)))
         (%composer-keep-cursor-visible n)
         t)
        ;; Left / Right (with Ctrl for word jump)
        ((= ks #xff51)
         (setf (composer-goal-x n) nil)
         (generix.ui::text-move n (if ctrl (%composer-word-left s pos) (1- pos)) shift)
         (%composer-keep-cursor-visible n)
         t)
        ((= ks #xff53)
         (setf (composer-goal-x n) nil)
         (generix.ui::text-move n (if ctrl (%composer-word-right s pos) (1+ pos)) shift)
         (%composer-keep-cursor-visible n)
         t)
        ;; Backspace / Delete
        ((member ks '(#xff08 #xffff))
         (setf (composer-goal-x n) nil)
         (when (= pos anc)
           (generix.ui::text-move n (+ pos (if (= ks #xff08) -1 1)) t))
         (generix.ui::text-replace n "")
         t)
        ((and (zerop (logand mods #x4c)) (generix.hal:keysym-character ks))
         (setf (composer-goal-x n) nil)
         (generix.ui::text-replace n (string (generix.hal:keysym-character ks)))
         t)
        (t nil)))))

(defmethod ui-render ((n chat-composer-input) c theme root)
  (setf (generix.ui::input-last-scale-fp n) (generix.canvas:canvas-scale-fp c))
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root))
         (w (ui-w n)) (h (ui-h n))
         (font (generix.ui::text-input-font n))
         (sfp (generix.canvas:canvas-scale-fp c))
         (lines (%composer-ensure-wrap n w))
         (total (max 1 (length lines)))
         (vis (min *chat-input-max-lines* total))
         (sl (%composer-first-row n total vis))
         (lh (composer-line-h n))
         (focused (eq (ui-focused-node root) n))
         (val (ui-value n))
         (pos (generix.ui::text-cursor n))
         (anc (generix.ui::text-anchor n))
         (sel-lo (min pos anc))
         (sel-hi (max pos anc))
         (pad-x +composer-pad-x+)
         (pad-y +composer-pad-y+)
         (r (theme-chrome-ramp theme)))
    (canvas-fill-rect c x y w h (theme-well-base theme))
    (if (litho-theme-p theme)
        (canvas-stroke-rect c x y w h (if focused 2 1)
                            (if focused (theme-signal-accent theme) (bevel-ramp-lo r)))
        (generix.ui::paint-bevel c x y w h (theme-well-base theme)
                                 (bevel-ramp-lo r) (bevel-ramp-hi r) :bevel 1))
    (generix.ui::with-widget-clip (c (+ x 3) (+ y 3) (max 0 (- w 8)) (max 0 (- h 6)))
      (if (zerop (length val))
          (progn
            (canvas-draw-text c (composer-placeholder n) (+ x pad-x) (+ y pad-y)
                              (%chat-color theme :composer-ph) :font font)
            (when focused
              (canvas-fill-rect c (+ x pad-x) (+ y pad-y) 2 (max 12 (- lh 3))
                                (theme-well-fg theme))))
          (let ((tail (nthcdr sl lines)))
            (loop for entry in tail for vi from 0 below vis
                  for st = (first entry)
                  for en = (second entry)
                  for slice = (third entry)
                  for ly = (+ y pad-y (* vi lh)) do
                    ;; Selection highlight across wrapped lines
                    (when (and (/= sel-lo sel-hi) (< sel-lo en) (> sel-hi st))
                      (let* ((a (max 0 (- sel-lo st)))
                             (b (min (length slice) (- sel-hi st)))
                             (x0 (if (zerop a) 0
                                     (measure-text-at-scale slice sfp :font font :end a)))
                             (x1 (if (zerop b) 0
                                     (measure-text-at-scale slice sfp :font font :end b))))
                        (canvas-fill-rect c (+ x pad-x x0) ly (max 2 (- x1 x0)) (max 12 (- lh 2))
                                          (theme-search-bg theme))))
                    (when (plusp (length slice))
                      (canvas-draw-text c slice (+ x pad-x) ly (theme-well-fg theme) :font font)))
            (when focused
              (multiple-value-bind (li _st _en px) (%composer-cursor-line-and-x n pos c)
                (declare (ignore _st _en))
                (when (<= sl li (+ sl vis -1))
                  (let ((cy (+ y pad-y (* (- li sl) lh))))
                    (canvas-fill-rect c (+ x pad-x px) cy 2 (max 12 (- lh 3))
                                      (theme-well-fg theme)))))))))
    ;; Subtle scrollbar indicator on right edge when text exceeds *chat-input-max-lines*
    (when (> total vis)
      (let* ((track-h (max 8 (- h 8)))
             (thumb-h (max 8 (floor (* track-h vis) total)))
             (thumb-y (+ y 4 (floor (* (- track-h thumb-h) sl) (max 1 (- total vis))))))
        (canvas-fill-rect c (+ x w -4) thumb-y 2 thumb-h (%chat-color theme :rail-thumb))))))

(defparameter *prompt-custom-input-max-lines* 5
  "Maximum visible wrapped lines SIDE2-PROMPT-CUSTOM-INPUT grows to before scrolling internally.")

(defclass side2-prompt-custom-input (chat-composer-input)
  ((max-lines :initarg :max-lines :initform *prompt-custom-input-max-lines*
              :accessor prompt-input-max-lines))
  (:default-initargs :value "" :font :ui :min-w 80 :min-h 28
                     :placeholder "Other / custom reply… (Shift+Enter newline · Ctrl+Enter submit)")
  (:documentation "Multiline auto-wrapping custom reply input for Side2 Prompt V2 sheets (surface-aware tokens, 0 B steady-state render)."))

(defun make-side2-prompt-custom-input (&key (id :prompt-custom-input) (value "")
                                         placeholder (enabled-p t) on-change action)
  "Construct a SIDE2-PROMPT-CUSTOM-INPUT pre-populated with VALUE without firing ON-CHANGE."
  (let* ((ph (if (and (stringp placeholder) (plusp (length placeholder)))
                 placeholder
                 "Other / custom reply… (Shift+Enter newline · Ctrl+Enter submit)"))
         (initial (if (stringp value) value ""))
         (node (make-instance 'side2-prompt-custom-input
                              :id id
                              :value initial
                              :placeholder ph
                              :enabled-p (not (null enabled-p))
                              :on-change on-change
                              :action action
                              :weight 1)))
    (setf (generix.ui::text-cursor node) (length initial)
          (generix.ui::text-anchor node) (length initial))
    node))

(defmethod ui-measure :around ((n side2-prompt-custom-input) w h)
  (let ((*chat-input-max-lines* (prompt-input-max-lines n)))
    (call-next-method)))

(defmethod ui-layout :around ((n side2-prompt-custom-input) x y w h)
  (let ((*chat-input-max-lines* (prompt-input-max-lines n)))
    (call-next-method)))

(defmethod ui-handle-scroll :around ((n side2-prompt-custom-input) dx dy discrete)
  (let ((*chat-input-max-lines* (prompt-input-max-lines n)))
    (call-next-method)))

(defmethod ui-handle-pointer :around ((n side2-prompt-custom-input) phase x y button mods)
  (let ((*chat-input-max-lines* (prompt-input-max-lines n)))
    (call-next-method)))

(defmethod (setf ui-value) :around (value (n side2-prompt-custom-input))
  (let ((*chat-input-max-lines* (prompt-input-max-lines n)))
    (call-next-method)))

(defmethod ui-handle-key :around ((n side2-prompt-custom-input) kc ks mods state)
  (when (= state 1)
    (unless (ui-enabled-p n)
      (return-from ui-handle-key nil))
    ;; Esc and Tab/Shift+Tab bubble up to SIDE2-PROMPT-SHEET (minimize / step / focus).
    (when (member ks '(#xff1b #xff09 #xfe20))
      (return-from ui-handle-key nil))
    (let ((*chat-input-max-lines* (prompt-input-max-lines n)))
      (call-next-method))))

(defmethod ui-render ((n side2-prompt-custom-input) c theme root)
  (let ((*chat-input-max-lines* (prompt-input-max-lines n)))
    (setf (generix.ui::input-last-scale-fp n) (generix.canvas:canvas-scale-fp c))
    (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root))
           (w (ui-w n)) (h (ui-h n))
           (font (generix.ui::text-input-font n))
           (sfp (generix.canvas:canvas-scale-fp c))
           (lines (%composer-ensure-wrap n w))
           (total (max 1 (length lines)))
           (vis (min *chat-input-max-lines* total))
           (sl (%composer-first-row n total vis))
           (lh (composer-line-h n))
           (enabled (ui-enabled-p n))
           (focused (and enabled (eq (ui-focused-node root) n)))
           (val (ui-value n))
           (pos (generix.ui::text-cursor n))
           (anc (generix.ui::text-anchor n))
           (sel-lo (min pos anc))
           (sel-hi (max pos anc))
           (pad-x +composer-pad-x+)
           (pad-y +composer-pad-y+)
           (r (theme-chrome-ramp theme))
           (muted-fg (theme-semantic-fg theme :muted :surface :well))
           (text-fg (if enabled (theme-well-fg theme) muted-fg)))
      (canvas-fill-rect c x y w h (theme-well-base theme))
      (if (litho-theme-p theme)
          (canvas-stroke-rect c x y w h (if focused 2 1)
                              (if focused (theme-signal-accent theme) (theme-rule-muted theme)))
          (generix.ui::paint-bevel c x y w h (theme-well-base theme)
                                   (bevel-ramp-lo r) (bevel-ramp-hi r) :bevel 1))
      (generix.ui::with-widget-clip (c (+ x 3) (+ y 3) (max 0 (- w 8)) (max 0 (- h 6)))
        (if (zerop (length val))
            (progn
              (canvas-draw-text c (composer-placeholder n) (+ x pad-x) (+ y pad-y)
                                muted-fg :font font)
              (when focused
                (canvas-fill-rect c (+ x pad-x) (+ y pad-y) 2 (max 12 (- lh 3))
                                  (theme-well-fg theme))))
            (let ((tail (nthcdr sl lines)))
              (loop for entry in tail for vi from 0 below vis
                    for st = (first entry)
                    for en = (second entry)
                    for slice = (third entry)
                    for ly = (+ y pad-y (* vi lh)) do
                      (when (and (/= sel-lo sel-hi) (< sel-lo en) (> sel-hi st))
                        (let* ((a (max 0 (- sel-lo st)))
                               (b (min (length slice) (- sel-hi st)))
                               (x0 (if (zerop a) 0
                                       (measure-text-at-scale slice sfp :font font :end a)))
                               (x1 (if (zerop b) 0
                                       (measure-text-at-scale slice sfp :font font :end b))))
                          (canvas-fill-rect c (+ x pad-x x0) ly (max 2 (- x1 x0)) (max 12 (- lh 2))
                                            (theme-search-bg theme))))
                      (when (plusp (length slice))
                        (canvas-draw-text c slice (+ x pad-x) ly text-fg :font font)))
              (when focused
                (multiple-value-bind (li _st _en px) (%composer-cursor-line-and-x n pos c)
                  (declare (ignore _st _en))
                  (when (<= sl li (+ sl vis -1))
                    (let ((cy (+ y pad-y (* (- li sl) lh))))
                      (canvas-fill-rect c (+ x pad-x px) cy 2 (max 12 (- lh 3))
                                        (theme-well-fg theme)))))))))
      (when (> total vis)
        (let* ((track-h (max 8 (- h 8)))
               (thumb-h (max 8 (floor (* track-h vis) total)))
               (thumb-y (+ y 4 (floor (* (- track-h thumb-h) sl) (max 1 (- total vis))))))
          (canvas-fill-rect c (+ x w -4) thumb-y 2 thumb-h
                            (if (litho-theme-p theme) (theme-rule-muted theme) (bevel-ramp-lo r))))))))

(defun build-moshi-chat-pane (app)
  "Build the elevated Moshi-inspired Chat view inside :TERMINAL."
  (let* ((pill (control app 'chat-session-pill :chat-session-pill))
         (tools-btn (control app 'ui-button :chat-tools-toggle :label "TOOLS (0) ▾"
                             :font :ui-small :enabled-p nil
                             :action (lambda (node) (declare (ignore node))
                                       (chat-toggle-all-tools app))))
         (think-btn (control app 'ui-button :chat-thinking-toggle :label "THINK (0) ▾"
                             :font :ui-small :visible-p nil :enabled-p nil
                             :action (lambda (node) (declare (ignore node))
                                       (chat-toggle-all-thinking app))))
         (tail-btn (control app 'ui-button :chat-tail-btn :label "↓ TAIL" :font :ui-small
                            :action (lambda (node) (declare (ignore node))
                                      (let ((scroll (widget app :chat-scroll))
                                            (rail (widget app :chat-minimap)))
                                        (when scroll
                                          (setf (ui-scroll-y scroll) 1000000)
                                          (ui-invalidate scroll :layout t))
                                        (when rail (ui-invalidate rail))))))
         (stop-btn (control app 'ui-button :chat-stop-btn :label "STOP" :font :ui-small
                            :visible-p nil :enabled-p nil
                            :action (lambda (node) (declare (ignore node))
                                      (chat-stop-agent app))))
         (status (control app 'ui-label :chat-status :text "Chat view"
                          :font :ui-small :color-role :muted :shrink-p t))
         (header (control app 'chat-header-bar :chat-header
                          :children (list (make-instance 'ui-hstack :padding 0 :gap 4
                                                         :children (list pill tools-btn think-btn tail-btn stop-btn))
                                          status)))
         (messages (control app 'ui-vstack :chat-messages :padding 8 :gap 8))
         (scroll (control app 'flex-scroll-view :chat-scroll :weight 1 :well-p t
                          :children (list messages)))
         (minimap (control app 'chat-minimap-rail :chat-minimap
                           :scroll-view scroll :messages-box messages))
         (viewport-row (make-instance 'ui-hstack :padding 0 :gap 2 :weight 1
                                      :children (list scroll minimap)))
         (prompt-bar (control app 'chat-approval-card :chat-prompt-bar :visible-p nil))
         (input (control app 'chat-composer-input :chat-input :weight 1 :font :ui
                         :action (lambda (node) (declare (ignore node)) (send-chat-input app))))
         (send-btn (control app 'ui-button :chat-send :label "SEND" :primary t
                            :action (lambda (node) (declare (ignore node)) (send-chat-input app))))
         (send-col (make-instance 'ui-vstack :padding 0 :gap 0
                                  :children (list (make-instance 'ui-node :weight 1 :min-w 0 :min-h 0)
                                                  send-btn))))
    (control app 'ui-vstack :chat-pane :weight 1 :padding 0 :gap 2 :visible-p nil
             :children (list header viewport-row prompt-bar (ui-row input send-col)))))

;;; ---------------------------------------------------------------------------
;;; 9. Inline Fuzzy Finder Overlay for Side2 Threads / Chats (0 B idle)
;;; ---------------------------------------------------------------------------

(defparameter *side2-finder-max-rows* 10
  "Maximum visible result rows in the inline Side2 fuzzy finder.")

(defparameter *side2-finder-filters*
  '((:all   "ALL"       "All items")
    (:agent "AGENTS @"  "AI agents (@)")
    (:shell "SHELLS $"  "Shells ($)")
    (:tab   "TABS #"    "Tabs (#)")
    (:space "SPACES /"  "Spaces (/)")
    (:host  "HOSTS :"   "Fleet hosts (:)"))
  "Ordered category filter specs for the Side2 Mission Control fuzzy finder.")

(defclass side2-finder-panel (ui-vstack)
  ((owner-app      :initarg :owner-app :reader finder-panel-app)
   (candidates     :initform nil :accessor finder-panel-candidates)
   (selected-index :initform 0   :accessor finder-panel-selected-index)
   (active-filter  :initform :all :accessor finder-panel-filter)
   (total-count    :initform 0   :accessor finder-panel-total-count)
   (prev-focus     :initform nil :accessor finder-panel-prev-focus))
  (:default-initargs :padding 6 :gap 4 :visible-p nil)
  (:documentation "Hidden-by-default inline fuzzy finder overlay sitting above :TABS (0 B idle when closed)."))

(defmethod ui-render :around ((n side2-finder-panel) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n side2-finder-panel) c theme root)
  (let ((x (ui-draw-x n root))
        (y (ui-draw-y n root))
        (w (ui-w n))
        (h (ui-h n)))
    (canvas-fill-rect c x y w h (%chat-color theme :finder-bg))
    (canvas-stroke-rect c x y w h 1 (%chat-color theme :finder-border))
    (canvas-fill-rect c x y w 2 (%chat-color theme :finder-accent))))

(defclass side2-finder-input (ui-text-input)
  ((owner-app   :initarg :owner-app :reader finder-input-app)
   (placeholder :initarg :placeholder
                :initform "Find agent, shell, tab, space, host… (@ $ # / : filters, Tab category, Enter jump)"
                :reader finder-input-placeholder))
  (:default-initargs :value "" :font :ui :weight 1 :min-w 120)
  (:documentation "Search input for the inline Side2 universal fuzzy finder."))

(defmethod ui-render :after ((n side2-finder-input) c theme root)
  (when (zerop (length (ui-value n)))
    (let* ((x (ui-draw-x n root))
           (y (ui-draw-y n root))
           (w (ui-w n))
           (h (ui-h n))
           (ty (+ y (max 2 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2)))))
      (with-widget-clip (c (+ x 5) y (max 0 (- w 10)) h)
        (canvas-draw-text c (finder-input-placeholder n) (+ x 6) ty
                          (%chat-color theme :composer-ph) :font :ui)))))

(defclass side2-finder-row (ui-node)
  ((owner-panel :initarg :owner-panel :reader finder-row-panel)
   (row-index   :initarg :row-index   :initform 0 :reader finder-row-index)
   (kind        :initarg :kind        :initform :agent :reader finder-row-kind)
   (object      :initarg :object      :initform nil :reader finder-row-object)
   (terminal    :initarg :terminal    :initform nil :reader finder-row-terminal)
   (candidate   :initarg :candidate   :initform nil :reader finder-row-candidate)
   (badge       :initarg :badge       :initform "" :reader finder-row-badge)
   (name        :initarg :name        :initform "" :reader finder-row-name)
   (subtitle    :initarg :subtitle    :initform "" :reader finder-row-subtitle)
   (status      :initarg :status      :initform nil :reader finder-row-status)
   (badge-w     :initform 36          :accessor finder-row-badge-w)
   (name-w      :initform 40          :accessor finder-row-name-w)
   (cached-gen  :initform nil         :accessor finder-row-cached-gen))
  (:default-initargs :min-w 120 :min-h 26)
  (:documentation "Clickable candidate row inside :SIDE2-FINDER-RESULTS (0 B render)."))

(defmethod ui-pointer-action ((n side2-finder-row) (button (eql 272)))
  (values :activate
          (case (finder-row-kind n)
            (:tab   "Jump to tab")
            (:space "Jump to space")
            (:host  "Jump to fleet host")
            (:shell "Jump to shell")
            (otherwise "Jump to agent / terminal"))))

(defmethod ui-measure ((n side2-finder-row) w h)
  (declare (ignore h))
  (values (max 120 (if (integerp w) w 240)) (max 26 (ui-control-height))))

(defun %finder-kind-badge-color (kind theme)
  "Return RGBA accent color for finder row KIND badge (0 B)."
  (case kind
    (:agent (%chat-color theme :finder-accent))
    (:shell (theme-ok-fg theme))
    (:tab   (theme-warn-fg theme))
    (:space (theme-syn-kw theme))
    (:host  (theme-syn-num theme))
    (otherwise (theme-muted-fg theme))))

(defmethod ui-render ((n side2-finder-row) c theme root)
  (let ((gen (theme-generation)))
    (unless (eql gen (finder-row-cached-gen n))
      (setf (finder-row-badge-w n) (if (plusp (length (finder-row-badge n)))
                                       (measure-text (finder-row-badge n) :font :mono-small)
                                       0)
            (finder-row-name-w n) (measure-text (finder-row-name n) :font :ui-bold)
            (finder-row-cached-gen n) gen)))
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (panel (finder-row-panel n))
         (selected (eql (finder-row-index n) (finder-panel-selected-index panel)))
         (hovered (eq n (ui-hovered-node root)))
         (dot (finder-row-status n))
         (glyph (when dot (side2-status-glyph dot)))
         (badge (finder-row-badge n))
         (badge-w (finder-row-badge-w n))
         (name (finder-row-name n))
         (sub (finder-row-subtitle n))
         (ty (+ y (max 2 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2))))
         (small-ty (+ y (max 2 (floor (- h generix.canvas:*ui-font-size*) 2))))
         (cx (+ x 8)))
    (cond
      (selected
       (canvas-fill-rect c x y w h (%chat-color theme :finder-sel-bg))
       (canvas-fill-rect c x y 3 h (%chat-color theme :finder-accent)))
      (hovered
       (canvas-fill-rect c x y w h (%chat-color theme :finder-hover-bg))))
    (with-widget-clip (c x y w h)
      (when glyph
        (canvas-draw-text c glyph cx ty (%dot-color dot theme nil) :font :mono-small)
        (incf cx 15))
      (when (plusp (length badge))
        (let* ((bw (+ badge-w 10))
               (bh (max 16 (- h 8)))
               (by (+ y (floor (- h bh) 2)))
               (bcol (%finder-kind-badge-color (finder-row-kind n) theme)))
          (canvas-stroke-rect c cx by bw bh 1 bcol)
          (canvas-draw-text c badge (+ cx 5)
                            (+ by (max 1 (floor (- bh (max 9 (- generix.canvas:*ui-font-size* 2))) 2)))
                            bcol :font :mono-small)
          (incf cx (+ bw 8))))
      (when (plusp (length name))
        (canvas-draw-text c name cx ty (theme-well-fg theme) :font :ui-bold)
        (incf cx (+ (finder-row-name-w n) 10)))
      (when (and (plusp (length sub)) (< cx (+ x w -8)))
        (with-widget-clip (c cx y (max 0 (- (+ x w -6) cx)) h)
          (canvas-draw-text c sub cx small-ty (theme-muted-fg theme) :font :ui-small))))))

(defun %side2-finder-jump (app terminal)
  "Close the finder and switch APP to TERMINAL, preserving :CHAT vs :TERMINAL mode."
  (when (and app terminal)
    (close-side2-finder app :focus nil)
    (setf (term-choice app) terminal)
    (let ((tabs (widget app :tabs))
          (want-view (if (eq (term-view-mode app) :chat) :chat :terminal)))
      (setf (active-view app) want-view)
      (when (and tabs (not (eql (ui-selected-index tabs) *terminal-tab*)))
        (setf (ui-selected-index tabs) *terminal-tab*
              (last-tab app) *terminal-tab*)))
    (show-terminal app terminal)
    (refresh-view-selector app)
    (refresh-terminal app)
    (refresh app)
    (if (eq (term-view-mode app) :chat)
        (focus-chat-input app)
        (focus-terminal app))
    terminal))

(defun %side2-finder-jump-candidate (app cand)
  "Close the finder and jump APP to candidate plist CAND (agent, shell, tab, space, or host)."
  (when (and app cand)
    (let ((kind (or (getf cand :kind) :agent))
          (obj (getf cand :object))
          (term (getf cand :terminal)))
      (case kind
        ((:agent :shell)
         (%side2-finder-jump app (or term obj)))
        ((:tab :space :host)
         (close-side2-finder app :focus nil)
         (when obj
           (pick-tree-row app obj))
         (when term
           (setf (term-choice app) term)
           (let ((tabs (widget app :tabs))
                 (want-view (if (eq (term-view-mode app) :chat) :chat :terminal)))
             (setf (active-view app) want-view)
             (when (and tabs (not (eql (ui-selected-index tabs) *terminal-tab*)))
               (setf (ui-selected-index tabs) *terminal-tab*
                     (last-tab app) *terminal-tab*)))
           (show-terminal app term)
           (refresh-view-selector app)
           (refresh-terminal app)
           (refresh app)
           (if (eq (term-view-mode app) :chat)
               (focus-chat-input app)
               (focus-terminal app)))
         (or obj term))
        (otherwise
         (when term (%side2-finder-jump app term)))))))

(defmethod ui-handle-pointer ((n side2-finder-row) phase x y button mods)
  (declare (ignore x y mods))
  (when (and (eq phase :press) (= button 272)
             (or (finder-row-candidate n) (finder-row-terminal n)))
    (play-sound :click)
    (let ((app (finder-panel-app (finder-row-panel n))))
      (if (finder-row-candidate n)
          (%side2-finder-jump-candidate app (finder-row-candidate n))
          (%side2-finder-jump app (finder-row-terminal n))))
    t))

(defun %side2-finder-filter-btn-id (filter-kw)
  (case filter-kw
    (:all   :side2-finder-filter-all)
    (:agent :side2-finder-filter-agent)
    (:shell :side2-finder-filter-shell)
    (:tab   :side2-finder-filter-tab)
    (:space :side2-finder-filter-space)
    (:host  :side2-finder-filter-host)))

(defun %sync-side2-finder-filter-buttons (app effective-filter)
  (dolist (spec *side2-finder-filters*)
    (let* ((fkw (first spec))
           (btn (widget app (%side2-finder-filter-btn-id fkw))))
      (when btn
        (setf (ui-button-latched-p btn) (eq fkw effective-filter))))))

(defun %set-side2-finder-filter (app filter-kw &key (refocus t))
  (let ((panel (widget app :side2-finder-panel))
        (input (widget app :side2-finder-input)))
    (when panel
      (setf (finder-panel-filter panel) filter-kw
            (finder-panel-selected-index panel) 0)
      (%refresh-side2-finder-results app)
      (when (and refocus input)
        (let* ((body (widget app :body))
               (root (or (and body (ui-root-of body)) (ui-app-root app))))
          (when root (ui-focus root input)))))))

(defun %cycle-side2-finder-filter (app delta)
  (let ((panel (widget app :side2-finder-panel)))
    (when panel
      (let* ((keys (mapcar #'first *side2-finder-filters*))
             (pos (or (position (finder-panel-filter panel) keys) 0))
             (next (nth (mod (+ pos delta) (length keys)) keys)))
        (%set-side2-finder-filter app next :refocus t)))))

(defun %refresh-side2-finder-results (app)
  "Recompute fuzzy-matched candidates from :SIDE2-FINDER-INPUT and rebuild :SIDE2-FINDER-RESULTS."
  (let* ((panel (widget app :side2-finder-panel))
         (input (widget app :side2-finder-input))
         (results (widget app :side2-finder-results))
         (count-lbl (widget app :side2-finder-count)))
    (when (and panel input results)
      (let* ((raw-q (ui-value input))
             (explicit-filter (finder-panel-filter panel))
             (eff-filter (nth-value 0 (%finder-parse-query raw-q explicit-filter)))
             (all (side2-finder-candidates raw-q explicit-filter))
             (total (length all))
             (shown (subseq all 0 (min *side2-finder-max-rows* total)))
             (count (length shown))
             (sel (if (plusp count)
                      (max 0 (min (1- count) (finder-panel-selected-index panel)))
                      0)))
        (setf (finder-panel-candidates panel) shown
              (finder-panel-total-count panel) total
              (finder-panel-selected-index panel) sel)
        (%sync-side2-finder-filter-buttons app eff-filter)
        (when count-lbl
          (setf (ui-label-text count-lbl)
                (if (> total count)
                    (format nil "~D / ~D" count total)
                    (format nil "~D match~:P" total))))
        (ui-rebuild-children
         results
         (if shown
             (loop for cand in shown for idx from 0
                   collect (make-instance 'side2-finder-row
                                          :owner-panel panel
                                          :row-index idx
                                          :kind (or (getf cand :kind) :agent)
                                          :object (getf cand :object)
                                          :terminal (getf cand :terminal)
                                          :candidate cand
                                          :badge (or (getf cand :badge) "")
                                          :name (display-text (getf cand :name) 34)
                                          :subtitle (getf cand :subtitle)
                                          :status (getf cand :status)))
             (list (make-instance 'ui-label :text "No matching shells, agents, tabs, spaces, or hosts"
                                  :font :ui-small :color-role :muted))))
        (ui-invalidate panel :layout t)
        (let* ((body (widget app :body))
               (root (or (and body (ui-root-of body)) (ui-app-root app))))
          (when root
            (ui-repair-root root)
            (ui-invalidate root :layout t)))))))

(defun %side2-finder-move-selection (app delta)
  (let ((panel (widget app :side2-finder-panel)))
    (when panel
      (let ((n (length (finder-panel-candidates panel))))
        (when (plusp n)
          (setf (finder-panel-selected-index panel)
                (mod (+ (finder-panel-selected-index panel) delta) n))
          (ui-invalidate panel))))))

(defmethod ui-handle-key ((n side2-finder-input) kc ks mods state)
  (let ((app (finder-input-app n)))
    (if (= state 1)
        (let ((ctrl (logbitp 2 mods))
              (alt (logbitp 3 mods))
              (shift (logbitp 0 mods)))
          (cond
            ;; Escape -> close finder & restore focus
            ((= ks #xff1b)
             (close-side2-finder app :focus t)
             t)
            ;; Ctrl+K -> close finder
            ((and ctrl (not alt) (member ks '(#x6b #x4b)))
             (close-side2-finder app :focus t)
             t)
            ;; Tab / Shift+Tab / ISO_Left_Tab -> cycle category filter
            ((or (= ks #xff09) (= ks #xfe20))
             (%cycle-side2-finder-filter app (if (or shift (= ks #xfe20)) -1 1))
             t)
            ;; Ctrl+1..6 -> direct category filter
            ((and ctrl (not alt) (<= #x31 ks #x36))
             (let ((spec (nth (- ks #x31) *side2-finder-filters*)))
               (when spec (%set-side2-finder-filter app (first spec) :refocus t)))
             t)
            ;; Enter -> jump to selected match
            ((member ks '(#xff0d #xff8d))
             (let* ((panel (widget app :side2-finder-panel))
                    (cands (and panel (finder-panel-candidates panel)))
                    (sel (and panel (finder-panel-selected-index panel)))
                    (picked (and cands (< sel (length cands)) (nth sel cands))))
               (if picked
                   (%side2-finder-jump-candidate app picked)
                   (close-side2-finder app :focus t)))
             t)
            ;; Up or Ctrl+P -> previous candidate
            ((or (= ks #xff52) (and ctrl (not alt) (member ks '(#x70 #x50))))
             (%side2-finder-move-selection app -1)
             t)
            ;; Down or Ctrl+N -> next candidate
            ((or (= ks #xff54) (and ctrl (not alt) (member ks '(#x6e #x4e))))
             (%side2-finder-move-selection app 1)
             t)
            (t (call-next-method))))
        (call-next-method))))

(defun build-side2-finder-btn (app)
  "Compact FIND button placed in Side2's top toolbar (both compact and classic modes)."
  (control app 'ui-button :side2-find-btn :label "FIND"
           :hint "Fuzzy find shells, agents, tabs, spaces & hosts (Ctrl+K)"
           :action (lambda (node) (declare (ignore node))
                     (toggle-side2-finder app))))

(defun build-side2-finder-panel (app)
  "Build the hidden inline universal fuzzy finder overlay placed above :TABS."
  (let* ((input (control app 'side2-finder-input :side2-finder-input
                         :owner-app app
                         :on-change (lambda (node val)
                                      (declare (ignore node val))
                                      (let ((p (widget app :side2-finder-panel)))
                                        (when p (setf (finder-panel-selected-index p) 0)))
                                      (%refresh-side2-finder-results app))))
         (close-btn (control app 'ui-button :side2-finder-close :label "ESC" :font :ui-small
                             :action (lambda (node) (declare (ignore node))
                                       (close-side2-finder app :focus t))))
         (filter-btns
           (loop for (fkw label hint) in *side2-finder-filters*
                 collect (let ((target-filter fkw))
                           (control app 'ui-button (%side2-finder-filter-btn-id target-filter)
                                    :label label :font :mono-small :min-h 20
                                    :latched (eq target-filter :all) :hint hint
                                    :action (lambda (node)
                                              (declare (ignore node))
                                              (%set-side2-finder-filter app target-filter :refocus t))))))
         (count-lbl (control app 'ui-label :side2-finder-count :text ""
                             :font :mono-small :color-role :muted :weight 1))
         (filter-bar (make-instance 'ui-hstack :padding 0 :gap 3
                                    :children (append filter-btns (list count-lbl))))
         (results (control app 'ui-vstack :side2-finder-results :padding 0 :gap 2)))
    (control app 'side2-finder-panel :side2-finder-panel
             :owner-app app :visible-p nil
             :children (list (make-instance 'ui-hstack :padding 0 :gap 4
                                            :children (list (ui-lbl "FIND:") input close-btn))
                             filter-bar
                             results))))

(defun side2-finder-open-p (target)
  "True when TARGET's inline fuzzy finder overlay is currently open."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-finder-panel))))
    (and panel (not (null (ui-visible-p panel))))))

(defun open-side2-finder (target &optional (initial-query "") (filter :all))
  "Open the inline Side2 universal fuzzy finder on TARGET and focus its search input."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let* ((panel (or (widget app :side2-finder-panel)
                        (let ((mc (widget app :main-col)))
                          (when mc
                            (let ((p (build-side2-finder-panel app)))
                              (ui-rebuild-children mc (cons p (ui-children mc)))
                              p)))))
             (input (widget app :side2-finder-input))
             (body (widget app :body))
             (root (or (and body (ui-root-of body)) (ui-app-root app))))
        (when (and panel input)
          (when (fboundp 'side2-close-add-dialog) (funcall 'side2-close-add-dialog app))
          (when (fboundp 'side2-close-delete-dialog) (funcall 'side2-close-delete-dialog app))
          (when (and root (not (ui-visible-p panel)))
            (setf (finder-panel-prev-focus panel) (ui-focused-node root)))
          (setf (finder-panel-selected-index panel) 0
                (finder-panel-filter panel) (or filter :all)
                (ui-visible-p panel) t
                (ui-value input) (or initial-query ""))
          (ui-text-set-caret input (length (ui-value input)) nil)
          (%refresh-side2-finder-results app)
          (when root
            (ui-repair-root root)
            (ui-invalidate root :layout t)
            (ui-focus root input))
          panel)))))

(defun close-side2-finder (target &key (focus t))
  "Close TARGET's inline Side2 fuzzy finder overlay and optionally restore focus."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let* ((panel (widget app :side2-finder-panel))
             (prev (and panel (finder-panel-prev-focus panel)))
             (body (widget app :body))
             (root (or (and body (ui-root-of body)) (ui-app-root app))))
        (when (and panel (ui-visible-p panel))
          (setf (ui-visible-p panel) nil
                (finder-panel-prev-focus panel) nil)
          (when root
            (ui-repair-root root)
            (ui-invalidate root :layout t))
          (when focus
            (cond
              ((and prev root (eq root (ui-root-of prev)) (ui-visible-p prev) (ui-focusable-p prev))
               (ui-focus root prev))
              ((terminal-shown-p app)
               (if (eq (term-view-mode app) :chat)
                   (focus-chat-input app)
                   (focus-terminal app)))))
          t)))))

(defun toggle-side2-finder (target)
  "Toggle TARGET's inline Side2 fuzzy finder open or closed. Returns T if now open."
  (if (side2-finder-open-p target)
      (progn (close-side2-finder target :focus t) nil)
      (progn (open-side2-finder target) t)))

(defun side2-handle-finder-shortcut (node)
  "Invoke TOGGLE-SIDE2-FINDER for the MISSION-CONTROL-APP owning widget NODE."
  (let ((app (%app-for-ui-node node)))
    (when app
      (toggle-side2-finder app)
      t)))
