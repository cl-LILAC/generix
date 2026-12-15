;;;; First-class Generix Evil + qutebrowser + SPC leader + Doom modeline preset
;;;; for Nyxt 5 (compatible with Nyxt 3/4/5 bridge transport).
;;;; Note: the self-contained `(require :sb-bsd-sockets)` bridge listener section
;;;; lives at the bottom with no extra Nyxt package references so Wave G1-B's
;;;; standalone socket harness can evaluate from `(require :sb-bsd-sockets)` onward.
(in-package #:generix.nyxt-bridge)

(defparameter *generix-nyxt-preset-body*
  "(declaim (ftype (function () t) generix-runtime-dir generix-bridge-socket-path generix-events-socket-path)
         (ftype (function (t) t) generix-within-renderer generix-send-event-sync))

;;; ============================================================================
;;; 1. Active Buffer, Snapshot & Async Reverse Event Push Helpers
;;; ============================================================================

(defvar *generix-push-lock* (sb-thread:make-mutex :name \"Generix Nyxt push\"))
(defvar *generix-push-pending* nil)
(defvar *generix-event-lock* (sb-thread:make-mutex :name \"Generix Nyxt event queue\"))
(defvar *generix-event-queue* nil)
(defvar *generix-event-worker* nil)
(defparameter *generix-event-queue-limit* 32)
(defvar *generix-last-key-stack* nil)

(defun generix-active-buffer ()
  \"Return the live active buffer across Nyxt 3, 4, and 5.\"
  (let* ((cb-fn (find-symbol \"CURRENT-BUFFER\" :nyxt))
         (cw-fn (find-symbol \"CURRENT-WINDOW\" :nyxt))
         (buf-sym (or (find-symbol \"BUFFER\" :nyxt) (find-symbol \"ACTIVE-BUFFER\" :nyxt)))
         (win (and cw-fn (fboundp cw-fn) (ignore-errors (funcall cw-fn)))))
    (or (and cb-fn (fboundp cb-fn) (ignore-errors (funcall cb-fn)))
        (and win buf-sym (slot-exists-p win buf-sym) (slot-boundp win buf-sym)
             (slot-value win buf-sym))
        (first (ignore-errors (nyxt::buffer-list))))))

(defun generix-mode-enabled-p (buf mode-class)
  \"Return T iff MODE-CLASS is currently enabled on BUF (Nyxt 5 mode-p predicates take modes, not buffers).\"
  (and buf
       (not (null (find mode-class (ignore-errors (nyxt:enabled-modes buf))
                        :key (lambda (m) (class-name (class-of m))))))))

(defun generix-clean-string (s n)
  (let ((s (if (stringp s) s \"\")))
    (substitute-if #\\Space (lambda (c) (< (char-code c) 32))
                   (subseq s 0 (min n (length s))))))

(defun generix-buffer-excerpt (buf &key prefer-selection)
  (let ((sel (when prefer-selection
               (ignore-errors
                 (nyxt:ps-eval :buffer buf
                   (ps:chain window (get-selection) (to-string) (trim) (slice 0 480)))))))
    (if (and (stringp sel) (plusp (length sel)))
        (generix-clean-string sel 480)
        (generix-clean-string
         (ignore-errors
           (nyxt:ps-eval :buffer buf
             (ps:chain document body inner-text (slice 0 480))))
         480))))

(defun generix-buffer-row (item bufferp &key include-excerpt prefer-selection)
  (let ((url (ignore-errors (nyxt::render-url (nyxt::url item)))))
    (when (and (stringp url) (<= (length url) 4096) (or bufferp (plusp (length url))))
      (list (if bufferp (princ-to-string (nyxt::id item)) url)
            (generix-clean-string (ignore-errors (nyxt::title item)) 512)
            url
            (if bufferp
                (generix-clean-string
                 (format nil \"~{~(~A~)~^, ~}\"
                         (mapcar (lambda (m) (class-name (class-of m))) (nyxt::modes item)))
                 256)
                \"\")
            (if (and bufferp include-excerpt)
                (generix-buffer-excerpt item :prefer-selection prefer-selection)
                \"\")))))

(defun generix-build-snapshot ()
  (let* ((current (generix-active-buffer))
         (recent (find-symbol \"RECENT-HISTORY-ENTRIES\" :nyxt))
         (legacy (find-symbol \"HISTORY-INITIAL-SUGGESTIONS\" :nyxt))
         (bm-pkg (find-package \"NYXT/MODE/BOOKMARK\"))
         (bm-fn (and bm-pkg (find-symbol \"BOOKMARKS-FILE\" bm-pkg))))
    (flet ((rows (items &optional buffers)
             (remove-duplicates
              (loop for item in items repeat 150
                    for r = (generix-buffer-row item buffers :include-excerpt nil)
                    when r collect r)
              :key #'car :test #'equal :from-end t)))
      (list \"snapshot\"
            (if current (princ-to-string (nyxt::id current)) \"\")
            (rows (ignore-errors (nyxt::buffer-list)) t)
            (rows (when (and current bm-fn (fboundp bm-fn))
                    (ignore-errors (nfiles:content (funcall bm-fn current)))))
            (rows (ignore-errors
                    (cond ((and recent (fboundp recent)) (funcall recent 150 nyxt::*browser*))
                          ((and legacy (fboundp legacy)) (funcall legacy)))))))))

(defun generix-drain-event-queue ()
  (loop
    (let ((item (sb-thread:with-mutex (*generix-event-lock*)
                  (or (pop *generix-event-queue*)
                      (progn (setf *generix-event-worker* nil) (return))))))
      (destructuring-bind (payload . feedback) item
        (let ((ok (ignore-errors (generix-send-event-sync payload))))
          (when feedback
            (ignore-errors
              (generix-within-renderer
               (lambda ()
                 (if ok
                     (nyxt:echo \"Generix: ~A\" feedback)
                     (nyxt:echo-warning \"Generix desktop event socket not listening (~A)\"
                                        (generix-events-socket-path))))))))))))

(defun generix-send-event (payload &optional feedback)
  \"Asynchronously deliver PAYLOAD to Generix via a single bounded worker so bursts never spawn unbounded threads.\"
  (let ((spawn nil))
    (sb-thread:with-mutex (*generix-event-lock*)
      (when (and (consp payload) (equal \"snapshot\" (first payload)))
        (setf *generix-event-queue*
              (delete-if (lambda (entry) (and (consp (car entry)) (equal \"snapshot\" (caar entry))))
                         *generix-event-queue*)))
      (loop while (>= (length *generix-event-queue*) *generix-event-queue-limit*)
            do (pop *generix-event-queue*))
      (setf *generix-event-queue* (nconc *generix-event-queue* (list (cons payload feedback))))
      (unless (and *generix-event-worker* (sb-thread:thread-alive-p *generix-event-worker*))
        (setf spawn t)))
    (when spawn
      (sb-thread:with-mutex (*generix-event-lock*)
        (unless (and *generix-event-worker* (sb-thread:thread-alive-p *generix-event-worker*))
          (setf *generix-event-worker*
                (sb-thread:make-thread #'generix-drain-event-queue
                                       :name \"Generix event worker\")))))))

(defun generix-schedule-snapshot-push (&rest args)
  \"Debounce rapid buffer lifecycle events and push live tabs to Generix Meta-Run.\"
  (declare (ignore args))
  (let ((spawn nil))
    (sb-thread:with-mutex (*generix-push-lock*)
      (unless *generix-push-pending*
        (setf *generix-push-pending* t
              spawn t)))
    (when spawn
      (sb-thread:make-thread
       (lambda ()
         (sleep 0.15)
         (sb-thread:with-mutex (*generix-push-lock*)
           (setf *generix-push-pending* nil))
         (let ((done (sb-thread:make-semaphore))
               (snap nil))
           (ignore-errors
             (generix-within-renderer
              (lambda ()
                (unwind-protect
                     (setf snap (ignore-errors (generix-build-snapshot)))
                  (sb-thread:signal-semaphore done)))))
           (when (and (sb-thread:wait-on-semaphore done :timeout 2) snap)
             (generix-send-event-sync snap))))
       :name \"Generix snapshot push\"))))

;;; ============================================================================
;;; 2. Theme, Typography & Live Status Refresh (Nyxt 5)
;;; ============================================================================

(defun generix-apply-mono-fonts ()
  \"Align Nyxt's theme fonts with Generix's Hack/DejaVu monospace stack.\"
  (when (and (boundp 'nyxt::*browser*) nyxt::*browser*)
    (let ((th (nyxt::theme nyxt::*browser*)))
      (when th
        (let ((ff (find-symbol \"FONT-FAMILY\" :theme))
              (mf (find-symbol \"MONOSPACE-FONT-FAMILY\" :theme)))
          (when (and ff (slot-exists-p th ff))
            (setf (slot-value th ff) \"\\\"Hack\\\", \\\"DejaVu Sans Mono\\\", monospace\"))
          (when (and mf (slot-exists-p th mf))
            (setf (slot-value th mf) \"\\\"Hack\\\", \\\"DejaVu Sans Mono\\\", monospace\")))))))

(defun generix-status-css ()
  \"Return Doom-style Evil modeline + compact mono tab strip CSS using active theme.\"
  (theme:themed-css (nyxt:theme nyxt:*browser*)
    `(\"*\"
      :box-sizing \"border-box\")
    `(body
      :margin \"0\"
      :padding \"0\"
      :overflow \"hidden\"
      :background-color ,theme:background-color
      :color ,theme:on-background-color
      :font-family ,theme:monospace-font-family
      :font-size \"12px\"
      :line-height \"1\")
    `(\"#gx-shell\"
      :display \"flex\"
      :flex-direction \"column\"
      :height \"100vh\"
      :width \"100%\"
      :background-color ,theme:background-color
      :border-top ,(format nil \"1px solid ~A\" theme:background-color-))
    `(\"#gx-tabs-row\"
      :display \"flex\"
      :align-items \"center\"
      :height \"26px\"
      :padding \"0 4px\"
      :gap \"2px\"
      :background-color ,theme:background-color-
      :border-bottom ,(format nil \"1px solid ~A\" theme:secondary-color))
    `(\"#gx-tabs-row #tabs\"
      :display \"flex\"
      :flex \"1\"
      :min-width \"0\"
      :height \"100%\"
      :align-items \"stretch\"
      :overflow-x \"auto\"
      :scrollbar-width \"none\"
      :gap \"2px\")
    `(\"#gx-tabs-row .tab\"
      :display \"inline-flex\"
      :align-items \"center\"
      :gap \"6px\"
      :max-width \"240px\"
      :min-width \"64px\"
      :padding \"0 8px\"
      :background-color ,theme:background-color
      :color ,theme:on-background-color
      :opacity \"0.74\"
      :border-top \"2px solid transparent\"
      :cursor \"pointer\"
      :font-size \"11px\"
      :white-space \"nowrap\"
      :overflow \"hidden\")
    `(\"#gx-tabs-row .tab:hover\"
      :opacity \"0.95\"
      :background-color ,theme:secondary-color)
    `(\"#gx-tabs-row .selected-tab\"
      :opacity \"1\"
      :background-color ,theme:secondary-color
      :color ,theme:on-secondary-color
      :border-top ,(format nil \"2px solid ~A\" theme:primary-color)
      :font-weight \"700\")
    `(\"#gx-tabs-row .tab-label\"
      :overflow \"hidden\"
      :text-overflow \"ellipsis\"
      :white-space \"nowrap\"
      :flex \"1\")
    `(\"#gx-tabs-row .tab-close\"
      :width \"14px\"
      :height \"14px\"
      :border \"none\"
      :background \"transparent\"
      :color \"inherit\"
      :opacity \"0.55\"
      :cursor \"pointer\"
      :padding \"0\"
      :position \"relative\")
    `(\"#gx-tabs-row .tab-close::before\"
      :content \"\\\"×\\\"\"
      :font-size \"12px\"
      :line-height \"14px\")
    `(\"#gx-tabs-row .tab-close:hover\"
      :opacity \"1\"
      :color ,theme:warning-color)
    `(\"#gx-tabs-row #new-buffer\"
      :display \"inline-flex\"
      :align-items \"center\"
      :justify-content \"center\"
      :width \"22px\"
      :height \"20px\"
      :border \"none\"
      :background \"transparent\"
      :color ,theme:on-background-color
      :cursor \"pointer\"
      :padding \"0\"
      :flex \"none\")
    `(\"#gx-tabs-row #new-buffer:hover\"
      :background-color ,theme:secondary-color
      :color ,theme:primary-color)
    `(\"#gx-tabs-row #new-buffer svg\"
      :width \"14px\"
      :height \"14px\")
    `(\"#gx-modeline\"
      :display \"flex\"
      :align-items \"center\"
      :height \"30px\"
      :padding \"0 8px 0 0\"
      :gap \"8px\"
      :background-color ,theme:background-color
      :color ,theme:on-background-color)
    `(\"#gx-mode-pill\"
      :display \"inline-flex\"
      :align-items \"center\"
      :justify-content \"center\"
      :height \"100%\"
      :min-width \"76px\"
      :padding \"0 10px\"
      :font-weight \"700\"
      :font-size \"11px\"
      :letter-spacing \"0.08em\"
      :text-transform \"uppercase\"
      :flex \"none\")
    `(\".gx-normal\"
      :background-color ,theme:primary-color
      :color ,theme:on-primary-color)
    `(\".gx-insert\"
      :background-color ,theme:success-color
      :color ,theme:background-color)
    `(\".gx-pass\"
      :background-color ,theme:warning-color
      :color ,theme:background-color)
    `(\"#gx-whichkey\"
      :display \"inline-flex\"
      :align-items \"center\"
      :gap \"6px\"
      :padding \"3px 8px\"
      :background-color ,theme:secondary-color
      :color ,theme:highlight-color
      :border ,(format nil \"1px solid ~A\" theme:primary-color)
      :font-size \"11px\"
      :font-weight \"600\"
      :white-space \"nowrap\"
      :flex \"none\")
    `(\"#gx-url\"
      :display \"flex\"
      :align-items \"center\"
      :flex \"1\"
      :min-width \"0\"
      :gap \"6px\"
      :overflow \"hidden\")
    `(\"#gx-url button\"
      :border \"none\"
      :background \"transparent\"
      :color ,theme:on-background-color
      :font-family ,theme:monospace-font-family
      :font-size \"12px\"
      :text-align \"left\"
      :padding \"2px 4px\"
      :cursor \"pointer\"
      :overflow \"hidden\"
      :text-overflow \"ellipsis\"
      :white-space \"nowrap\"
      :max-width \"100%\")
    `(\"#gx-url button:hover\"
      :color ,theme:action-color)
    `(\"#gx-loading\"
      :color ,theme:action-color
      :font-weight \"700\"
      :flex \"none\")
    `(\"#gx-right\"
      :display \"inline-flex\"
      :align-items \"center\"
      :gap \"8px\"
      :flex \"none\"
      :font-size \"11px\")
    `(\".gx-meta\"
      :color ,theme:on-background-color
      :opacity \"0.75\")
    `(\".gx-badge\"
      :display \"inline-flex\"
      :align-items \"center\"
      :gap \"4px\"
      :padding \"2px 6px\"
      :background-color ,theme:secondary-color
      :color ,theme:on-secondary-color
      :font-size \"10px\"
      :font-weight \"600\"
      :letter-spacing \"0.04em\")
    `(\".gx-dot\"
      :color ,theme:success-color)))

(defun generix-print-status (&optional win)
  (let* ((w (or win (ignore-errors (nyxt:current-window))))
         (sb (and w (ignore-errors (nyxt:status-buffer w)))))
    (when sb
      (ignore-errors (nyxt::print-status sb)))))

(defun generix-refresh-theme ()
  \"Reapply Generix fonts and Doom modeline CSS to every live Nyxt window.\"
  (generix-apply-mono-fonts)
  (let ((css (ignore-errors (generix-status-css))))
    (dolist (win (ignore-errors (nyxt:window-list)))
      (let ((sb (ignore-errors (nyxt:status-buffer win))))
        (when sb
          (setf (nyxt:height sb) 56
                (nyxt:show-tabs-p sb) t)
          (when css (setf (nyxt:style sb) css))
          (generix-print-status win))))))

;;; ============================================================================
;;; 3. Search Engines (DuckDuckGo default + g / k / w / gh / cl)
;;; ============================================================================

;; Note: Nyxt 5.2.0's CEF Views backend requires --ozone-platform=x11 on Linux
;; (--ozone-platform=wayland hangs before creating a window). If running on an
;; unscaled XWayland compositor (or with GENERIX_NYXT_SCALE set), forward
;; --force-device-scale-factor so CEF renders crisp HiDPI pixels directly.
(define-configuration nyxt:browser
  ((cef:launch-options
    (let ((scale (uiop:getenvp \"GENERIX_NYXT_SCALE\")))
      (if (and scale (plusp (length scale)))
          (append (remove-if (lambda (opt)
                               (and (stringp opt)
                                    (uiop:string-prefix-p \"--force-device-scale-factor\" opt)))
                             %slot-value%)
                  (list (format nil \"--force-device-scale-factor=~A\" scale)))
          %slot-value%)))))

(define-configuration nyxt:browser
  ((nyxt:search-engines
    (list (make-instance 'nyxt:search-engine
                         :name \"DuckDuckGo\"
                         :shortcut \"ddg\"
                         :control-url \"https://duckduckgo.com/?q=~a\")
          (make-instance 'nyxt:search-engine
                         :name \"Google\"
                         :shortcut \"g\"
                         :control-url \"https://www.google.com/search?q=~a\")
          (make-instance 'nyxt:search-engine
                         :name \"Kagi\"
                         :shortcut \"k\"
                         :control-url \"https://kagi.com/search?q=~a\")
          (make-instance 'nyxt:search-engine
                         :name \"Wikipedia\"
                         :shortcut \"w\"
                         :control-url \"https://en.wikipedia.org/w/index.php?search=~a\")
          (make-instance 'nyxt:search-engine
                         :name \"GitHub\"
                         :shortcut \"gh\"
                         :control-url \"https://github.com/search?q=~a\")
          (make-instance 'nyxt:search-engine
                         :name \"Common Lisp\"
                         :shortcut \"cl\"
                         :control-url \"https://duckduckgo.com/?q=site:lispworks.com+OR+site:quickdocs.org+~a\")))))

;;; ============================================================================
;;; 4. Hybrid Evil + qutebrowser + SPC Leader Commands & Modes
;;; ============================================================================

(nyxt:define-command-global generix-evil-escape ()
  \"Unconditional panic button: quit any prompt, clear partial chords, blur web inputs, clear search marks, and return to Vi Normal mode.\"
  (let* ((win (ignore-errors (nyxt:current-window)))
         (pb (and win (ignore-errors (nyxt:current-prompt-buffer win)))))
    (when pb
      (ignore-errors (nyxt/mode/prompt-buffer:quit-prompt-buffer pb))))
  (let ((buf (generix-active-buffer)))
    (when buf
      (ignore-errors (setf (nyxt:key-stack buf) nil))
      (setf *generix-last-key-stack* nil)
      (ignore-errors
        (nyxt:ps-eval :buffer buf
          (when (and document (ps:@ document active-element))
            (let ((el (ps:@ document active-element)))
              (when (ps:@ el blur) (ps:chain el (blur)))
              (when (and (ps:@ el content-document)
                         (ps:@ el content-document active-element)
                         (ps:@ el content-document active-element blur))
                (ps:chain el content-document active-element (blur)))))))
      (ignore-errors (nyxt/mode/vi:unfocus-current-element buf))
      (ignore-errors (nyxt/mode/search-buffer:remove-search-marks buf))
      (ignore-errors (nyxt:disable-modes* '(nyxt/mode/vi:vi-insert-mode
                                            nyxt/mode/passthrough:passthrough-mode
                                            nyxt/mode/emacs:emacs-mode)
                                          buf))
      (ignore-errors (setf (nyxt:forward-input-events-p buf) nil))
      (ignore-errors (nyxt:enable-modes* '(nyxt/mode/vi:vi-normal-mode generix-evil-mode) buf))
      (generix-print-status))))

(nyxt:define-command-global generix-scroll-half-page-down ()
  \"Scroll down by half a viewport height (Evil C-d / d).\"
  (let ((buf (generix-active-buffer)))
    (when buf
      (ignore-errors
        (nyxt:ps-eval :buffer buf
          (ps:chain window (scroll-by 0 (ps:chain -math (round (* (ps:@ window inner-height) 0.5))))))))))

(nyxt:define-command-global generix-scroll-half-page-up ()
  \"Scroll up by half a viewport height (Evil C-u / u).\"
  (let ((buf (generix-active-buffer)))
    (when buf
      (ignore-errors
        (nyxt:ps-eval :buffer buf
          (ps:chain window (scroll-by 0 (ps:chain -math (round (* (ps:@ window inner-height) -0.5))))))))))

(nyxt:define-command-global generix-set-url-prefilled ()
  \"Open the URL prompt for the current buffer.\"
  (let ((buf (generix-active-buffer)))
    (when buf (nyxt:set-url buf))))

(defun generix-clipboard-url-or-search ()
  (let ((raw (string-trim '(#\\Space #\\Tab #\\Newline #\\Return)
                          (or (ignore-errors (nyxt:clipboard-text)) \"\"))))
    (when (plusp (length raw))
      (if (or (uiop:string-prefix-p \"https://\" raw)
              (uiop:string-prefix-p \"http://\" raw))
          raw
          (format nil \"https://duckduckgo.com/?q=~A\" raw)))))

(defun generix-copy-to-system-clipboard (text)
  \"Copy TEXT into Nyxt clipboard, Generix Wayland clipboard, and wl-copy when available.\"
  (when (and (stringp text) (plusp (length text)))
    (ignore-errors (nyxt:copy-to-clipboard text))
    (generix-send-event (list \"set-clipboard\" text))
    (when (uiop:getenvp \"WAYLAND_DISPLAY\")
      (sb-thread:make-thread
       (lambda ()
         (ignore-errors
           (let ((proc (uiop:launch-program '(\"wl-copy\" \"--type\" \"text/plain;charset=utf-8\")
                                            :input :stream :output nil :error-output nil)))
             (when proc
               (let ((in (uiop:process-info-input proc)))
                 (when in
                   (unwind-protect
                        (progn (write-string text in) (finish-output in))
                     (ignore-errors (close in)))))))))
       :name \"Generix wl-copy\"))
    text))

(nyxt:define-command-global generix-copy-url ()
  \"Copy the current buffer URL into the system clipboard (yy).\"
  (let* ((buf (generix-active-buffer))
         (url (and buf (ignore-errors (nyxt:render-url (nyxt:url buf))))))
    (if (and (stringp url) (plusp (length url)))
        (progn
          (generix-copy-to-system-clipboard url)
          (nyxt:echo \"Copied URL: ~A\" url))
        (nyxt:echo-warning \"No URL to copy.\"))))

(nyxt:define-command-global generix-copy-title ()
  \"Copy the current buffer title into the system clipboard (yt).\"
  (let* ((buf (generix-active-buffer))
         (title (and buf (ignore-errors (nyxt:title buf)))))
    (if (and (stringp title) (plusp (length title)))
        (progn
          (generix-copy-to-system-clipboard title)
          (nyxt:echo \"Copied title: ~A\" title))
        (nyxt:echo-warning \"No title to copy.\"))))

(nyxt:define-command-global generix-open-clipboard-url ()
  \"Open the URL (or search query) from the clipboard in the current buffer.\"
  (let ((target (generix-clipboard-url-or-search))
        (buf (generix-active-buffer)))
    (if (and target buf)
        (nyxt:ffi-buffer-load buf (quri:uri target))
        (nyxt:echo-warning \"Clipboard is empty.\"))))

(nyxt:define-command-global generix-open-clipboard-url-new-buffer ()
  \"Open the URL (or search query) from the clipboard in a new focused buffer.\"
  (let ((target (generix-clipboard-url-or-search)))
    (if target
        (nyxt:make-buffer-focus :url target)
        (nyxt:echo-warning \"Clipboard is empty.\"))))

(nyxt:define-command-global generix-search-next ()
  \"Jump to the next search match in the current buffer.\"
  (let ((buf (generix-active-buffer)))
    (when buf
      (ignore-errors
        (nyxt:ps-eval :buffer buf
          (let ((marks (ps:chain document (query-selector-all \".nyxt-search-node\"))))
            (if (> (ps:@ marks length) 0)
                (progn
                  (setf (ps:@ window --gx-search-idx)
                        (mod (1+ (or (ps:@ window --gx-search-idx) -1)) (ps:@ marks length)))
                  (ps:chain (aref marks (ps:@ window --gx-search-idx))
                            (scroll-into-view (ps:create :block \"center\"))))
                (ps:chain window (find \"\" false false true)))))))))

(nyxt:define-command-global generix-search-previous ()
  \"Jump to the previous search match in the current buffer.\"
  (let ((buf (generix-active-buffer)))
    (when buf
      (ignore-errors
        (nyxt:ps-eval :buffer buf
          (let ((marks (ps:chain document (query-selector-all \".nyxt-search-node\"))))
            (if (> (ps:@ marks length) 0)
                (progn
                  (setf (ps:@ window --gx-search-idx)
                        (mod (1- (or (ps:@ window --gx-search-idx) 1)) (ps:@ marks length)))
                  (ps:chain (aref marks (ps:@ window --gx-search-idx))
                            (scroll-into-view (ps:create :block \"center\"))))
                (ps:chain window (find \"\" false true true)))))))))

(nyxt:define-command-global generix-toggle-passthrough ()
  \"Toggle passthrough mode so keyboard-heavy web apps receive all keys.\"
  (let ((buf (generix-active-buffer)))
    (when buf
      (if (generix-mode-enabled-p buf 'nyxt/mode/passthrough:passthrough-mode)
          (progn
            (nyxt:disable-modes* '(nyxt/mode/passthrough:passthrough-mode
                                   nyxt/mode/vi:vi-insert-mode) buf)
            (ignore-errors (setf (nyxt:forward-input-events-p buf) nil))
            (nyxt:enable-modes* '(nyxt/mode/vi:vi-normal-mode generix-evil-mode) buf)
            (nyxt:echo \"NORMAL mode\"))
          (progn
            (nyxt:disable-modes* '(nyxt/mode/vi:vi-insert-mode) buf)
            (nyxt:enable-modes* '(nyxt/mode/passthrough:passthrough-mode) buf)
            (nyxt:echo \"PASSTHROUGH mode (press C-z or Esc to exit)\")))
      (generix-print-status))))

(nyxt:define-command-global generix-splice-to-workbench ()
  \"Splice current Nyxt buffer (or text selection) into Generix Workbench.\"
  (let* ((buf (generix-active-buffer))
         (row (and buf (generix-buffer-row buf t :include-excerpt t :prefer-selection t))))
    (when row (generix-send-event (list \"splice-workbench\" row) \"Spliced to Workbench\"))))

(nyxt:define-command-global generix-splice-to-notes ()
  \"Splice current Nyxt buffer (or selection) as Markdown to Generix Notes + clipboard.\"
  (let* ((buf (generix-active-buffer))
         (row (and buf (generix-buffer-row buf t :include-excerpt t :prefer-selection t))))
    (when row (generix-send-event (list \"splice-notes\" row) \"Clipped to Notes + clipboard\"))))

(nyxt:define-command-global generix-present-to-agent ()
  \"Present current Nyxt buffer to Generix Agent Desk.\"
  (let* ((buf (generix-active-buffer))
         (row (and buf (generix-buffer-row buf t :include-excerpt t :prefer-selection t))))
    (when row (generix-send-event (list \"present-agent\" row) \"Presented to Agent Desk\"))))

(nyxt:define-command-global generix-open-browser-desk ()
  \"Open and focus the native Generix Browser Desk.\"
  (generix-send-event (list \"open-desk\") \"Opening Browser Desk\"))

(nyxt:define-command-global generix-inspect-current-buffer ()
  \"Inspect the current Nyxt buffer presentation in the Generix Object Inspector.\"
  (let* ((buf (generix-active-buffer))
         (row (and buf (generix-buffer-row buf t :include-excerpt t :prefer-selection t))))
    (when row (generix-send-event (list \"inspect-buffer\" row) \"Inspecting buffer in Generix\"))))

(nyxt:define-command-global generix-cycle-desktop-theme ()
  \"Cycle Generix desktop theme and sync Nyxt chrome live.\"
  (generix-send-event (list \"cycle-theme\") \"Cycling Generix theme\"))

(nyxt:define-command-global generix-push-snapshot-now ()
  \"Force an immediate live tab/bookmark push to Generix Meta-Run.\"
  (generix-send-event (generix-build-snapshot) \"Synced tabs to Generix Meta-Run\"))

(nyxt:define-internal-page-command-global generix-show-cheatsheet ()
    (buffer \"*Generix Evil Keys*\")
  \"Open the Generix Nyxt Evil + SPC leader cheat-sheet.\"
  (spinneret:with-html-string
    (:style
     (theme:themed-css (nyxt:theme nyxt:*browser*)
       `(body :background-color ,theme:background-color :color ,theme:on-background-color
              :font-family ,theme:monospace-font-family :padding \"24px 32px\" :margin \"0\")
       `(h1 :color ,theme:primary-color :font-size \"18px\" :margin \"0 0 6px 0\"
            :border-bottom ,(format nil \"1px solid ~A\" theme:secondary-color) :padding-bottom \"8px\")
       `(h2 :color ,theme:action-color :font-size \"13px\" :margin \"18px 0 8px 0\"
            :text-transform \"uppercase\" :letter-spacing \"0.08em\")
       `(\".grid\" :display \"grid\" :grid-template-columns \"repeat(auto-fit, minmax(320px, 1fr))\" :gap \"16px\")
       `(\".card\" :background-color ,theme:secondary-color :padding \"14px 16px\"
                 :border ,(format nil \"1px solid ~A\" theme:background-color-))
       `(table :width \"100%\" :border-collapse \"collapse\" :font-size \"12px\")
       `(td :padding \"4px 6px\" :vertical-align \"top\")
       `(\"td:first-child\" :color ,theme:highlight-color :font-weight \"700\" :white-space \"nowrap\" :width \"110px\")))
    (:h1 \"GENERIX × NYXT  //  EVIL + SPC LEADER CHEAT-SHEET\")
    (:p \"Press x or SPC b d to close this cheat-sheet. Search prefixes in o/O: ddg (default), g, k, w, gh, cl.\")
    (:div :class \"grid\"
      (:div :class \"card\"
        (:h2 \"Normal Mode (qutebrowser + Evil)\")
        (:table
          (:tr (:td \"j / k / h / l\") (:td \"Scroll down / up / left / right\"))
          (:tr (:td \"d / u\") (:td \"Half-page down / up (also C-d / C-u)\"))
          (:tr (:td \"gg / G\") (:td \"Top / bottom of page\"))
          (:tr (:td \"H / L / r\") (:td \"Back / forward / reload\"))
          (:tr (:td \"f / F / gf\") (:td \"Follow link hint (current / new focus / new bg)\"))
          (:tr (:td \"/ / n / N\") (:td \"Search page / next / previous match\"))
          (:tr (:td \"o / O / go\") (:td \"Open URL (current / new tab / edit current URL)\"))
          (:tr (:td \"J / K\") (:td \"Previous / next tab (also gT / gt)\"))
          (:tr (:td \"x / X\") (:td \"Close tab / reopen closed tab\"))
          (:tr (:td \"yy / yt / p / P\") (:td \"Copy URL / title; open clipboard URL (cur / new)\"))
          (:tr (:td \"i / Esc / C-z\") (:td \"Insert / escape & blur to Normal / Passthrough\"))))
      (:div :class \"card\"
        (:h2 \"SPC Leader Menu (Doom-style)\")
        (:table
          (:tr (:td \"SPC SPC\") (:td \"Nyxt execute-command (no Alt+x conflict!)\"))
          (:tr (:td \"SPC ?\") (:td \"Open this cheat-sheet\"))
          (:tr (:td \"SPC z\") (:td \"Toggle passthrough mode for web apps\"))
          (:tr (:td \"SPC b b / d\") (:td \"Switch buffer / kill buffer\"))
          (:tr (:td \"SPC b n / p / u\") (:td \"Next / previous / reopen buffer\"))
          (:tr (:td \"SPC f f / F\") (:td \"Open URL (current / new tab)\"))
          (:tr (:td \"SPC f b / B / h\") (:td \"Bookmarks / add bookmark / history\"))))
      (:div :class \"card\"
        (:h2 \"SPC g  //  Generix Desktop Bridge\")
        (:table
          (:tr (:td \"SPC g w\") (:td \"Splice page or selection → Generix Workbench\"))
          (:tr (:td \"SPC g n\") (:td \"Clip Markdown → Generix Notes + clipboard\"))
          (:tr (:td \"SPC g a\") (:td \"Present page → Generix Agent Desk\"))
          (:tr (:td \"SPC g d\") (:td \"Focus Generix Browser Desk\"))
          (:tr (:td \"SPC g i\") (:td \"Inspect buffer → Generix Object Inspector\"))
          (:tr (:td \"SPC g t\") (:td \"Cycle Generix theme & sync Nyxt live\"))
          (:tr (:td \"SPC g s\") (:td \"Force sync live tabs → Generix Meta-Run\"))))
      (:div :class \"card\"
        (:h2 \"Prompt Buffer (Always Insert Mode)\")
        (:table
          (:tr (:td \"C-n / C-p\") (:td \"Next / previous suggestion (also Down / Up)\"))
          (:tr (:td \"C-j / C-k\") (:td \"Next / previous source\"))
          (:tr (:td \"Tab\") (:td \"Insert highlighted suggestion into input\"))
          (:tr (:td \"Return\") (:td \"Run action immediately\"))
          (:tr (:td \"Esc / C-g\") (:td \"Cancel prompt cleanly (zero Vi-Normal trap)\")))))))

(nyxt:define-mode generix-evil-mode ()
  \"Generix Hybrid Evil + qutebrowser + SPC leader bindings for Nyxt.\"
  ((nyxt:visible-in-status-p nil)
   (nyxt:keyscheme-map
    (nkeymaps:define-keyscheme-map \"generix-evil\" (list :import %slot-value%)
      nyxt/keyscheme:vi-normal
      (list
       \"j\" 'nyxt/mode/document:scroll-down
       \"k\" 'nyxt/mode/document:scroll-up
       \"h\" 'nyxt/mode/document:scroll-left
       \"l\" 'nyxt/mode/document:scroll-right
       \"down\" 'nyxt/mode/document:scroll-down
       \"up\" 'nyxt/mode/document:scroll-up
       \"left\" 'nyxt/mode/document:scroll-left
       \"right\" 'nyxt/mode/document:scroll-right
       \"pagedown\" 'nyxt/mode/document:scroll-page-down
       \"pageup\" 'nyxt/mode/document:scroll-page-up
       \"home\" 'nyxt/mode/document:scroll-to-top
       \"end\" 'nyxt/mode/document:scroll-to-bottom
       \"d\" 'generix-scroll-half-page-down
       \"u\" 'generix-scroll-half-page-up
       \"C-d\" 'generix-scroll-half-page-down
       \"C-u\" 'generix-scroll-half-page-up
       \"g g\" 'nyxt/mode/document:scroll-to-top
       \"G\" 'nyxt/mode/document:scroll-to-bottom
       \"H\" 'nyxt/mode/history:history-backwards
       \"L\" 'nyxt/mode/history:history-forwards
       \"r\" 'nyxt:reload-current-buffer
       \"f\" 'nyxt/mode/hint:follow-hint
       \"F\" 'nyxt/mode/hint:follow-hint-new-buffer-focus
       \"g f\" 'nyxt/mode/hint:follow-hint-new-buffer
       \"/\" 'nyxt/mode/search-buffer:search-buffer
       \"n\" 'generix-search-next
       \"N\" 'generix-search-previous
       \"o\" 'nyxt:set-url
       \"O\" 'nyxt:set-url-new-buffer
       \"g o\" 'generix-set-url-prefilled
       \"J\" 'nyxt:switch-buffer-previous
       \"K\" 'nyxt:switch-buffer-next
       \"g T\" 'nyxt:switch-buffer-previous
       \"g t\" 'nyxt:switch-buffer-next
       \"x\" 'nyxt:delete-current-buffer
       \"X\" 'nyxt:reopen-buffer
       \"y y\" 'generix-copy-url
       \"y t\" 'generix-copy-title
       \"p\" 'generix-open-clipboard-url
       \"P\" 'generix-open-clipboard-url-new-buffer
       \"i\" 'nyxt/mode/vi:vi-insert-mode
       \"escape\" 'generix-evil-escape
       \"C-z\" 'generix-toggle-passthrough
       \"space space\" 'nyxt:execute-command
       \"space ?\" 'generix-show-cheatsheet
       \"space h k\" 'generix-show-cheatsheet
       \"space z\" 'generix-toggle-passthrough
       \"space b b\" 'nyxt:switch-buffer
       \"space b d\" 'nyxt:delete-current-buffer
       \"space b n\" 'nyxt:switch-buffer-next
       \"space b p\" 'nyxt:switch-buffer-previous
       \"space b u\" 'nyxt:reopen-buffer
       \"space b r\" 'nyxt:reload-current-buffer
       \"space f f\" 'nyxt:set-url
       \"space f F\" 'nyxt:set-url-new-buffer
       \"space f b\" 'nyxt/mode/bookmark:set-url-from-bookmark
       \"space f B\" 'nyxt/mode/bookmark:add-bookmark
       \"space f h\" 'nyxt/mode/history:list-history
       \"space g w\" 'generix-splice-to-workbench
       \"space g n\" 'generix-splice-to-notes
       \"space g a\" 'generix-present-to-agent
       \"space g d\" 'generix-open-browser-desk
       \"space g i\" 'generix-inspect-current-buffer
       \"space g t\" 'generix-cycle-desktop-theme
       \"space g s\" 'generix-push-snapshot-now)
      nyxt/keyscheme:default
      (list
       \"escape\" 'generix-evil-escape)))))

;; Nyxt 5.2.0 DISPATCH-INPUT-EVENT only executes bindings from keymaps whose
;; name starts with \"vi-insert-mode\", \"passthrough-mode\", or \"terminal-mode\"
;; whenever forward-input-events-p is T. Bind Esc / C-g / C-z directly on
;; vi-insert-mode and passthrough-mode with those exact prefixes so Esc ALWAYS
;; escapes Insert/Passthrough mode reliably.
(define-configuration nyxt/mode/vi:vi-insert-mode
  ((nyxt:keyscheme-map
    (nkeymaps:define-keyscheme-map \"vi-insert-mode\" (list :import %slot-value%)
      nyxt/keyscheme:vi-insert
      (list \"escape\" 'generix-evil-escape
            \"C-g\" 'generix-evil-escape
            \"C-z\" 'generix-toggle-passthrough)
      nyxt/keyscheme:default
      (list \"escape\" 'generix-evil-escape
            \"C-g\" 'generix-evil-escape
            \"C-z\" 'generix-toggle-passthrough)))))

(nyxt:define-mode generix-prompt-mode ()
  \"Prompt buffer ergonomics: always Insert mode, arrow/C-n/C-p move, Esc/C-g cancel cleanly.\"
  ((nyxt:visible-in-status-p nil)
   (nyxt:keyscheme-map
    (nkeymaps:define-keyscheme-map \"vi-insert-mode-generix-prompt\" (list :import %slot-value%)
      nyxt/keyscheme:vi-insert
      (list
       \"escape\" 'nyxt/mode/prompt-buffer:quit-prompt-buffer
       \"C-g\" 'nyxt/mode/prompt-buffer:quit-prompt-buffer
       \"C-n\" 'nyxt/mode/prompt-buffer:next-suggestion
       \"C-p\" 'nyxt/mode/prompt-buffer:previous-suggestion
       \"down\" 'nyxt/mode/prompt-buffer:next-suggestion
       \"up\" 'nyxt/mode/prompt-buffer:previous-suggestion
       \"pagedown\" 'nyxt/mode/prompt-buffer:next-page
       \"pageup\" 'nyxt/mode/prompt-buffer:previous-page
       \"C-j\" 'nyxt/mode/prompt-buffer:next-source
       \"C-k\" 'nyxt/mode/prompt-buffer:previous-source
       \"tab\" 'nyxt/mode/prompt-buffer:insert-current-suggestion
       \"return\" 'nyxt/mode/prompt-buffer:run-action-on-return
       \"KP_Enter\" 'nyxt/mode/prompt-buffer:run-action-on-return
       \"M-return\" 'nyxt/mode/prompt-buffer:set-action-on-return
       \"C-a\" 'nyxt/mode/prompt-buffer:move-start-of-input
       \"C-e\" 'nyxt/mode/prompt-buffer:move-end-of-input)
      nyxt/keyscheme:default
      (list
       \"escape\" 'nyxt/mode/prompt-buffer:quit-prompt-buffer
       \"C-g\" 'nyxt/mode/prompt-buffer:quit-prompt-buffer
       \"C-n\" 'nyxt/mode/prompt-buffer:next-suggestion
       \"C-p\" 'nyxt/mode/prompt-buffer:previous-suggestion
       \"down\" 'nyxt/mode/prompt-buffer:next-suggestion
       \"up\" 'nyxt/mode/prompt-buffer:previous-suggestion
       \"pagedown\" 'nyxt/mode/prompt-buffer:next-page
       \"pageup\" 'nyxt/mode/prompt-buffer:previous-page
       \"C-j\" 'nyxt/mode/prompt-buffer:next-source
       \"C-k\" 'nyxt/mode/prompt-buffer:previous-source
       \"tab\" 'nyxt/mode/prompt-buffer:insert-current-suggestion
       \"return\" 'nyxt/mode/prompt-buffer:run-action-on-return
       \"KP_Enter\" 'nyxt/mode/prompt-buffer:run-action-on-return
       \"M-return\" 'nyxt/mode/prompt-buffer:set-action-on-return
       \"C-a\" 'nyxt/mode/prompt-buffer:move-start-of-input
       \"C-e\" 'nyxt/mode/prompt-buffer:move-end-of-input)))))

(define-configuration nyxt/mode/passthrough:passthrough-mode
  ((nyxt:keyscheme-map
    (nkeymaps:define-keyscheme-map \"passthrough-mode\" (list :import %slot-value%)
      nyxt/keyscheme:default
      (list \"C-z\" 'generix-toggle-passthrough
            \"escape\" 'generix-evil-escape)))))

;; Apply Evil Normal mode to web buffers only so prompt-buffer never inherits Vi-Normal.
(define-configuration nyxt:web-buffer
  ((nyxt:default-modes
    (adjoin 'generix-evil-mode
            (adjoin 'nyxt/mode/vi:vi-normal-mode
                    (remove 'nyxt/mode/emacs:emacs-mode %slot-value%))))))

(define-configuration nyxt:prompt-buffer
  ((nyxt:default-modes
    (adjoin 'generix-prompt-mode
            (adjoin 'nyxt/mode/vi:vi-insert-mode
                    (remove 'generix-evil-mode
                            (remove 'nyxt/mode/vi:vi-normal-mode
                                    (remove 'nyxt/mode/emacs:emacs-mode %slot-value%))))))))

;;; ============================================================================
;;; 5. Doom-Style Evil Modeline + Compact Mono Tab Strip + Inline Which-Key
;;; ============================================================================

(defun generix-whichkey-hint (stack)
  \"Format pending key-stack into a live Doom/which-key prefix echo.\"
  (when stack
    (let* ((raw (or (ignore-errors (nkeymaps:keys->keyspecs (reverse stack))) \"\"))
           (prefix (if (uiop:string-prefix-p \"space\" raw)
                       (concatenate 'string \"SPC\" (subseq raw 5))
                       raw)))
      (cond
        ((string= prefix \"SPC\")
         \"SPC ▸ [SPC]cmd [b]uf [f]ind [g]enerix [z]pass [?]help\")
        ((string= prefix \"SPC g\")
         \"SPC g ▸ [w]orkbench [n]otes [a]gent [d]esk [i]nspect [t]heme [s]ync\")
        ((string= prefix \"SPC b\")
         \"SPC b ▸ [b]switch [d]kill [n]ext [p]rev [u]reopen [r]eload\")
        ((string= prefix \"SPC f\")
         \"SPC f ▸ [f]url [F]new-tab [b]ookmark [B]add-bm [h]istory\")
        ((string= prefix \"g\")
         \"g ▸ [g]top [t]next-tab [T]prev-tab [o]edit-url [f]bg-hint\")
        ((string= prefix \"y\")
         \"y ▸ [y]copy-url [t]copy-title\")
        ((plusp (length prefix))
         (format nil \"~A ▸ ...\" prefix))))))

(defun generix-mode-pill (buf)
  (let* ((w (ignore-errors (nyxt:current-window)))
         (pb (and w (ignore-errors (nyxt:current-prompt-buffer w)))))
    (cond
      (pb (values \"INSERT\" \"gx-insert\"))
      ((generix-mode-enabled-p buf 'nyxt/mode/passthrough:passthrough-mode)
       (values \"PASS\" \"gx-pass\"))
      ((generix-mode-enabled-p buf 'nyxt/mode/vi:vi-insert-mode)
       (values \"INSERT\" \"gx-insert\"))
      ((generix-mode-enabled-p buf 'nyxt/mode/vi:vi-normal-mode)
       (values \"NORMAL\" \"gx-normal\"))
      (t (values \"OTHER\" \"gx-pass\")))))

(defun generix-extra-modes-summary (buf)
  (when buf
    (let* ((quiet '(nyxt/mode/vi:vi-normal-mode nyxt/mode/vi:vi-insert-mode
                    nyxt/mode/passthrough:passthrough-mode generix-evil-mode
                    nyxt:base-mode nyxt/mode/document:document-mode
                    nyxt/mode/hint:hint-mode nyxt/mode/history:history-mode
                    nyxt/mode/bookmark:bookmark-mode nyxt/mode/search-buffer:search-buffer-mode
                    nyxt/mode/autofill:autofill-mode nyxt/mode/spell-check:spell-check-mode
                    nyxt/mode/password:password-mode nyxt/mode/annotate:annotate-mode
                    nyxt/mode/authenticator:authenticator-mode))
           (names (loop for m in (or (ignore-errors (nyxt:enabled-modes buf))
                                     (ignore-errors (nyxt:modes buf)))
                        for cn = (class-name (class-of m))
                        unless (member cn quiet)
                          collect (string-downcase (symbol-name cn)))))
      (when names (format nil \"~{~A~^ · ~}\" names)))))

(define-configuration nyxt:status-buffer
  ((nyxt:height 56)
   (nyxt:show-tabs-p t)
   (nyxt:style (generix-status-css))))

(sb-ext:without-package-locks
  (defmethod nyxt:format-status ((status nyxt:status-buffer))
    (let* ((win (nyxt:window status))
           (buf (or (and win (ignore-errors (nyxt:buffer win))) (generix-active-buffer)))
           (loading (and buf (eq :loading (ignore-errors (slot-value buf 'nyxt::status)))))
           (wk (and buf (generix-whichkey-hint (ignore-errors (nyxt:key-stack buf)))))
           (extra (generix-extra-modes-summary buf))
           (count (length (ignore-errors (nyxt:buffer-list)))))
      (multiple-value-bind (pill-label pill-class) (generix-mode-pill buf)
        (spinneret:with-html-string
          (:div :id \"gx-shell\"
            (:div :id \"gx-tabs-row\"
              (:div :id \"tabs\" (nyxt:format-status-tabs status))
              (nyxt:format-status-new-buffer status))
            (:div :id \"gx-modeline\"
              (:span :id \"gx-mode-pill\" :class pill-class pill-label)
              (when wk
                (:span :id \"gx-whichkey\" wk))
              (:div :id \"gx-url\"
                (when loading (:span :id \"gx-loading\" \"⟳\"))
                (nyxt:format-status-url status))
              (:div :id \"gx-right\"
                (when extra (:span :class \"gx-meta\" extra))
                (:span :class \"gx-meta\" (format nil \"~D tab~:P\" count))
                (:span :class \"gx-badge\" :title \"Generix bridge active (SPC ? for keys)\"
                  (:span :class \"gx-dot\" \"●\") \"GENERIX\")))))))))

(defun generix-keymaps-observer (keymaps buffer)
  (let* ((buf (or buffer (generix-active-buffer)))
         (stack (and buf (ignore-errors (nyxt:key-stack buf)))))
    (unless (equal stack *generix-last-key-stack*)
      (setf *generix-last-key-stack* stack)
      (generix-print-status))
    ;; Keep generix-evil-mode at the head of web-buffer keymaps ONLY in Normal
    ;; mode so yy/o/SPC beat document-mode/base-mode without ever eclipsing
    ;; vi-insert-mode or passthrough-mode (which Nyxt requires for Esc/C-z).
    (when (and buf
               (typep buf 'nyxt:web-buffer)
               (generix-mode-enabled-p buf 'nyxt/mode/vi:vi-normal-mode)
               (not (generix-mode-enabled-p buf 'nyxt/mode/vi:vi-insert-mode))
               (not (generix-mode-enabled-p buf 'nyxt/mode/passthrough:passthrough-mode)))
      (let* ((evil (find 'generix-evil-mode (ignore-errors (nyxt:enabled-modes buf))
                         :key (lambda (m) (class-name (class-of m)))))
             (km (and evil (ignore-errors
                             (nkeymaps:get-keymap (nyxt:keyscheme buf)
                                                  (nyxt:keyscheme-map evil))))))
        (when km
          (setf keymaps (cons km (remove km keymaps)))))))
  (values keymaps buffer))

(defun generix-on-mode-toggled (&optional mode)
  (declare (ignore mode))
  (generix-print-status))

(defun generix-on-buffer-loaded (buf)
  \"Return to Normal mode after page load if Insert mode was left behind without an active input.\"
  (when (and buf (typep buf 'nyxt:web-buffer))
    (generix-ensure-evil-buffer buf)
    (when (generix-mode-enabled-p buf 'nyxt/mode/vi:vi-insert-mode)
      (let ((editable-p
              (ignore-errors
                (nyxt:ps-eval :buffer buf
                  (let ((el (and document (ps:@ document active-element))))
                    (and el
                         (or (ps:@ el is-content-editable)
                             (= (ps:@ el tag-name) \"INPUT\")
                             (= (ps:@ el tag-name) \"TEXTAREA\")
                             (= (ps:@ el tag-name) \"SELECT\"))))))))
        (unless editable-p
          (ignore-errors (nyxt:disable-modes* '(nyxt/mode/vi:vi-insert-mode) buf))
          (ignore-errors (setf (nyxt:forward-input-events-p buf) nil))
          (ignore-errors (nyxt:enable-modes* '(nyxt/mode/vi:vi-normal-mode generix-evil-mode) buf))
          (generix-print-status)))))
  (generix-schedule-snapshot-push)
  buf)

(defun generix-ensure-evil-buffer (buf)
  \"Ensure every web-buffer stays in Vi Normal + Generix Evil mode even if another config added emacs-mode.\"
  (when (and buf (typep buf 'nyxt:web-buffer))
    (ignore-errors (nyxt:disable-modes* '(nyxt/mode/emacs:emacs-mode) buf))
    (unless (or (generix-mode-enabled-p buf 'nyxt/mode/vi:vi-normal-mode)
                (generix-mode-enabled-p buf 'nyxt/mode/vi:vi-insert-mode)
                (generix-mode-enabled-p buf 'nyxt/mode/passthrough:passthrough-mode))
      (ignore-errors (nyxt:enable-modes* '(nyxt/mode/vi:vi-normal-mode generix-evil-mode) buf)))
    (ignore-errors (nyxt:enable-modes* '(generix-evil-mode) buf)))
  buf)

(defun generix-attach-buffer-hooks (buf)
  (when buf
    (generix-ensure-evil-buffer buf)
    (ignore-errors (nhooks:add-hook (nyxt:buffer-loaded-hook buf) 'generix-on-buffer-loaded))
    (ignore-errors (nhooks:add-hook (nyxt:buffer-delete-hook buf) 'generix-schedule-snapshot-push))
    (ignore-errors (nhooks:add-hook (nyxt:current-keymaps-hook buf) 'generix-keymaps-observer))
    (ignore-errors (nhooks:add-hook (nyxt:enable-mode-hook buf) 'generix-on-mode-toggled))
    (ignore-errors (nhooks:add-hook (nyxt:disable-mode-hook buf) 'generix-on-mode-toggled)))
  buf)

(defun generix-on-window-set-buffer (&optional win buf)
  (declare (ignore win))
  (when buf (generix-ensure-evil-buffer buf))
  (generix-print-status)
  (generix-schedule-snapshot-push))

(defun generix-attach-window-hooks (win)
  (when win
    (ignore-errors (nhooks:add-hook (nyxt:window-set-buffer-hook win) 'generix-on-window-set-buffer)))
  win)

(defun generix-on-prompt-ready (prompt-buffer)
  \"Force every Open URL / Execute Command / Switch Buffer prompt straight into Insert mode.\"
  (when prompt-buffer
    (ignore-errors (nyxt:disable-modes* '(nyxt/mode/vi:vi-normal-mode
                                          nyxt/mode/emacs:emacs-mode
                                          generix-evil-mode)
                                        prompt-buffer))
    (ignore-errors (nyxt:enable-modes* '(nyxt/mode/vi:vi-insert-mode
                                         generix-prompt-mode)
                                       prompt-buffer))
    (ignore-errors
      (nyxt:ps-eval :buffer prompt-buffer
        (let ((el (ps:chain document (get-element-by-id \"input\"))))
          (when el (ps:chain el (focus))))))
    (generix-print-status))
  prompt-buffer)

(defun generix-on-startup (&rest args)
  (declare (ignore args))
  (generix-refresh-theme)
  (dolist (win (ignore-errors (nyxt:window-list)))
    (generix-attach-window-hooks win))
  (dolist (buf (ignore-errors (nyxt:buffer-list)))
    (generix-attach-buffer-hooks buf))
  (generix-schedule-snapshot-push))

(define-configuration nyxt:browser
  ((nyxt:buffer-after-make-hook (nhooks:add-hook %slot-value% 'generix-attach-buffer-hooks))
   (nyxt:window-make-hook (nhooks:add-hook %slot-value% 'generix-attach-window-hooks))
   (nyxt:prompt-buffer-make-hook (nhooks:add-hook %slot-value% 'generix-on-prompt-ready))
   (nyxt:prompt-buffer-ready-hook (nhooks:add-hook %slot-value% 'generix-on-prompt-ready))
   (nyxt:after-startup-hook (nhooks:add-hook %slot-value% 'generix-on-startup))))

(defun generix-activate-live ()
  \"Apply Evil preset, prompt auto-insert hooks, Doom modeline, and theme to a live Nyxt session.\"
  (when (and (boundp 'nyxt::*browser*) nyxt::*browser*)
    (ignore-errors (nhooks:add-hook (nyxt:buffer-after-make-hook nyxt:*browser*) 'generix-attach-buffer-hooks))
    (ignore-errors (nhooks:add-hook (nyxt:window-make-hook nyxt:*browser*) 'generix-attach-window-hooks))
    (ignore-errors (nhooks:add-hook (nyxt:prompt-buffer-make-hook nyxt:*browser*) 'generix-on-prompt-ready))
    (ignore-errors (nhooks:add-hook (nyxt:prompt-buffer-ready-hook nyxt:*browser*) 'generix-on-prompt-ready))
    (dolist (win (ignore-errors (nyxt:window-list)))
      (generix-attach-window-hooks win))
    (dolist (buf (ignore-errors (nyxt:buffer-list)))
      (ignore-errors (nyxt:disable-modes* '(nyxt/mode/emacs:emacs-mode) buf))
      (ignore-errors (nyxt:enable-modes* '(nyxt/mode/vi:vi-normal-mode generix-evil-mode) buf))
      (dolist (m-cls '(generix-evil-mode
                       nyxt/mode/vi:vi-insert-mode
                       nyxt/mode/passthrough:passthrough-mode))
        (let ((inst (find m-cls (ignore-errors (nyxt:modes buf))
                          :key (lambda (m) (class-name (class-of m))))))
          (when inst
            (ignore-errors
              (setf (nyxt:keyscheme-map inst)
                    (nyxt:keyscheme-map (make-instance m-cls)))))))
      (generix-attach-buffer-hooks buf))
    (generix-refresh-theme)
    (generix-schedule-snapshot-push)))

;;; ============================================================================
;;; 6. Dedicated Generix Bridge Transport (Self-Contained SBCL Socket Section)
;;; ============================================================================

(require :sb-bsd-sockets)
(require :sb-posix)

(defvar *generix-listener-thread* nil)

(defun generix-runtime-dir ()
  (format nil \"~A/generix\"
          (or (uiop:getenvp \"XDG_RUNTIME_DIR\")
              (format nil \"/run/user/~D\" (sb-posix:getuid)))))

(defun generix-bridge-socket-path ()
  (or (uiop:getenvp \"GENERIX_NYXT_SOCKET\")
      (format nil \"~A/nyxt-bridge.sock\" (generix-runtime-dir))))

(defun generix-events-socket-path ()
  (or (uiop:getenvp \"GENERIX_NYXT_EVENTS_SOCKET\")
      (format nil \"~A/nyxt-events.sock\" (generix-runtime-dir))))

(defun generix-within-renderer (fn)
  (let ((dispatch (symbol-function 'nyxt::ffi-within-renderer-thread)))
    (if (= 2 (length (sb-mop:generic-function-lambda-list dispatch)))
        (funcall dispatch nyxt::*browser* fn)
        (funcall dispatch fn))))

(defun generix-send-event-sync (payload)
  \"Send one validated data event to Generix's reverse Unix socket.\"
  (let ((path (generix-events-socket-path)))
    (when (and path (probe-file path))
      (handler-case
          (let ((sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
            (unwind-protect
                 (progn
                   (sb-bsd-sockets:socket-connect sock (namestring path))
                   (with-open-stream (io (sb-bsd-sockets:socket-make-stream
                                          sock :input t :output t :buffering :full
                                          :external-format :utf-8 :timeout 1))
                     (with-standard-io-syntax
                       (let ((*print-readably* nil) (*print-pretty* nil))
                         (write payload :stream io)))
                     (terpri io)
                     (finish-output io)
                     (read-line io nil nil)
                     t))
              (ignore-errors (sb-bsd-sockets:socket-close sock))))
        (error () nil)))))

(defun generix-bridge-call (form)
  (let ((done (sb-thread:make-semaphore)) (result '(\"error\"))
        (package (find-package :nyxt-user)))
    (flet ((run ()
             (unwind-protect
                  (let ((*package* package) (*read-eval* nil))
                    (setf result (handler-case (eval form) (error () '(\"error\")))))
               (sb-thread:signal-semaphore done))))
      (generix-within-renderer #'run)
      (if (sb-thread:wait-on-semaphore done :timeout 3) result '(\"error\")))))

(defun generix-serve-peer (socket)
  (with-open-stream (io (sb-bsd-sockets:socket-make-stream socket :input t :output t
                          :buffering :full :external-format :utf-8 :timeout 4))
    (let* ((*package* (find-package :nyxt-user)) (*read-eval* nil)
           (source (with-output-to-string (out)
                     (loop for n from 0 for ch = (read-char io nil nil)
                           until (or (null ch) (char= ch #\\Newline))
                           when (= n 65536) do (error \"Request too long\")
                           do (write-char ch out))))
           (reply (generix-bridge-call (read-from-string source))))
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* nil)) (write reply :stream io)))
      (terpri io)
      (finish-output io))))

(defun generix-listen ()
  (let* ((custom (uiop:getenvp \"GENERIX_NYXT_SOCKET\"))
         (path (generix-bridge-socket-path))
         (parent (uiop:pathname-directory-pathname path))
         (socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (unless (and (uiop:absolute-pathname-p path)
                 (not (uiop:string-suffix-p path \"/nyxt/nyxt.socket\")))
      (error \"Choose a dedicated absolute Generix socket path\"))
    (ensure-directories-exist path)
    (let ((stat (sb-posix:lstat (string-right-trim \"/\" (namestring parent)))))
      (unless (and (= (sb-posix:stat-uid stat) (sb-posix:getuid))
                   (sb-posix:s-isdir (sb-posix:stat-mode stat)))
        (error \"Unsafe Generix bridge directory\"))
      (unless custom (sb-posix:chmod (namestring parent) #o700))
      (unless (zerop (logand #o077 (sb-posix:stat-mode (sb-posix:stat (namestring parent)))))
        (error \"Use a private directory for GENERIX_NYXT_SOCKET\")))
    ;; Keep the lock for the lifetime of the listener. A crashed Nyxt leaves
    ;; a socket inode but releases the lock, so the next launch can recover.
    (let ((lock (sb-posix:open (concatenate 'string path \".lock\")
                               (logior sb-posix:o-creat sb-posix:o-rdwr) #o600)))
      (unwind-protect
           (progn
             (sb-posix:lockf lock sb-posix:f-tlock 0)
             (when (probe-file path)
               (unless (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:lstat path)))
                 (error \"Bridge path already contains a file\"))
               (sb-posix:unlink path))
             (sb-bsd-sockets:socket-bind socket path)
             (unwind-protect
                  (progn
                    (sb-posix:chmod path #o600)
                    (sb-bsd-sockets:socket-listen socket 4)
                    (loop for peer = (sb-bsd-sockets:socket-accept socket)
                          do (unwind-protect (ignore-errors (generix-serve-peer peer))
                               (ignore-errors (sb-bsd-sockets:socket-close peer)))))
               (ignore-errors (sb-posix:unlink path))))
        (sb-bsd-sockets:socket-close socket)
        (sb-posix:close lock)))))

(unless (and *generix-listener-thread* (sb-thread:thread-alive-p *generix-listener-thread*))
  (setf *generix-listener-thread*
        (sb-thread:make-thread (lambda () (handler-case (generix-listen)
                                            (error (e) (warn \"Generix bridge: ~A\" e))))
                               :name \"Generix Nyxt bridge\")))

(when (and (boundp 'nyxt::*browser*) nyxt::*browser*)
  (let ((fonts (find-symbol \"GENERIX-APPLY-MONO-FONTS\" :nyxt-user))
        (live (find-symbol \"GENERIX-ACTIVATE-LIVE\" :nyxt-user)))
    (when (and fonts (fboundp fonts)) (funcall fonts))
    (when (and live (fboundp live)) (funcall live))))
")

(defmethod %render-generix-nyxt-config (option)
  (with-output-to-string (out)
    (write-string "(in-package #:nyxt-user)

" out)
    (unless (eq option :no-theme)
      (let ((theme (if (eq option :light)
                       (or (find-theme :motif-parchment) (active-theme))
                       (active-theme))))
        (format out "(define-configuration nyxt:browser~%  ((nyxt:theme ~A)))~%~%"
                (theme-constructor theme "               "))))
    (write-string *generix-nyxt-preset-body* out)))
