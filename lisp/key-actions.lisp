;;;; Remap and playback are ordinary global commands. Their output goes
;;;; straight to the original input owner and never through the WM keymap.
(in-package #:generix.session)

(defstruct mapped-key window target terminal keysym mods)

(defun %side2-owner (target)
  ;; A single view can be retargeted without keyboard focus moving.
  (when (typep target 'generix.side2-ui::ui-side2-terminal)
    (generix.side2-ui::term-terminal target)))

(defun %same-key-owner-p (session win target terminal)
  (and (not (%modal-input-p session))
       (native-window-live-p win)
       (eq (window-entry win) (focused-entry (session-engine session)))
       (not (surface-shaded-p (window-entry win)))
       (not (app-capturing-chords-p (native-window-app win)))
       (eq target (app-repeat-target (native-window-app win)))
       (eq terminal (%side2-owner target))))

(defun %mapped-repeat-current-p (session key)
  (if (mapped-key-p key)
      (%same-key-owner-p session (mapped-key-window key) (mapped-key-target key)
                         (mapped-key-terminal key))
      (let ((entry (focused-entry (session-engine session))))
        (and (null (repeat-window session)) entry (eq :foreign (surface-entry-kind entry))
             (not (surface-shaded-p entry)) (not (%modal-input-p session))
             (eql (repeat-target session) (surface-entry-id entry))))))

(defun %release-mapped-key (session kc)
  (let* ((table (session-mapped-keys session))
         (key (gethash kc table)))
    (remhash kc table)
    (when (and (%session-repeat-active-p session) (= kc (%session-repeat-kc session)))
      (%disarm-key-repeat session))
    ;; A macro or a Wayland tap already sent its own release.
    (when (mapped-key-p key)
      (let ((*active-session* session) (generix.ui::*input-host* session)
            (win (mapped-key-window key)))
        (when (%same-key-owner-p session win (mapped-key-target key) (mapped-key-terminal key))
          (window-handle-key win (session-engine session) kc (mapped-key-keysym key)
                             (mapped-key-mods key) +hal-key-released+))))))

(defun %key-action-entry ()
  (when (and *trigger-keycode* *active-session* (not (%modal-input-p *active-session*)))
    (setf (gethash *trigger-keycode* (session-mapped-keys *active-session*)) :consumed)
    (let ((entry (focused-entry (session-engine *active-session*))))
      (and entry (not (surface-shaded-p entry)) entry))))

(define-command send-mapped-key ((chord presentation-object)) ()
  "Send a replacement chord to the focused window. Super shortcuts can also page Wayland clients."
  (let* ((session *active-session*) (entry (%key-action-entry))
         (win (and entry (surface-entry-peer entry))))
    (when (and entry (stringp chord))
      (multiple-value-bind (mods ks) (gx::%parse-chord-string chord)
        (cond
          ((typep win 'native-lisp-window)
           (let ((target (app-repeat-target (native-window-app win))))
             (setf (gethash *trigger-keycode* (session-mapped-keys session))
                   (make-mapped-key :window win :target target :terminal (%side2-owner target)
                                    :keysym ks :mods mods))
             (when (%dispatch-native-key-press session win *trigger-keycode* ks mods)
               (unless (typep (native-window-app win) 'generix.ui:ui-window-app)
                 (%mark-single-window-dirty session win :preserve-damage-p t))
               t)))
          ;; Only Super sources are guaranteed withheld from an external client.
          ((and (eq (surface-entry-kind entry) :foreign) (logtest #x40 *trigger-mods*)
                (zerop mods) (member ks '(#xff50 #xff55 #xff56 #xff57))
                (backend-tap-navigation-key (session-backend session) (surface-entry-id entry) ks))
           (%arm-key-repeat session nil (surface-entry-id entry) *trigger-keycode* ks 0)))))))

(defun %play-keyboard-macro (scope keys)
  (let* ((session *active-session*) (entry (%key-action-entry))
         (win (and entry (surface-entry-peer entry))))
    (when (typep win 'native-lisp-window)
      (let* ((target (app-repeat-target (native-window-app win)))
             (terminal (%side2-owner target))
             (eng (session-engine session)))
        (when (ecase scope
                (:native t)
                (:terminal (or (typep target 'generix.terminal:ui-terminal-view) terminal))
                (:side2-terminal terminal))
          (flet ((current-p () (%same-key-owner-p session win target terminal)))
            ;; Use taps, without repeat. Stop at the first unhandled key or
            ;; change of focus, including a tab switch inside one window.
            (loop for (mods . ks) in keys
                  do (unless (current-p) (return nil))
                     (let ((handled (window-handle-key win eng 0 ks mods +hal-key-pressed+)))
                       (unless (current-p) (return nil))
                       (window-handle-key win eng 0 ks mods +hal-key-released+)
                       (unless handled (return nil)))
                  finally (return t))))))))

(in-package #:generix-user)

(defun remap-key (source destination)
  "Replace SOURCE with DESTINATION in the live global keymap. Both are chord strings.
Native apps receive the logical destination. For external windows use a Super
source and an unmodified PageUp, PageDown, Home or End destination."
  (check-type source string)
  (check-type destination string)
  (%parse-chord-string destination)
  (bind-key source 'generix.session::send-mapped-key destination))

(defmacro define-keyboard-macro (name &key ((:when scope) :native) keys)
  "Define a command playing 1..64 literal chord strings directly into the focused
native app. :WHEN is :NATIVE, :TERMINAL or :SIDE2-TERMINAL. Bind with GX:BIND-KEY.
Playback requires a workspace key press and stops when its input owner changes."
  (check-type name symbol)
  (check-type scope (member :native :terminal :side2-terminal))
  (unless (and (listp keys) (<= 1 (length keys) 64) (every #'stringp keys))
    (error "Expected 1..64 keyboard macro chords, got ~S" keys))
  (let ((steps (loop for key in keys
                     collect (multiple-value-bind (mods ks) (%parse-chord-string key)
                               (cons mods ks)))))
    `(generix.protocol:define-command ,name ((ignored generix.protocol:presentation-object)) ()
       ,(format nil "Play ~D keys in the focused ~(~A~) target." (length keys) scope)
       (declare (ignore ignored))
       (generix.session::%play-keyboard-macro ,scope ',steps))))
