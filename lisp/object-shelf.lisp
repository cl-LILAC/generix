;;;; Session-owned typed objects and consent-controlled clipboard history.
(defpackage #:generix.shelf
  (:use #:cl #:generix.protocol)
  (:export #:session-shelf #:describe-item #:value-item #:live-item #:resolve-item
           #:pin-object #:remember-object #:shelf-items #:remove-item #:clear-recent
           #:item-label #:item-detail #:item-kind #:item-folder #:shelf-generation #:shelf-changed
           #:make-shelf #:pin-item #:item-pinned #:item-pinned-p #:item-color #:available-p
           #:show-actions #:record-use #:item-p
           #:paused-p #:external-p #:set-external-history #:toggle-history #:drain-external-history))
(in-package #:generix.shelf)

(defvar generix.session:*active-session* nil)

(defgeneric session-shelf (session)
  (:documentation "Return the Object Shelf owned by desktop SESSION."))

(defstruct (shelf (:constructor make-shelf ()))
  (pins nil) (recent nil) (generation 0)
  (owner sb-thread:*current-thread*) (paused-p nil) (external-p nil) (buffer nil))
(setf (documentation 'make-shelf 'function) "Make an empty session-local Object Shelf."
      (documentation 'shelf-generation 'function) "Return the revision used to invalidate retained Shelf views.")

(defstruct (item (:constructor %item))
  kind label detail key payload resolver folder color pinned-p)

(setf (documentation 'item-p 'function) "Test for a Shelf entry, including an unavailable reference.")
(setf (documentation 'item-kind 'function) "Return the short type tag for this Shelf row."
      (documentation 'item-detail 'function) "Return optional searchable detail such as a file path."
      (documentation 'item-label 'function) "Return the cached display label for this Shelf row."
      (documentation 'item-color 'function) "Return a packed RGBA swatch or NIL."
      (documentation 'item-folder 'function) "Return the folder of a preview entry or NIL."
      (documentation 'item-pinned-p 'function) "True for an explicit session pin.")

(defgeneric describe-item (object)
  (:documentation "Return a fresh Shelf description for OBJECT or NIL to decline.
Only opt in types safe to display. Do not capture application or window state."))
(defmethod describe-item (object) nil)

(defun value-item (kind label key value &key (resolver 'identity) color detail)
  "Describe a detached VALUE with stable KEY and cached LABEL. RESOLVER receives
VALUE on access and returns the current object, or NIL and a reason string."
  (%item :kind kind :label label :key key :payload value :resolver resolver :color color :detail detail))

(defun dereference (pointer)
  (or (sb-ext:weak-pointer-value pointer) (values nil "Object unavailable")))

(defun live-item (object label)
  "Describe a non-NIL live object without keeping it alive. LABEL must be independent of it."
  (when object
    (value-item "LIVE" label nil (sb-ext:make-weak-pointer object) :resolver 'dereference)))

(defmethod describe-item ((object command-descriptor))
  (live-item object (symbol-name (command-name object))))

(defmethod describe-item ((object cons))
  (live-item object "Lisp cons"))

(defmethod describe-item ((object symbol))
  (when object (live-item object (symbol-name object))))

(defun small-number-p (value)
  ;; Reject huge bignums before formatting them for a presentation menu.
  (typecase value
    (integer (<= (integer-length value) 256))
    (ratio (and (small-number-p (numerator value)) (small-number-p (denominator value))))
    (complex (and (small-number-p (realpart value)) (small-number-p (imagpart value))))
    (float t)))

(defmethod describe-item ((value number))
  (when (small-number-p value)
    (let ((*print-base* 10) (*print-radix* nil))
      (value-item "NUM" (princ-to-string value) value value))))

(defmethod describe-item ((text string))
  (when (and (plusp (length text)) (<= (length text) 65536)
             (<= (length (sb-ext:string-to-octets text :external-format :utf-8)) 65536))
    (let ((value (copy-seq text)))
      (value-item "TEXT" (substitute-if #\Space (lambda (c) (< (char-code c) 32))
                                        (subseq value 0 (min 100 (length value))))
                  value value :resolver 'copy-seq))))

(defun resolve-item (item)
  "Resolve ITEM on demand. The second return value is a failure message or NIL."
  (funcall (item-resolver item) (item-payload item)))

(defun same-item-p (a b)
  (and (equal (item-kind a) (item-kind b))
       (if (item-key a)
           (equal (item-key a) (item-key b))
           (let ((obj (resolve-item a))) (and obj (eq obj (resolve-item b)))))))

(defun shelf-items (shelf &optional (section :all))
  "List Shelf entries, newest first in each of :PINS and :RECENT. Treat the lists as read-only."
  (ecase section
    (:pins (shelf-pins shelf))
    (:recent (shelf-recent shelf))
    (:all (append (shelf-pins shelf) (shelf-recent shelf)))))

(defgeneric shelf-changed (session)
  (:documentation "Invalidate retained views after a change to SESSION's Shelf."))

(defun changed (session)
  (incf (shelf-generation (session-shelf session)))
  (shelf-changed session))

(defun available-p (session)
  "True when the unlocked desktop session may accept Shelf actions."
  (and session (generix.session:session-engine session)
       (not (generix.tier1:engine-locked-p (generix.session:session-engine session)))))

(defgeneric item-pinned (session item)
  (:documentation "Notify listeners after an explicit pin changed SESSION's Shelf.
A move to the front counts. Recent updates, removals and no-op pins do not."))
(defmethod item-pinned (session item) nil)

(defun pin-item (session item)
  "Pin ITEM, promoting it out of Recent. Return NIL when the pin board is full."
  (when (and item (available-p session))
    (let* ((shelf (session-shelf session))
           (pins (shelf-pins shelf))
           (existing (find item pins :test #'same-item-p)))
      (when (or existing (< (length pins) 128))
        (when (and existing (eq existing (first pins)))
          (return-from pin-item existing))
        ;; Preserve row identity across promotion so the Inspector and any
        ;; open picker can keep following the selected item.
        (let* ((recent (shelf-recent shelf))
               (row (or existing (find item recent :test #'same-item-p) item)))
          (setf (shelf-recent shelf) (delete row recent)
                (item-folder row) nil
                (item-pinned-p row) t
                (shelf-pins shelf) (cons row (delete existing pins)))
          (changed session)
          (item-pinned session row)
          row)))))

(defun pin-object (object &optional (session generix.session:*active-session*))
  "Pin a supported OBJECT in SESSION. Display a generic acknowledgement without echoing its contents."
  (when (available-p session)
    (let* ((item (describe-item object))
           (pinned (pin-item session item)))
      (generix.notifications:push-notification
       :app-name "Object Shelf" :summary (cond (pinned "Pinned for this session")
                                                (item "Shelf full. Remove a pin first.")
                                                (t "This object cannot be pinned.")))
      pinned)))

(defun paused-p (session)
  "True when this session has paused automatic additions to Recent."
  (shelf-paused-p (session-shelf session)))

(defun remember-object (object &key folder (session generix.session:*active-session*))
  "Remember a supported user action. FOLDER groups consecutive file previews.
A deliberate use promotes a preview. Unrelated browsing never evicts a pin."
  (when (and (available-p session) (not (paused-p session)))
    (let* ((shelf (session-shelf session)) (item (describe-item object)))
      (when (and item (not (find item (shelf-pins shelf) :test #'same-item-p)))
        (let* ((recent (shelf-recent shelf))
               (old (find item recent :test #'same-item-p)))
          (when (and old (or (and folder (null (item-folder old)))
                             (and (eq old (first recent)) (equal folder (item-folder old)))))
            (return-from remember-object old))
          (when old (setf item old))
          (setf (item-folder item) folder
                (shelf-recent shelf) (cons item (delete old recent)))
          (let ((tail (nthcdr 255 (shelf-recent shelf))))
            (when tail (setf (cdr tail) nil)))
          (changed session)
          item)))))

(defun remove-item (session item)
  "Forget ITEM from this session without modifying the original object."
  (let ((shelf (session-shelf session)))
    (when (or (member item (shelf-pins shelf)) (member item (shelf-recent shelf)))
      (setf (shelf-pins shelf) (delete item (shelf-pins shelf))
            (shelf-recent shelf) (delete item (shelf-recent shelf))
            (item-pinned-p item) nil)
      (changed session))))

(defun external-p (session)
  "True if the user opted into external clipboard history since the last lock."
  (shelf-external-p (session-shelf session)))

(defun set-external-history (session enabled)
  "Start a fresh interval of external text history after consent, or stop it.
Previously copied text and offers already in flight are never imported."
  (let ((shelf (session-shelf session)))
    (when (and enabled (or (not (available-p session)) (paused-p session)))
      (return-from set-external-history nil))
    (let ((ok (generix.hal:backend-watch-external-clipboard
               (generix.session:session-backend session) enabled)))
      (setf (shelf-external-p shelf) (and enabled ok)
            (shelf-buffer shelf) (when (shelf-external-p shelf)
                                   (make-array 65536 :element-type '(unsigned-byte 8))))
      (changed session)
      (when (and enabled (not ok))
        (generix.notifications:push-notification
         :app-name "Object Shelf" :summary "External history unavailable on this backend"))
      (shelf-external-p shelf))))

(defun toggle-history (session)
  "Pause or resume automatic history in SESSION. Explicit pins remain available."
  (when (available-p session)
    (let ((shelf (session-shelf session)))
      (setf (shelf-paused-p shelf) (not (shelf-paused-p shelf)))
      (when (shelf-external-p shelf)
        (unless (generix.hal:backend-watch-external-clipboard
                 (generix.session:session-backend session) (not (shelf-paused-p shelf)))
          (setf (shelf-external-p shelf) nil (shelf-buffer shelf) nil)))
      (changed session)
      (shelf-paused-p shelf))))

(defun record-clipboard-copy (backend text source)
  ;; An app can make private writes to the same backend. Never read it back.
  (let ((session generix.session:*active-session*))
    (when (and session (eq backend (generix.session:session-backend session))
               (eq sb-thread:*current-thread* (shelf-owner (session-shelf session)))
               (or (eq source :native) (and (eq source :external) (external-p session))))
      (remember-object text :session session))))

(setf generix.hal::*clipboard-copy-hook* 'record-clipboard-copy)

(defun drain-external-history (session)
  "Consume a bounded batch of completed Wayland text offers on the desktop thread."
  (let ((buffer (shelf-buffer (session-shelf session))))
    (when (and buffer (not (paused-p session)) (available-p session))
      (loop repeat 8
            for n = (generix.hal:backend-take-external-clipboard
                     (generix.session:session-backend session) buffer)
            while (plusp n) do
              (unwind-protect
                   (let ((text (handler-case
                                   (sb-ext:octets-to-string buffer :end n :external-format :utf-8)
                                 (sb-int:character-decoding-error () nil))))
                     (when text (remember-object text :session session)))
                (fill buffer 0 :end n))))))

(defun clear-recent (session)
  "Forget all unpinned objects in SESSION."
  ;; Also discard pending and in-flight offers even when the list is empty.
  (when (and (external-p session) (not (paused-p session)) (available-p session))
    (generix.hal:backend-watch-external-clipboard (generix.session:session-backend session) t))
  (let ((shelf (session-shelf session)))
    (when (shelf-recent shelf)
      (setf (shelf-recent shelf) nil)
      (changed session))))

(defgeneric record-use (object session)
  (:documentation "Remember an explicitly used presentation if its type opts in to Recent."))
(defmethod record-use (object session) nil)

(defgeneric show-actions (session item &optional x y)
  (:documentation "Resolve a Shelf item and offer the presentation actions for the original object."))
