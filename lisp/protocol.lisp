(in-package #:lisp-de.protocol)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

;;; ---------------------------------------------------------------------------
;;; Central Live Registry (Documentation & Discovery as a First-Class Pillar)
;;; ---------------------------------------------------------------------------

(defvar *protocols* (make-hash-table :test #'eq))
(defvar *commands* (make-hash-table :test #'eq))
(defvar *presentation-types* (make-hash-table :test #'eq))

(defclass protocol-descriptor ()
  ((name :initarg :name :reader protocol-name)
   (documentation :initarg :documentation :reader protocol-documentation)
   (operations :initarg :operations :reader protocol-operations)
   (source-location :initarg :source-location :reader protocol-source-location)))

(defclass command-descriptor ()
  ((name :initarg :name :reader command-name)
   (documentation :initarg :documentation :reader command-documentation)
   (arg-specs :initarg :arg-specs :reader command-arg-specs)
   (keybinding-hint :initarg :keybinding-hint :initform nil :reader command-keybinding-hint)
   (function :initarg :function :reader command-function)
   (source-location :initarg :source-location :reader command-source-location)))

(defclass presentation-type-descriptor ()
  ((name :initarg :name :reader presentation-type-name)
   (supertype :initarg :supertype :initform t :reader presentation-type-supertype)
   (documentation :initarg :documentation :reader presentation-type-documentation)
   (source-location :initarg :source-location :reader presentation-type-source-location)))

(defun current-source-pathname ()
  (or *compile-file-truename* *load-truename*))

(defun %register-protocol (name doc operations source-path)
  (setf (gethash name *protocols*)
        (make-instance 'protocol-descriptor
                       :name name
                       :documentation doc
                       :operations operations
                       :source-location source-path)))

(defmacro define-protocol (name docstring &body clauses)
  "Define a formal, introspectable protocol consisting of generic functions."
  (check-type name symbol)
  (check-type docstring string)
  (let ((defgenerics '())
        (op-meta '()))
    (dolist (clause clauses)
      (destructuring-bind (kind gf-name lambda-list &optional gf-doc) clause
        (unless (eq kind :generic)
          (error "Unknown DEFINE-PROTOCOL clause kind: ~S" kind))
        (push `(defgeneric ,gf-name ,lambda-list
                 ,@(when gf-doc `((:documentation ,gf-doc))))
              defgenerics)
        (push (list :name gf-name :lambda-list lambda-list :documentation gf-doc)
              op-meta)))
    `(progn
       ,@(nreverse defgenerics)
       (%register-protocol ',name ,docstring ',(nreverse op-meta)
                           (current-source-pathname))
       ',name)))

(defun find-protocol (name)
  (gethash name *protocols*))

(defun list-protocols ()
  (loop for desc being the hash-values of *protocols* collect desc))

(defun protocol-compliance-report (protocol-name class-name)
  "Return (VALUES COMPLIANT-P MISSING-OPERATIONS) for CLASS-NAME against PROTOCOL-NAME."
  (let ((proto (or (find-protocol protocol-name)
                   (error "Unknown protocol: ~S" protocol-name)))
        (cls (find-class class-name))
        (missing '()))
    (dolist (op (protocol-operations proto))
      (let* ((gf-name (getf op :name))
             (gf (and (fboundp gf-name) (fdefinition gf-name)))
             (methods (and gf (sb-mop:generic-function-methods gf)))
             (matched-p
               (some (lambda (m)
                       (let ((specs (sb-mop:method-specializers m)))
                         (and specs
                              (typep (first specs) 'class)
                              (subtypep cls (first specs)))))
                     methods)))
        (unless matched-p
          (push gf-name missing))))
    (values (null missing) (nreverse missing))))

;;; ---------------------------------------------------------------------------
;;; Presentation Types & Typed Commands
;;; ---------------------------------------------------------------------------

(defun %register-presentation-type (name supertype doc source-path)
  (setf (gethash name *presentation-types*)
        (make-instance 'presentation-type-descriptor
                       :name name
                       :supertype supertype
                       :documentation doc
                       :source-location source-path)))

(defmacro define-presentation-type (name (&optional (supertype t)) docstring)
  "Register a named presentation type in the live discovery hierarchy."
  (check-type name symbol)
  (check-type docstring string)
  `(progn
     (%register-presentation-type ',name ',supertype ,docstring
                                  (current-source-pathname))
     ',name))

(defun find-presentation-type (name)
  (gethash name *presentation-types*))

(defun list-presentation-types ()
  (loop for desc being the hash-values of *presentation-types* collect desc))

(defun presentation-subtypep (sub super)
  "Return T if presentation type SUB is identical to or inherits from SUPER."
  (cond
    ((eq super t) t)
    ((eq sub super) t)
    (t
     (let ((desc (find-presentation-type sub)))
       (when (and desc (not (eq (presentation-type-supertype desc) sub)))
         (presentation-subtypep (presentation-type-supertype desc) super))))))

(defun %register-command (name doc arg-specs keybinding-hint fn source-path)
  (setf (gethash name *commands*)
        (make-instance 'command-descriptor
                       :name name
                       :documentation doc
                       :arg-specs arg-specs
                       :keybinding-hint keybinding-hint
                       :function fn
                       :source-location source-path)))

(defmacro define-command (name (&rest typed-args) (&key keybinding) docstring &body body)
  "Define a typed, self-documenting desktop command.
TYPED-ARGS is a list of (VAR PRESENTATION-TYPE)."
  (check-type name symbol)
  (check-type docstring string)
  (let ((arg-vars (mapcar #'first typed-args))
        (arg-specs (mapcar (lambda (spec)
                             (list :var (first spec) :type (second spec)))
                           typed-args)))
    `(progn
       (defun ,name ,arg-vars
         ,docstring
         ,@body)
       (%register-command ',name ,docstring ',arg-specs ,keybinding #',name
                          (current-source-pathname))
       ',name)))

(defun find-command (name)
  (gethash name *commands*))

(defun list-commands ()
  (loop for desc being the hash-values of *commands* collect desc))

(defun find-commands-for-type (presentation-type)
  "Return all commands whose first argument accepts PRESENTATION-TYPE."
  (loop for desc being the hash-values of *commands*
        for first-arg = (first (command-arg-specs desc))
        when (and first-arg
                  (presentation-subtypep presentation-type (getf first-arg :type)))
          collect desc))

(defun invoke-command (name &rest args)
  (let ((desc (or (find-command name)
                  (error "Unknown command: ~S" name))))
    (apply (command-function desc) args)))

;;; Base presentation types for the desktop
(define-presentation-type presentation-object (t)
  "Root presentation type for all inspectable desktop objects.")

(define-presentation-type desktop-window (presentation-object)
  "A managed native or foreign desktop window/surface.")

(define-presentation-type desktop-output (presentation-object)
  "A physical monitor or nested host output.")
