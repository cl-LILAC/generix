;;;; Instruments are self-contained documents. Resolve their audio graphs
;;;; against the same block and bind distinct control names at each boundary.
;;;; The saved representation never points to a path or a live Lisp object.
(in-package #:generix.afterimage)

(defun document-data (patch layout)
  (list (graph-forms (patch-graph patch)) (patch-source patch) (link-settings patch) layout))

(defun instrument-p (picture)
  (and picture (eq :instrument (picture-op picture))))

(defun part-of (patch id)
  (when (rack-p patch) (cdr (assoc id (rack-parts patch)))))

(defun port-name (p key)
  (let ((port (find key (getf (picture-meta p) :ports) :key #'second)))
    (and (fourth port) (third port))))

(defun port-label (patch link)
  (or (and (composition-p patch)
           (loop for p in (composition-nodes patch)
                 for pair = (find (mapping-id link) (picture-bindings p) :key #'second)
                 when pair return
                   (if (instrument-p p)
                       (or (port-name p (first pair)) (string-downcase (first pair)))
                       (string-downcase (first pair)))))
      (string-downcase (mapping-id link))))

(defun make-ports (patch &optional former)
  ;; A stable internal key is independent of the user's display name.
  ;; Never give a newly added control a just-removed control's old cable.
  (let ((taken (mapcar #'second former)) (used nil))
    (loop for m in (patch-mappings patch) for i from 1 for key = (mapping-id m)
          for old = (assoc key former)
          for label = (port-label patch m)
          for new = (loop for j from 1 for id = (intern (format nil "K~D" j) :keyword)
                          unless (member id taken) return id)
          for display = (loop for j from 1 for name = (if (= 1 j) label (format nil "~A-~D" label j))
                              unless (member name used :test #'string-equal) return name)
          for port = (or (copy-list old) (list key new display (<= i 4)))
          do (push (second port) taken) (push (third port) used)
          collect port)))

(defun instrument-node (id name patch layout &key a b ports score)
  (list id :instrument nil a b
        (list* :name name :patch (document-data patch layout) :ports (make-ports patch ports)
               (when (written-score score) (list :score (written-score score))))))

(defun child-code (patch ports)
  (let* ((links (patch-mappings patch))
         (template (if (composition-p patch)
                       (let ((*inline-inputs* t))
                         (read-data (first (picture-programs (composition-nodes patch)
                                                            (composition-output patch) nil))))
                       nil))
         (body (if template (cdddr template)
                   (let ((forms (read-data (patch-text patch) t)))
                     (if (named-form-p (car forms) :define-shader) (cdddr (car forms)) forms))))
         (specs (loop for m in links for name = (second (assoc (mapping-id m) ports))
                      collect (list name :float :min (mapping-lo m) :max (mapping-hi m)
                                    :default (mapping-base m))))
         (bindings (loop for m in links for s in specs
                         collect (list (intern (symbol-name (mapping-id m)) :cl-user) (first s)))))
    (dolist (spec (gx.shader:shader-uniform-specs (patch-program patch)))
      (when (eq :sampler2d (gx.shader:shader-uniform-type spec))
        (push (list (gx.shader:shader-uniform-name spec) :sampler2d) specs)))
    (code-string (list 'cl-user::define-shader :instrument (list :uniforms specs)
                       (list* 'let bindings body)))))

(defun expand-instrument (item)
  (destructuring-bind (id op text a b meta) item
    (declare (ignore text))
    (let* ((name (getf meta :name)) (ports (getf meta :ports))
           (*nesting* (1+ *nesting*)))
      (unless (and (stringp name) (<= 1 (length name) 40) (<= (length ports) 56)
                   (loop for (key alias label visible) in ports
                         always (and (keywordp key) (valid-id-p alias)
                                     (stringp label) (<= 1 (length label) 96) (member visible '(nil t)))))
        (error "Invalid instrument name or controls in ~A" id))
      (destructuring-bind (forms source links layout) (getf meta :patch)
        (check-layout layout)
        (let ((child (if (stringp source) (compile-patch forms source links)
                         (compile-rack forms source links))))
          (when (getf meta :score) (checked-score (getf meta :score) child))
          (unless (and (= (length ports) (length (patch-mappings child)))
                       (every (lambda (m) (assoc (mapping-id m) ports)) (patch-mappings child)))
            (error "The interface of ~A does not match its contents" name))
          (values (list id op (child-code child ports) a b meta) child))))))

(defun ensemble-graph (graph parts)
  (if (null parts) graph
      (make-ensemble :nodes (graph-nodes graph) :forms (graph-forms graph) :fft (graph-fft graph)
                     :parts (map 'vector (lambda (part) (patch-graph (cdr part))) parts))))

(defun inner-voices (graph m)
  (let ((inherited (when (instrument-link-p m) (instrument-link-voices m))))
    (if (mapping-source m)
        (acons (find-signal graph (mapping-source m)) (mapping-depth m) inherited)
        inherited)))

(defun inherit-link (link voices)
  (if voices
      (make-instrument-link :id (mapping-id link) :spec (mapping-spec link)
                            :base (mapping-base link) :source (mapping-source link)
                            :depth (mapping-depth link) :lo (mapping-lo link) :hi (mapping-hi link)
                            :voices voices)
      link))

(defun bind-parts (live nodes output extras parts)
  (let ((graph (patch-graph live)) (links (patch-mappings live)))
    (if (null parts)
        (make-composition :nodes nodes :output output :extras extras :graph graph
                          :mappings links :program (patch-program live) :text (patch-text live))
        (progn
          (loop for (id . child) in parts for p = (find id nodes :key #'picture-id) do
            (loop for (key name) in (getf (picture-meta p) :ports)
                  for m = (find key (patch-mappings child) :key #'mapping-id)
                  for alias = (local-control id name)
                  for spot = (member alias links :key #'mapping-id)
                  do (setf (car spot) (inherit-link (car spot) (inner-voices (patch-graph child) m)))))
          (make-rack :nodes nodes :output output :extras extras :parts parts
                     :graph (ensemble-graph graph parts) :mappings links
                     :program (patch-program live) :text (patch-text live))))))

(defun sync-instruments (links)
  (dolist (m links)
    (when (instrument-link-p m)
      (loop with sum of-type single-float = 0f0
            for (unit . depth) in (instrument-link-voices m)
            do (incf sum (* (unit-value unit) (the single-float depth)))
            finally (setf (instrument-link-motion m) sum)))))


(defun continue-processors (old g)
  ;; Called between audio blocks. Reuse history, never unit references.
  (when (and (graph-fft old) (graph-fft g)) (setf (graph-fft g) (graph-fft old)))
  (loop for unit across (graph-nodes g)
        for prior = (find-signal old (unit-id unit))
        when (and prior (eq (unit-op prior) (unit-op unit))) do
          (setf (unit-memory unit) (unit-memory prior) (unit-value unit) (unit-value prior))
          (when (member (unit-op unit) '(:hit :gate :cv :note))
            (setf (unit-a unit) (unit-a prior)))
          (when (and (delay-line-p unit) (delay-line-p prior))
            (setf (delay-line-ring unit) (delay-line-ring prior)
                  (delay-line-cursor unit) (delay-line-cursor prior)))))

(defun continue-instruments (old current)
  (when (equal (graph-forms (patch-graph old)) (graph-forms (patch-graph current)))
    (continue-processors (patch-graph old) (patch-graph current)))
  (when (and (rack-p old) (rack-p current))
    (loop for (id . child) in (rack-parts current) for previous = (part-of old id)
          when previous do (continue-instruments previous child))))

(defun instrument-example ()
  (compile-composition
   nil
   (list :pictures :echo
         (list (instrument-node :part1 "Iris" (factory-patch) nil)
               (instrument-node :part2 "Calyx" (build-example (assoc "Cathedral" *picture-presets* :test #'equal)) nil)
               (brush-node :light :screen :part1 :part2)
               (brush-node :echo :feedback :light)))
   (list (list (local-control :light :amount) .49 nil .25)
         (list (local-control :echo :decay) .81 nil .1))))
