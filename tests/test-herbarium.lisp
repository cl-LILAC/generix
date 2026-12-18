;;;; Run from repository root with sbcl --script tests/test-herbarium.lisp.
;;;; Set HERBARIUM_WLROOTS to the shim path for a real headless backend.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/epoch")
(in-package #:generix.epoch)

(defun test-herbarium ()
  (let* ((config "/fixture path/registries.sexp")
         (registry (list :epoch-config config :name "fixture" :kind :local-dir :url "tests/fixtures/herbarium"
                         :trusted-keys (list (sm::%trim-ws (uiop:read-file-string
                                                       "tests/fixtures/herbarium/signer.pub")))))
         (row (first (herb-list registry "desktop/x86_64" nil)))
         (app (make-instance 'epoch-app :auto-load nil :snapshot '(:provider :world)))
         (root (ui-app-root app))
         (canvas (make-rgba-canvas 1200 800))
         (bad nil))
    (assert (and (equal "test" (getf row :id)) (getf row :latest-p)))
    (assert (equal "Compatible" (herb-abi row)))
    (assert (equal (namestring (merge-pathnames ".config/lilac/ca.crt" (user-homedir-pathname)))
                   (%herb-expand-path "~/.config/lilac/ca.crt")))
    (assert (equal "/etc/lilac/ca.crt" (%herb-expand-path "/etc/lilac/ca.crt")))
    ;; Exercise both phases without allowing a real lifecycle command.
    (let ((calls nil) (progress nil) (digest (getf row :sha256)))
      (flet ((command (args &optional timeout)
               (declare (ignore timeout))
               (push args calls)
               (assert (member "--plan" args :test #'equal))
               (list :signature '(:verified t) :abi-compatible-p t :slot :desktop
                     :registry "fixture" :channel "desktop/x86_64" :id "test" :sha256 digest))
             (world (args &optional timeout)
               (push args calls)
               (cond ((equal (first args) "pull")
                      (assert (and timeout (equal (car (last args)) digest)))
                      (list :installed t :id "test" :sha256 digest))
                     ((equal (first args) "verify")
                      (list :id "test" :integrity (if bad :modified :intact)))
                     (t (error "Unexpected mutation ~S" args))))
             (report-phase (line) (push line progress)))
        (herb-pull registry "desktop/x86_64" row #'report-phase #'command #'world)
        (assert (and (= 3 (length calls)) (= 2 (length progress))
                     (equal (first calls) '("verify" "test"))
                     (every (lambda (args)
                              (equal config (second (member "--registries-config" args :test #'equal))))
                            (rest calls))
                     (every (lambda (args) (not (member "--activate" args :test #'equal))) calls)))
        (setf bad t calls nil)
        (assert (handler-case (progn (herb-pull registry "desktop/x86_64" row
                                               #'report-phase #'command #'world) nil)
                  (error () t)))
        (assert (equal (first calls) '("verify" "test")))
        (setf bad nil digest "changed" calls nil)
        (assert (handler-case (progn (herb-pull registry "desktop/x86_64" row
                                               #'report-phase #'command #'world) nil)
                  (error () t)))
        (assert (= 1 (length calls)))
        (assert (every (lambda (args) (not (member "trial" args :test #'equal))) calls))))
    (assert (handler-case (progn (sm::%safe-read-cl-init-sexp "#.(error 1)") nil)
              (error () t)))
    (unwind-protect
         (progn
           (show-page app :herbarium)
           (setf (registries app) (list registry))
           (flet ((settle ()
                    (loop repeat 500 while (loading app)
                          do (poll-epoch nil) (sleep 0.005)
                          finally (assert (null (loading app))))
                    (generix.ui::ensure-layout root 1200 800)
                    (ui-render root canvas (active-theme) root)))
             ;; Always use the standalone verifier, including on an installed LILAC host.
             (progn
               (read-in-background app :registry "Signed test index"
                 (lambda () (list (list registry) (herb-list registry "desktop/x86_64" nil) "Local")))
               (settle)
               (assert (and (releases app) (ui-find-node root :pull)))
               (funcall (generix.ui::button-on-click (ui-find-node root :pull)))
               (assert (and (pending-plan app) (not world::*pending-job*)))
               (setf (pending-plan app) nil (releases app) nil)
               (read-in-background app :registry "Invalid test key"
                 (lambda () (herb-list (list* :trusted-keys nil registry) "desktop/x86_64" nil)))
               (settle)
               (assert (and (problem-p app) (search "Signature verification failed" (message app))
                            (null (ui-find-node root :pull))))
               (apply-read app (list :read 0 :registry (list (list registry) (list row) "Old")))
               (assert (null (releases app))))))
      (destroy-rgba-canvas canvas)
      (win:app-window-closing app nil))))

(let ((shim (uiop:getenvp "HERBARIUM_WLROOTS")))
  (if shim
      (progn
        (generix.hal:load-hal-library shim)
        (let ((backend (generix.hal:make-c-hal-backend :headless-p t)))
          (unwind-protect
               (progn (generix.hal:backend-start backend)
                      (unwind-protect (test-herbarium) (generix.hal:backend-stop backend)))
            (generix.hal:destroy-c-hal-backend backend))))
      (test-herbarium)))

;; Opt-in read-only smoke. Never install, activate or confirm on a test host.
(when (uiop:getenvp "HERBARIUM_LIVE")
  (let ((reg (find "herbarium" (herb-registries) :key (lambda (r) (getf r :name)) :test #'equal)))
    (assert reg)
    (format t "~&Health ~A~%" (herb-fetch reg "v1/health"))
    (format t "~&Verified ~D remote generations.~%"
            (length (herb-list reg "desktop/x86_64" (sm::%command-in-path-p "lilac-ctl"))))))
