;;;; Reopen app singletons from another Activity in a private mock session.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.studio-reveal-tests
  (:use #:cl #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.test-helpers)
  (:local-nicknames (#:lc #:generix.llm-chat)
                    (#:hn #:generix.folio-hn)
                    (#:ds #:generix.diffusion-studio)
                    (#:sm #:generix.service-manager)
                    (#:ep #:generix.epoch)))
(in-package #:generix.studio-reveal-tests)

(defun check-reveal (session label opener)
  "Open on DEV, leave for WEB and follow the original window back to DEV."
  (invoke-command 'switch-activity :dev)
  (let* ((engine (session-engine session))
         (before (length (session-native-windows session)))
         (window (funcall opener))
         (entry (window-entry window))
         (id (surface-entry-id entry)))
    (invoke-command 'switch-activity :web)
    (run-check (format nil "~A is hidden on WEB" label)
      (and (eq :web (engine-active-activity engine))
           (eq :dev (surface-entry-activity entry))
           (not (member entry (engine-list-active-surfaces engine)))))
    ;; An intervening call with no session must leave the singleton cached.
    (run-check (format nil "~A declines to open without a session" label)
      (let ((*active-session* nil)) (null (funcall opener))))
    (run-check (format nil "~A returns to DEV and focuses the same window" label)
      (and (eq window (funcall opener))
           (eq :dev (engine-active-activity engine))
           (eq :dev (surface-entry-activity entry))
           (member entry (engine-list-active-surfaces engine))
           (= id (engine-focused-surface-id engine))
           (= (1+ before) (length (session-native-windows session)))))))

(defun exercise-openers (dir)
  "Use only synthetic providers and temporary app state."
  (let* ((*active-session* nil)
         (generix.settings:*auto-save-config-p* nil)
         (generix.sound:*sound-player-command* nil)
         (lc::*llm-chat-window* nil)
         (generix.smallweb::*storage-root* dir)
         (generix.irc::*irc-window* nil)
         (generix.irc:*profile-path* (merge-pathnames "irc.tsv" dir))
         (sm::*service-manager-window* nil)
         (ep::*epoch-window* nil)
         (ds::*diffusion-window* nil)
         (lc:*llm-chats-directory* (merge-pathnames "chats/" dir))
         (lc:*llm-notes-directory* (merge-pathnames "notes/" dir))
         (hn:*hn-state-path* (merge-pathnames "hn-state.sexp" dir))
         (hn:*hn-notes-directory* lc:*llm-notes-directory*)
         (ds:*diffusion-cache-dir* (merge-pathnames "cache/" dir))
         (ds:*diffusion-state-path* (merge-pathnames "diffusion.sexp" dir))
         (ds:*diffusion-notes-directory* lc:*llm-notes-directory*)
         (llm (make-instance 'lc:mock-llm-backend :sync-p t))
         (news (make-instance 'hn:mock-hn-backend))
         (services (make-instance 'sm:mock-service-backend :mode :lilac-init))
         (images (make-instance 'ds:mock-diffusion-backend :cache-dir ds:*diffusion-cache-dir*
                                                            :auto-complete-p nil :seed-demo-p nil))
         (s (make-workspace-session :library "build/libhal_mock.so" :nested-p nil
                                    :headless-p t :width 1280 :height 800
                                    :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect
         (progn
           (check-reveal s "Diffusion Studio" (lambda () (ds:open-diffusion-studio :backend images)))
           (check-reveal s "LLM Studio" (lambda () (lc:open-llm-chat :backend llm)))
           (check-reveal s "Folio via Hacker News" (lambda () (hn:open-hacker-news :backend news)))
           (check-reveal s "IRC" #'generix.irc:open-irc)
           (check-reveal s "Service Manager"
                         (lambda () (sm:open-service-manager :backend services :backend-choice :mock)))
           (check-reveal s "Epoch" (lambda () (ep:open-epoch :backend services))))
      (destroy-desktop-session s))))

(with-checks ("Reopen across Activities")
  (with-temp-dir (dir "studio-reveal-" :in "build/")
    (exercise-openers dir)))
