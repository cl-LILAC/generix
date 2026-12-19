(in-package #:generix.workbench)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'audit-exported-docstrings))

(defvar *handbook-reader* nil
  "Optional function of HOST and DESTINATION installed by generix/handbook.
The base system retains the built-in guides without loading an edition.")

(defparameter *handbook-chapters*
  '((:quickstart "Welcome & Quickstart"
     "Press Super+Space to open Meta-Run. Type part of a command or application name, use the arrows to select it, and press Return. Escape dismisses the search. Try searching for Workbench."
     "Press Super+e to show the Super-Workbench. Press it again to hide it without closing your buffers. This works both docked and popped out. Ctrl+1 selects Editor, Ctrl+2 the live REPL, Ctrl+3 Notes, and Ctrl+4 Docs. In Editor, type (+ 20 22) and press Ctrl+Enter. Right-click the result to inspect the integer. Use Guided Tour for another small experiment."
     "Use Mission Control (Super+w or the top-left corner on desktops with the overview enabled) to see your windows together. If a shortcut differs on your machine, open Docs → Keymaps to see the bindings actually installed.")
    (:window-management "Window Management & BSP Tiling"
     "Choose an Activity with the Front Panel rocker. Each Activity remembers its windows and layout. Open two windows in one Activity and press Super+b for BSP. A leaf of the split tree holds one window. An internal node divides its rectangle along a horizontal or vertical axis."
     "To exchange neighbors, focus a tile and press Super+Shift+Arrow toward the other tile. Super+drag between tiles swaps them directly. Super+Shift+Tab rotates the focused window through the slots. Flipping a split exchanges its two branches. Changing its axis turns a side-by-side pair into a stack. Search Meta-Run for BSP to discover the operations installed on this desktop."
     "Super+Tab cycles BSP, Tabbed and Floating. In Tabbed layout, select a title to bring its window forward. Floating lets you position windows independently. Super+s shades a window to its title bar. Press it again to restore the contents.")
    (:live-hacking "Live Hacking & Hot Reload"
     "Use the REPL to query your running image. Try (list-windows), then inspect a result. For an experiment that defines functions or changes state, use the Editor and select SANDBOX first. C-c C-c in the standalone Lisp Editor evaluates the form in its worker. In Workbench, Ctrl+Enter uses the selected target."
     "Switch the target to LIVE when you want the new definition in the running desktop. A live edit can affect existing windows immediately. Save your file with Ctrl+S before reloading it. The amber line and star clear after the write succeeds."
     "Super+Shift+r reloads Generix. If a hook signals during a frame, Fault Guard can keep the compositor running with its fallback. Open the Debugger drawer to read the captured condition and frames, correct the hook, then reload.")
    (:ui-toolkit "Building Apps with the UI Toolkit"
     "Start with a ui-window-app and attach a ui-vstack to its root. Each ui-node retains its identity across paints. Put controls side by side in a ui-hstack and stack rows in a ui-vstack. Set :weight 1 on the region that should receive spare space."
     "For a first button, evaluate (make-instance 'generix.ui:ui-button :label \"Hello\" :action (lambda (button) (setf (generix.ui:ui-label-text button) \"Clicked\"))). Attach that instance to the row with generix.ui:ui-attach. Its action receives the button, so it can update the same retained node."
     "Jewel Hybrid supplies the button bevel, press feedback and focus corners. Keep labels, layout data and decoded icons on the node. Change them on input, then invalidate the affected region. For 0 B idle GC, compare sb-ext:get-bytes-consed before and after a warmed sequence of idle steps.")
    (:plugins "Extending Generix with Plugins"
     "Keep personal extensions outside the compositor tree. Add their directory to :plugin-search-paths in Settings. Give each plugin a stable keyword identifier with generix.plugins:define-generix-plugin and put registration in its load hook."
     "Call generix.workbench:define-workbench-mode with :label, :order and :body-builder. The builder takes the Workbench and returns a fresh, unattached ui-node. Try :body-builder (lambda (app) (declare (ignore app)) (make-instance 'generix.ui:ui-label :text \"Hello from my mode\")). To show live state in the rail, return a cached string from :badge-fn and change it only when the state changes."
     "Use generix.front-panel:define-bar-widget for a retained Front Panel control. Try one label before adding a poller. Pair registrations with removal in the unload hook so a reload cannot leave duplicate modes or background work.")
    (:architecture "System Architecture (Tier 0 / 1 / 2)"
     "Tier 0 owns the wlroots display and input handles. The HAL turns input into events and submits a packet of drawing operations to the backend. Widget code paints a canvas or builds a retained tree. The backend chooses how to present those pixels."
     "Tier 1 is the SBCL compositor loop. One tick drains input, lays out windows, emits a frame and rewinds its arena. Arena data lives for that frame. Retain stable model objects across ticks and keep allocation out of the idle path."
     "Tier 2 runs isolated work away from the frame deadline. Submit a sandbox job, return to the event loop, and consume its reply on a later step. Use the Debugger drawer to inspect a suspended evaluation and choose a restart. Blocking the compositor while waiting defeats this separation."))
  "Built-in Handbook chapters in reading order, each an ID, a title and its paragraphs.")

(defun show-handbook-chapter (app chapter-id)
  (let ((chapter (or (assoc chapter-id *handbook-chapters*)
                     (error "Unknown Handbook chapter ~S" chapter-id))))
    (unless (widget app :chapters)
      (let* ((table (control app 'ui-table :chapters :fit-viewport-p t :min-w 240 :headers '("Chapter")
                             :rows (loop for (id title) in *handbook-chapters* collect (list id title))
                             :action (lambda (table) (show-handbook-chapter app (ui-value table)))))
             (article (column (control app 'ui-wrapped-label :chapter-title)
                              (control app 'ui-wrapped-label :chapter-text)))
             (scroll (control app 'ui-scroll-view :chapter-scroll :weight 1 :children (list article))))
        (ui-rebuild-children (widget app :handbook)
          (list (make-instance 'ui-split-pane :ratio 1/3 :weight 1
                               :children (list (scroller table) scroll))))))
    (setf (handbook-chapter app) chapter-id
          (ui-value (widget app :chapters)) chapter-id
          (ui-label-text (widget app :chapter-title)) (second chapter)
          (ui-label-text (widget app :chapter-text)) (format nil "~{~A~^~%~%~}" (cddr chapter))
          (ui-scroll-y (widget app :chapter-scroll)) 0)))

(defun audit-exported-docstrings (&optional (packages (remove-if-not
                                          (lambda (p) (uiop:string-prefix-p "GENERIX." (package-name p)))
                                          (list-all-packages))))
  "List (PACKAGE SYMBOL KIND) for undocumented public functions, macros, generics, commands, applications, classes and variables.
PACKAGES may be one package designator or a list. Entries are sorted by package and symbol name."
  (let ((missing nil))
    (dolist (name (uiop:ensure-list packages))
      (let ((pkg (or (find-package name) (error "Unknown package ~S" name))))
        (do-external-symbols (s pkg)
          (flet ((check (kind doc)
                   (unless (and (stringp doc) (plusp (length (string-trim '(#\Space #\Tab #\Newline) doc))))
                     (push (list pkg s kind) missing))))
            (when (find-class s nil) (check :class (documentation s 'type)))
            (when (boundp s) (check :variable (documentation s 'variable)))
            (when (fboundp s)
              (check (cond ((macro-function s) :macro)
                           ((typep (fdefinition s) 'generic-function) :generic)
                           (t :function))
                     (documentation s 'function)))
            (let ((app (find-application s)))
              (when app (check :application (application-documentation app))))
            (let ((command (find-command s)))
              (when command (check :command (command-documentation command))))))))
    (stable-sort (stable-sort missing #'string< :key #'second) #'string<
                 :key (lambda (entry) (package-name (first entry))))))
