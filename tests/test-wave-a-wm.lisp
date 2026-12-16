(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(require :sb-posix)
(defpackage #:generix.wave-a-test
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.windows #:generix.session))
(in-package #:generix.wave-a-test)

(defmacro check (label form)
  `(progn (assert ,form () "~A" ,label) (format t "~&[PASS] ~A~%" ,label)))

(defun pump (s) (session-step s :timeout-ms 0))
(defun key (s sym mods &optional (state 1))
  (hal-inject-key (session-backend s) 0 sym mods state) (pump s))
(defun click (s x y)
  (hal-inject-pointer-motion (session-backend s) (float x 1f0) (float y 1f0))
  (hal-inject-pointer-button (session-backend s) 272 1 0)
  (hal-inject-pointer-button (session-backend s) 272 0 0)
  (pump s))

(defun geometry (e)
  (list (surface-entry-x e) (surface-entry-y e) (surface-entry-width e) (surface-entry-height e)))

(defun entry-ops (eng e)
  ;; Read exactly the HAL operations used to paint one window.
  (let ((buf (backend-begin-frame (engine-backend eng) (engine-output-id eng)))
        (off (generix.tier1::engine-fbuf-off-ops eng)))
    (apply #'generix.tier1::%emit-one-window eng buf off e
           (mapcar (lambda (v) (float v 1f0)) (geometry e)))
    (loop for i below (generix.hal::frame-buffer-op-count buf)
          for base from off by 64 collect
            (cons (sb-sys:sap-ref-32 buf base)
                  (loop for j from 16 to 28 by 4 collect (round (sb-sys:sap-ref-single buf (+ base j))))))))

(defun allocation-gate (label thunk)
  (dotimes (i 64) (funcall thunk))
  (sb-ext:gc :full t)
  (let ((start (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (funcall thunk))
    (let ((bytes (- (sb-ext:get-bytes-consed) start)))
      (check (format nil "~A allocated ~D B in 4096 calls" label bytes) (zerop bytes)))))

(defun workspace-tests (s)
  (let* ((eng (session-engine s))
         (a (window-entry (session-listener-win s)))
         (b (window-entry (session-inspector-win s)))
         (c (window-entry (invoke-command 'open-editor nil)))
         (d (window-entry (invoke-command 'open-settings nil))))
    (key s #x62 #x40)
    (check "Super+b partitions four leaves along alternating axes"
           (and (eq :bsp (engine-layout-mode eng)) (= (surface-entry-x a) (surface-entry-x b))
                (= (surface-entry-y a) (surface-entry-y c)) (< (surface-entry-y a) (surface-entry-y b))
                (< (surface-entry-x a) (surface-entry-x c)) (= (surface-entry-x c) (surface-entry-x d))))
    (let ((width (surface-entry-width a)))
      (engine-set-bsp-ratio eng 2/3)
      (check "Changing split ratio changes the geometry used for hit testing"
             (and (> (surface-entry-width a) width)
                  (eq a (engine-surface-at-point eng (1- (+ (surface-entry-x a) (surface-entry-width a)))
                                                  (1+ (surface-entry-y a)))))))
    ;; Vertical-split and whole-subtree BSP shade space reclamation
    (let ((orig-a (geometry a)) (orig-b (geometry b))
          (orig-c (geometry c)) (orig-d (geometry d)))
      (invoke-command 'toggle-shade-window a) (pump s)
      (check "Vertical BSP split: shading top leaf expands bottom sibling vertically"
             (and (surface-shaded-p a)
                  (> (surface-entry-height b) (fourth orig-b))
                  (= (surface-entry-width b) (third orig-b))))
      (invoke-command 'toggle-shade-window b) (pump s)
      (check "Nested BSP subtree: shading all leaves on left expands right subtree to full width"
             (and (surface-shaded-p a) (surface-shaded-p b)
                  (> (surface-entry-width c) (third orig-c))
                  (> (surface-entry-width d) (third orig-d))))
      (invoke-command 'toggle-shade-window b) (pump s)
      (invoke-command 'toggle-shade-window a) (pump s)
      (check "Unshading nested BSP leaves restores all 4 exact rectangles"
             (and (equal orig-a (geometry a)) (equal orig-b (geometry b))
                  (equal orig-c (geometry c)) (equal orig-d (geometry d)))))
    (invoke-command 'switch-activity :web)
    (engine-set-layout-mode eng :monocle)
    (invoke-command 'switch-activity :dev)
    (check "Activity remembers BSP" (eq :bsp (engine-layout-mode eng)))
    (let ((sid (surface-entry-id a)))
      (engine-set-floating eng sid t :x 70 :y 70 :width 380 :height 230)
      (generix.tier1::%upsert-output eng 12345 -1024 -120 1024 768 65536)
      (generix.session::%begin-window-drag s a :move 120 100)
      (hal-inject-pointer-motion (session-backend s) -600f0 25f0)
      (pump s)
      (generix.session::%end-window-drag s)
      (check "Drag crosses the primary edge into negative monitor coordinates"
             (and (< (surface-entry-x a) -500) (< (surface-entry-y a) 0)))
      (engine-resize-floating eng sid 1400 500)
      (check "Resize spans both monitors" (= 1400 (surface-entry-width a)))
      (engine-snap-window eng sid :left)
      (check "Left snap uses the desktop's leftmost output" (< (surface-entry-x a) -900))
      (generix.tier1::%remove-output eng 12345)
      (engine-set-floating eng sid t :x 80 :y 80 :width 380 :height 230)
      (invoke-command 'focus-window a) (pump s)
      (key s #x73 #x40)
      (check "Super+s paints only a titlebar and releases the body hit area"
             (and (surface-shaded-p a) (not (eq a (engine-surface-at-point eng 120 170)))
                  (equal (entry-ops eng a) (list (list 5 80 80 380 (surface-visible-height a))))))
      (click s 220 96) (click s 220 96)
      (check "Double click restores the exact original native geometry"
             (and (not (surface-shaded-p a)) (equal '(80 80 380 230) (geometry a))))
      (click s 220 96) (click s 220 96)
      (check "Double click rolls up an expanded titlebar" (surface-shaded-p a)))
    (engine-move-surface-to-activity eng (surface-entry-id d) :web)
    (invoke-command 'switch-activity :web) (invoke-command 'focus-window d)
    (invoke-command 'switch-activity :dev) (invoke-command 'focus-window b) (invoke-command 'focus-window c)
    (key s #xff09 8)
    (check "Alt+Tab previews MRU without moving keyboard focus"
           (and (/= 0 (engine-overlay-texture eng)) (= (surface-entry-id c) (engine-focused-surface-id eng))
                (= (surface-entry-id b) (nth (generix.session::switcher-index s) (generix.session::switcher-ids s)))))
    (key s #xff09 8) (key s #xfe20 9)
    (key s #xffe9 0 0)
    (check "Reverse Tab and Alt release commit the preview"
           (and (= 0 (engine-overlay-texture eng)) (= (surface-entry-id b) (engine-focused-surface-id eng))))
    (key s #xff09 8) (key s #xff1b 8)
    (check "Escape cancels without changing focus" (and (= 0 (engine-overlay-texture eng))
                                                       (= (surface-entry-id b) (engine-focused-surface-id eng))))
    (key s #xff09 8)
    (loop repeat 4 until (= (surface-entry-id d) (nth (generix.session::switcher-index s)
                                                       (generix.session::switcher-ids s)))
          do (key s #xff09 8))
    (key s #xffea 0 0)
    (check "Committing a background candidate changes activity"
           (and (eq :web (engine-active-activity eng)) (= (surface-entry-id d) (engine-focused-surface-id eng))))
    (invoke-command 'switch-activity :dev) (pump s)
    ;; BSP shading space reclamation (horizontal + vertical splits) & exact restore on unshade
    (let* ((orig-b (geometry b))
           (orig-c (geometry c)))
      (invoke-command 'toggle-shade-window b) (pump s)
      (check "Shading a tiled BSP window shrinks it to a bar and expands its sibling"
             (and (surface-shaded-p b)
                  (<= (surface-entry-height b) (surface-visible-height b))
                  (> (* (surface-entry-width c) (surface-entry-height c))
                     (* (third orig-c) (fourth orig-c)))
                  (>= (surface-entry-width c) (+ (third orig-b) (third orig-c)))))
      (invoke-command 'toggle-shade-window b) (pump s)
      (check "Unshading a tiled BSP window restores exact original sibling geometries"
             (and (not (surface-shaded-p b))
                  (equal orig-b (geometry b))
                  (equal orig-c (geometry c)))))
    ;; Global :show-window-titlebars NIL hides titlebar chrome & hit-boxes while preserving shaded strips
    (unwind-protect
         (progn
           (setf (generix.protocol:setting-value :show-window-titlebars :by :test) nil)
           (pump s)
           (let* ((nw (surface-entry-peer b))
                  (boxes (and nw (generix.windows:native-window-hit-boxes nw))))
             (check "Hiding titlebars globally removes native [MENU]/[FLOAT]/[CLOSE] boxes and shrinks foreign top inset"
                    (and (not (generix.theme:show-window-titlebars-p))
                         (= (engine-foreign-inset-top eng) (1+ (generix.theme:theme-frame-border-w (generix.theme:active-theme))))
                         (not (some (lambda (bx) (member (generix.windows::presentation-box-label bx)
                                                         '("[MENU]" "[FLOAT]" "[CLOSE]") :test #'string=))
                                    boxes)))))
           ;; Shaded window still has full clickable titlebar height when titlebars are globally hidden
           (check "Shaded floating window retains full visible titlebar height even when titlebars are globally hidden"
                  (and (surface-shaded-p a)
                       (>= (surface-visible-height a) 24)))
           (click s 220 96) (click s 220 96)
           (check "Double click still unshades a shaded window while global titlebars are hidden"
                  (not (surface-shaded-p a)))
           (click s 220 96) (click s 220 96)
           (check "Double click on borderless window body does NOT spuriously shade it"
                  (not (surface-shaded-p a)))
           ;; Re-shade a so the subsequent allocation gate tests the shaded-window path too
           (invoke-command 'toggle-shade-window a) (pump s))
      (setf (generix.protocol:setting-value :show-window-titlebars :by :test) t)
      (pump s))
    (allocation-gate "Forced BSP frame with a shaded window" (lambda () (engine-tick eng :force-commit t)))
    (allocation-gate "Full idle session-step" (lambda () (pump s)))))

(defun wait-for (s predicate description)
  (loop with end = (+ (get-internal-real-time) (* 15 internal-time-units-per-second))
        for result = (funcall predicate) when result return result
        until (> (get-internal-real-time) end) do (session-step s :timeout-ms 10)
        finally (error "Timed out waiting for ~A" description)))

;; A colored 6x6 marker starts at (25,17) in the buffer, exactly the origin
;; of the advertised XDG window geometry. Check the compositor's readback.
(defparameter *offset-client-source*
  "#define _GNU_SOURCE
#include <wayland-client.h>
#include <sys/mman.h>
#include <unistd.h>
#include <string.h>
#include <stdint.h>
#include \"xdg-client.h\"

static struct wl_compositor *compositor;
static struct wl_shm *shm;
static struct xdg_wm_base *shell;
static struct wl_surface *surface;
static struct wl_buffer *buffer;

static void global(void *data, struct wl_registry *r, uint32_t name, const char *interface, uint32_t version) {
    if (!strcmp(interface, \"wl_compositor\"))
        compositor = wl_registry_bind(r, name, &wl_compositor_interface, 1);
    if (!strcmp(interface, \"wl_shm\")) shm = wl_registry_bind(r, name, &wl_shm_interface, 1);
    if (!strcmp(interface, \"xdg_wm_base\")) shell = wl_registry_bind(r, name, &xdg_wm_base_interface, 1);
}

static void removed(void *data, struct wl_registry *r, uint32_t name) {}
static void ping(void *data, struct xdg_wm_base *base, uint32_t serial) { xdg_wm_base_pong(base, serial); }
static void configured(void *data, struct xdg_surface *xdg, uint32_t serial) {
    xdg_surface_ack_configure(xdg, serial);
    xdg_surface_set_window_geometry(xdg, 25, 17, 160, 112);
    wl_surface_attach(surface, buffer, 0, 0);
    wl_surface_damage(surface, 0, 0, 210, 146);
    wl_surface_commit(surface);
}

int main(void) {
    struct wl_display *display = wl_display_connect(NULL);
    if (!display) return 1;
    struct wl_registry *registry = wl_display_get_registry(display);
    const struct wl_registry_listener globals = {global, removed};
    wl_registry_add_listener(registry, &globals, NULL);
    wl_display_roundtrip(display);
    if (!compositor || !shell || !shm) return 2;
    const struct xdg_wm_base_listener pings = {ping};
    xdg_wm_base_add_listener(shell, &pings, NULL);
    int size = 210 * 146 * 4, fd = memfd_create(\"geometry-probe\", MFD_CLOEXEC);
    if (fd < 0 || ftruncate(fd, size)) return 3;
    uint32_t *pixels = mmap(NULL, size, PROT_READ|PROT_WRITE, MAP_SHARED, fd, 0);
    if (pixels == MAP_FAILED) return 4;
    for (int y = 17; y < 129; ++y)
        for (int x = 25; x < 185; ++x)
            pixels[y * 210 + x] = x < 31 && y < 23 ? 0xffff00ff : 0xff006000;
    struct wl_shm_pool *pool = wl_shm_create_pool(shm, fd, size);
    buffer = wl_shm_pool_create_buffer(pool, 0, 210, 146, 210 * 4, WL_SHM_FORMAT_ARGB8888);
    close(fd);
    surface = wl_compositor_create_surface(compositor);
    struct xdg_surface *xdg = xdg_wm_base_get_xdg_surface(shell, surface);
    struct xdg_toplevel *top = xdg_surface_get_toplevel(xdg);
    xdg_toplevel_set_app_id(top, \"offset-probe\");
    const struct xdg_surface_listener configures = {configured};
    xdg_surface_add_listener(xdg, &configures, NULL);
    wl_surface_commit(surface);
    while (wl_display_dispatch(display) >= 0) {}
    return 0;
}")

(defun offset-test (s)
  (let* ((dir (uiop:ensure-directory-pathname
               (sb-posix:mkdtemp (namestring (merge-pathnames "wave-offset-XXXXXX" (uiop:temporary-directory))))))
         (xml "/usr/share/wayland-protocols/stable/xdg-shell/xdg-shell.xml")
         (eng (session-engine s)) (be (session-backend s)) (proc nil))
    (unwind-protect
         (progn
           (with-open-file (out (merge-pathnames "probe.c" dir) :direction :output)
             (write-string *offset-client-source* out))
           (dolist (cmd (list (list "wayland-scanner" "client-header" xml "xdg-client.h")
                              (list "wayland-scanner" "private-code" xml "xdg-client.c")
                              '("cc" "probe.c" "xdg-client.c" "-lwayland-client" "-o" "probe")))
             (uiop:run-program cmd :directory dir :error-output *error-output*))
           (setf proc (uiop:launch-program (list "env" (format nil "WAYLAND_DISPLAY=~A" (backend-display-name be))
                                                (namestring (merge-pathnames "probe" dir)))))
           (let ((entry (wait-for s (lambda () (find "offset-probe" (engine-list-active-surfaces eng)
                                                     :key #'surface-entry-app-id :test #'equal)) "offset client")))
             (engine-set-floating eng (surface-entry-id entry) t :x 90 :y 104 :width 300 :height 180)
             (pump s)
             (check "Readback places the XDG geometry marker at (90,104), applying its offset exactly once"
                    (wait-for s (lambda ()
                                  (multiple-value-bind (rgba width) (backend-capture-rgba be (engine-output-id eng))
                                    (flet ((marker (x y)
                                             (let ((i (* 4 (+ x (* y width)))))
                                               (and (= (aref rgba i) 255) (zerop (aref rgba (1+ i)))
                                                    (= (aref rgba (+ i 2)) 255)))))
                                      (and rgba (marker 90 104) (marker 95 109) (not (marker 89 104))
                                           (not (marker 96 109)))))) "offset marker"))))
      (when proc (uiop:terminate-process proc) (uiop:wait-process proc))
      (uiop:delete-directory-tree dir :validate t))))

;; Exercise the browser's own maximize/restore operation via the DevTools
;; browser endpoint. Chrome chooses a private loopback port for each fresh profile.
(defparameter *bounds-script*
  "const fs=require('node:fs'); (async()=>{
const [port,path]=fs.readFileSync(process.argv[1]+'/DevToolsActivePort','utf8').trim().split(String.fromCharCode(10));
const ws=new WebSocket('ws://127.0.0.1:'+port+path); await new Promise((ok,fail)=>{ws.onopen=ok;ws.onerror=fail});
let id=0; const call=(method,params={})=>new Promise((ok,fail)=>{const seq=++id;
 ws.onmessage=({data})=>{const r=JSON.parse(data);if(r.id===seq){if(r.error)fail(Error(r.error.message));else ok(r.result)}};
 ws.send(JSON.stringify({id:seq,method,params}))});
const {targetInfos}=await call('Target.getTargets');const target=targetInfos.find(t=>t.type==='page');
const {windowId}=await call('Browser.getWindowForTarget',{targetId:target.targetId});
const state=process.argv[2];
await call('Browser.setWindowBounds',{windowId,bounds:{windowState:state}});
const deadline=Date.now()+5000;
while ((await call('Browser.getWindowBounds',{windowId})).bounds.windowState!==state) {
 if (Date.now()>deadline) throw Error('Browser did not enter '+state);
 await new Promise(ok=>setTimeout(ok,20));
}
ws.close();
})().catch(e=>{console.error(e);process.exit(1)});")

(defun browser-state (s dir state)
  (let ((proc (uiop:launch-program (list "node" "-e" *bounds-script* (namestring dir) state)
                                   :error-output *error-output*)))
    (unwind-protect
         (progn (wait-for s (lambda () (not (uiop:process-alive-p proc))) state)
                (assert (zerop (uiop:wait-process proc))))
      (when (uiop:process-alive-p proc) (uiop:terminate-process proc)))))

(defun browser-test (s platform custom-frame)
  (let* ((eng (session-engine s)) (be (session-backend s))
         (dir (uiop:ensure-directory-pathname
               (sb-posix:mkdtemp (namestring (merge-pathnames "wave-chrome-XXXXXX" (uiop:temporary-directory))))))
         (display (if (equal platform "x11") (backend-xwayland-display be) (backend-display-name be)))
         (proc (progn
                 (assert (plusp (length display)))
                 (let ((prefs (merge-pathnames "Default/Preferences" dir)))
                   (ensure-directories-exist prefs)
                   (with-open-file (out prefs :direction :output :if-does-not-exist :create)
                     (format out "{\"browser\":{\"custom_chrome_frame\":~A}}" (if custom-frame "true" "false"))))
                 (uiop:launch-program
                  (list "env" (format nil "~A=~A" (if (equal platform "x11") "DISPLAY" "WAYLAND_DISPLAY") display)
                        "google-chrome-stable" (format nil "--ozone-platform=~A" platform)
                        (format nil "--user-data-dir=~A" dir) "--remote-debugging-port=0" "--no-first-run"
                        "--no-default-browser-check" "--disable-background-networking" "--disable-sync"
                        "--disable-gpu" "--disable-background-mode" "--disable-extensions" "--password-store=basic" "about:blank")
                  :error-output "build/wave-chrome.log" :if-error-output-exists :supersede))))
    (unwind-protect
         (let* ((entry (wait-for s (lambda () (find :foreign (engine-list-active-surfaces eng)
                                                     :key #'surface-entry-kind)) platform))
                (sid (surface-entry-id entry)))
           (wait-for s (lambda () (search "about:blank" (surface-entry-title entry))) "loaded browser window")
           (engine-set-floating eng sid t :x 40 :y 45 :width 650 :height 420)
           (pump s)
           (if custom-frame
               (progn
                 (check (format nil "~A Chrome CSD has one client quad at the exact window origin" platform)
                        (and (surface-client-decorated-p entry)
                             (equal (entry-ops eng entry) (list (cons 7 (geometry entry))))))
                 ;; The Lisp side of a physical press here used to close the client.
                 (click s (+ (surface-entry-x entry) (surface-entry-width entry) -18) (+ (surface-entry-y entry) 10)))
               (check "Chrome requesting system decorations receives a separate frame and inset content"
                      (let ((ops (entry-ops eng entry)))
                        (and (not (surface-client-decorated-p entry)) (= 5 (caar ops))
                             (equal (second ops) '(7 46 76 638 383))))))
           (wait-for s (lambda () (probe-file (merge-pathnames "DevToolsActivePort" dir))) "browser endpoint")
           (browser-state s dir "maximized")
           (wait-for s (lambda () (getf (surface-entry-ext entry) :before-maximize)) "maximize request")
           (check "Maximize retains the same mapped browser and covers the work area"
                  (and (surface-entry-active-p entry) (= sid (surface-entry-id entry))
                       (> (surface-entry-width entry) 650)))
           (browser-state s dir "normal")
           (wait-for s (lambda () (null (getf (surface-entry-ext entry) :before-maximize))) "restore request")
           (check "Unmaximize returns to the original rectangle with the browser alive"
                  (and (uiop:process-alive-p proc) (surface-entry-active-p entry)
                       (= sid (surface-entry-id entry)) (equal '(40 45 650 420) (geometry entry)))))
      (let ((entry (find :foreign (engine-list-active-surfaces eng) :key #'surface-entry-kind)))
        (when entry
          (backend-close-surface be (surface-entry-id entry))
          (loop repeat 300 while (uiop:process-alive-p proc) do (session-step s :timeout-ms 10))))
      (when (uiop:process-alive-p proc) (uiop:terminate-process proc))
      (uiop:wait-process proc)
      ;; Chrome utility processes can finish writing their cache just after its main process exits.
      (loop repeat 20 until (ignore-errors (uiop:delete-directory-tree dir :validate t) t)
            do (sleep 0.05)
            finally (when (probe-file dir) (uiop:delete-directory-tree dir :validate t))))))

(if (uiop:getenvp "GENERIX_WAVE_BROWSER_TEST")
    (dolist (mode '(:offset :wayland :x11 :system-frame))
      (let ((s (make-workspace-session :headless-p t :nested-p nil :width 1080 :height 720
                                       :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect
             (ecase mode
               (:offset (offset-test s))
               (:wayland (browser-test s "wayland" t))
               (:x11 (browser-test s "x11" t))
               (:system-frame (browser-test s "x11" nil)))
          (destroy-desktop-session s))))
    (progn
      (let ((s (make-workspace-session :library "build/libhal_mock.so" :headless-p t :nested-p nil
                                       :width 960 :height 640)))
        (unwind-protect (workspace-tests s) (destroy-desktop-session s)))
      ;; Both HALs export the same C symbols. Use a fresh linkage table for wlroots.
      (uiop:run-program (list "env" "GENERIX_WAVE_BROWSER_TEST=1" "sbcl" "--noinform" "--non-interactive"
                              "--load" (namestring *load-truename*))
                        :output *standard-output* :error-output *error-output*)))
