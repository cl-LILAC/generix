;;;; Standalone after make mock wlroots. Run the two HALs in separate SBCL images.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(defpackage #:generix.wave-f1-test (:use #:cl #:generix.hal #:generix.test-helpers))
(in-package #:generix.wave-f1-test)

(defvar *phase* 0)
(defvar *received* 0)
(declaim (type fixnum *phase* *received*))

(defun check-swipe (event strings)
  (declare (ignore strings) (type sb-sys:system-area-pointer event) (optimize (speed 3)))
  (when (= (event-kind event) +hal-ev-gesture-swipe+)
    (assert (= *phase* (hal-ev-gesture-phase event)))
    (assert (= 4 (hal-ev-gesture-fingers event)))
    (assert (= (if (= *phase* 2) 1 0) (hal-ev-gesture-cancelled event)))
    (assert (= (if (= *phase* 1) -2.25f0 0f0) (hal-ev-gesture-dx event)))
    (assert (= (if (= *phase* 1) 7.5f0 0f0) (hal-ev-gesture-dy event)))
    (assert (= 1f0 (hal-ev-gesture-scale event)))
    (assert (zerop (hal-ev-gesture-rotation event)))
    (setf *phase* (mod (1+ *phase*) 3))
    (incf *received*)))

(defun check-gestures (be)
  (let ((allocated 0))
    (dotimes (batch 65)
      (dotimes (i 24)
        (hal-inject-gesture-swipe be +hal-gesture-begin+ 4 0 0 nil)
        (hal-inject-gesture-swipe be +hal-gesture-update+ 4 -2.25 7.5 nil)
        (hal-inject-gesture-swipe be +hal-gesture-end+ 4 0 0 t))
      (loop with deadline = (+ (get-internal-real-time) (* 3 internal-time-units-per-second))
            until (= *received* (* 72 (1+ batch))) do
              (assert (< (get-internal-real-time) deadline))
              (backend-wait-events be 10)
              (let ((before (sb-ext:get-bytes-consed)))
                (backend-drain-events be #'check-swipe)
                (unless (zerop batch) (incf allocated (- (sb-ext:get-bytes-consed) before))))))
    (assert (zerop allocated) () "Gesture ring drain allocated ~D bytes" allocated)
    (record-check (format nil "~D swipe events checked after warmup, 0 B on ring drain" (* 64 72)) t)))

(defparameter *fixture-source*
"#include \"c/hal_wlroots.c\"
#include <wlr/interfaces/wlr_keyboard.h>
#include <wlr/interfaces/wlr_pointer.h>
#include <X11/Xlib.h>
#include <X11/Xatom.h>
#include <X11/Xutil.h>
#include <assert.h>

/* Observe the actual wlroots seat boundary, using its normal grab interface. */
static unsigned enters, keys[KEY_CNT][2];
static uint32_t depressed, ctrl_mask;
static void enter(struct wlr_seat_keyboard_grab *g, struct wlr_surface *s,
                  const uint32_t *codes, size_t n, const struct wlr_keyboard_modifiers *mods) {
    assert(codes == NULL && n == 0 && mods->depressed != 0);
    enters++;
}
static void key(struct wlr_seat_keyboard_grab *g, uint32_t time, uint32_t code, uint32_t state) {
    keys[code][state]++;
    if (code == KEY_L) assert(depressed & ctrl_mask);
}
static void mods(struct wlr_seat_keyboard_grab *g, const struct wlr_keyboard_modifiers *m) {
    depressed = m->depressed;
}
static void noop(struct wlr_seat_keyboard_grab *g) {}
static void input(struct wlr_keyboard *kb, uint32_t code, uint32_t state) {
    struct wlr_keyboard_key_event ev = {.keycode=code, .state=state, .update_state=true};
    wlr_keyboard_notify_key(kb, &ev);
}
static void *run_display(void *arg) {
    wl_display_run(arg);
    return NULL;
}

static void test_full_control_queue_stop(void) {
    hal_ctx_t *ctx = hal_create(NULL);
    ctx->wl_display = wl_display_create();
    struct wl_event_source *src = wl_event_loop_add_fd(wl_display_get_event_loop(ctx->wl_display),
        ctx->ctrl_fd, WL_EVENT_READABLE, on_ctrl_readable, ctx);
    assert(src);
    ctx->ctrl_head = MAX_CTRL_Q - 1;
    atomic_store(&ctx->running, true);
    ctx->thread_started = true;
    assert(pthread_create(&ctx->wlr_thread, NULL, run_display, ctx->wl_display) == 0);
    hal_stop(ctx);
    assert(!ctx->thread_started && ctx->ctrl_tail == 0);
    wl_event_source_remove(src);
    wl_display_destroy(ctx->wl_display);
    hal_destroy(ctx);
}

static _Atomic bool capture_returned;
static void *capture_caller(void *arg) {
    uint8_t dst[4];
    assert(hal_capture_rgba(arg, 0, dst, sizeof(dst), NULL, NULL) == -2);
    atomic_store(&capture_returned, true);
    return NULL;
}

static void test_capture_timeout(void) {
    hal_ctx_t *ctx = hal_create(NULL);
    atomic_store(&ctx->running, true);
    pthread_t caller;
    assert(pthread_create(&caller, NULL, capture_caller, ctx) == 0);
    struct pollfd ready = {.fd = ctx->ctrl_fd, .events = POLLIN};
    assert(poll(&ready, 1, 1000) == 1);
    pthread_mutex_lock(&ctx->cap_lock);
    assert(ctx->cap_pending && ctx->cap_dst);
    ctx->cap_in_progress = true; // hold a renderer borrow across the deadline
    uint8_t *borrow = ctx->cap_dst;
    while (ctx->cap_dst) {
        pthread_mutex_unlock(&ctx->cap_lock);
        nanosleep(&(struct timespec){.tv_nsec = 1000000}, NULL);
        pthread_mutex_lock(&ctx->cap_lock);
    }
    assert(!ctx->cap_pending && !atomic_load(&capture_returned));
    *borrow = 1;
    ctx->cap_in_progress = false;
    pthread_cond_broadcast(&ctx->cap_cond);
    pthread_mutex_unlock(&ctx->cap_lock);
    pthread_join(caller, NULL);
    assert(atomic_load(&capture_returned));
    hal_destroy(ctx);
}

static void test_input(void) {
    hal_ctx_t *ctx = hal_create(NULL);
    atomic_store(&ctx->running, true);
    ctx->wl_display = wl_display_create();
    ctx->seat = wlr_seat_create(ctx->wl_display, \"test\");
    wl_list_init(&ctx->keyboards);
    struct wlr_keyboard kb;
    const struct wlr_keyboard_impl impl = {.name=\"test\"};
    wlr_keyboard_init(&kb, &impl, \"test\");
    on_new_input(&ctx->new_input, &kb.base);
    const struct wlr_keyboard_grab_interface iface = {
        .key=key, .modifiers=mods, .enter=enter, .clear_focus=noop, .cancel=noop};
    struct wlr_seat_keyboard_grab grab = {.interface=&iface};
    wlr_seat_keyboard_start_grab(ctx->seat, &grab);
    input(&kb, KEY_LEFTMETA, 1);
    input(&kb, KEY_2, 1);
    assert(kb.num_keycodes == 2);
    struct wlr_surface dest = {0};
    enter_keyboard_focus(ctx, &dest);
    input(&kb, KEY_LEFTMETA, 0);
    input(&kb, KEY_2, 0);
    assert(enters == 1 && !keys[KEY_2][1] && !keys[KEY_2][0]);
    input(&kb, KEY_2, 1);
    input(&kb, KEY_2, 0);
    assert(keys[KEY_2][1] == 1 && keys[KEY_2][0] == 1);

    /* Refresh the keymap with an idle auxiliary keyboard attached. */
    struct wlr_keyboard aux;
    wlr_keyboard_init(&aux, &impl, \"aux\");
    on_new_input(&ctx->new_input, &aux.base);
    wlr_seat_set_keyboard(ctx->seat, &aux);
    hal_set_xkb_options(ctx, \"ctrl:nocaps\");
    on_ctrl_readable(ctx->ctrl_fd, WL_EVENT_READABLE, ctx);
    assert(wlr_seat_get_keyboard(ctx->seat) == &aux);
    ctrl_mask = 1u << xkb_keymap_mod_get_index(kb.keymap, XKB_MOD_NAME_CTRL);
    input(&kb, KEY_CAPSLOCK, 1);
    input(&kb, KEY_L, 1);
    input(&kb, KEY_L, 0);
    input(&kb, KEY_CAPSLOCK, 0);
    input(&kb, KEY_ENTER, 1);
    input(&kb, KEY_ENTER, 0);
    assert(keys[KEY_L][0] == 1 && keys[KEY_L][1] == 1 && !(depressed & ctrl_mask));
    assert(keys[KEY_ENTER][0] == 1 && keys[KEY_ENTER][1] == 1);

    hal_set_input_grab(ctx, HAL_GRAB_KEYBOARD);
    input(&kb, KEY_A, 1);
    hal_set_input_grab(ctx, 0);
    input(&kb, KEY_A, 0);
    assert(!keys[KEY_A][0] && !keys[KEY_A][1]);
    input(&kb, KEY_LEFTALT, 1);
    input(&kb, KEY_TAB, 1);
    input(&kb, KEY_LEFTALT, 0);
    input(&kb, KEY_TAB, 0);
    assert(keys[KEY_LEFTALT][0] == 1 && !keys[KEY_TAB][0] && !keys[KEY_TAB][1]);

    struct wlr_pointer p;
    const struct wlr_pointer_impl pi = {.name=\"test\"};
    wlr_pointer_init(&p, &pi, \"test\");
    listen_for_gestures(ctx, &p);
    struct wlr_pointer_pinch_begin_event b = {.pointer=&p, .fingers=3};
    struct wlr_pointer_pinch_update_event u = {.pointer=&p, .fingers=3, .dx=-4.5, .dy=7,
                                                .scale=1.25, .rotation=-15};
    struct wlr_pointer_pinch_end_event e = {.pointer=&p, .cancelled=true};
    uint32_t i = atomic_load(&ctx->ring.write_idx);
    wl_signal_emit_mutable(&p.events.pinch_begin, &b);
    wl_signal_emit_mutable(&p.events.pinch_update, &u);
    wl_signal_emit_mutable(&p.events.pinch_end, &e);
    assert(atomic_load(&ctx->ring.write_idx) == i+3);
    for (unsigned phase=0; phase<3; phase++) {
        hal_event_t *v = &ctx->ring.events[(i+phase) & HAL_EVENT_RING_MASK];
        assert(v->kind == HAL_EV_GESTURE_PINCH && v->u.gesture.fingers == 3);
        assert(v->u.gesture.phase == phase && v->u.gesture.cancelled == (phase == 2));
        if (phase == 1) assert(v->u.gesture.dx == -4.5 && v->u.gesture.dy == 7 &&
                               v->u.gesture.scale == 1.25 && v->u.gesture.rotation == -15);
    }
    wlr_pointer_finish(&p);
    wlr_seat_keyboard_end_grab(ctx->seat);
    wlr_keyboard_finish(&aux);
    wlr_keyboard_finish(&kb);
    wl_display_destroy(ctx->wl_display);
    hal_destroy(ctx);
}

/* Neither window uses override_redirect. Change the EWMH type while mapped. */
static int xclient(void) {
    Display *d = XOpenDisplay(NULL);
    if (!d) return 1;
    Window owner = XCreateSimpleWindow(d, DefaultRootWindow(d), 0,0,200,120,0,0,0);
    Window popup = XCreateSimpleWindow(d, DefaultRootWindow(d), 150,140,48,24,0,0,0x12ab56);
    Atom property = XInternAtom(d, \"_NET_WM_WINDOW_TYPE\", False);
    Atom type = XInternAtom(d, \"_NET_WM_WINDOW_TYPE_TOOLTIP\", False);
    XStoreName(d, owner, \"F1 owner\");
    XStoreName(d, popup, \"F1 popup\");
    XChangeProperty(d, popup, property, XA_ATOM, 32, PropModeReplace, (unsigned char *)&type, 1);
    XMapWindow(d, owner);
    XMapWindow(d, popup);
    XSync(d, False);
    char line[80];
    while (fgets(line, sizeof(line), stdin)) {
        line[strcspn(line, \"\\n\")] = 0;
        if (!strcmp(line,\"quit\")) break;
        if (!strcmp(line,\"unmap\")) {
            XUnmapWindow(d, popup);
            XUnmapWindow(d, owner);
            XSync(d, False);
        } else if (!strcmp(line,\"global\")) {
            XWMHints hints = {.flags=InputHint, .input=False};
            XSetWMHints(d, popup, &hints);
            Atom take = XInternAtom(d, \"WM_TAKE_FOCUS\", False);
            XSetWMProtocols(d, popup, &take, 1);
            XSync(d, False);
        } else if (!strcmp(line,\"accept\")) {
            XEvent msg;
            if (XCheckTypedWindowEvent(d, popup, ClientMessage, &msg) &&
                (Atom)msg.xclient.data.l[0] == XInternAtom(d, \"WM_TAKE_FOCUS\", False)) {
                XSetInputFocus(d, popup, RevertToParent, msg.xclient.data.l[1]);
                XSync(d, False);
                puts(\"accepted\");
            } else puts(\"waiting\");
            fflush(stdout);
        } else if (!strcmp(line,\"geometry\")) {
            XWindowAttributes a;
            assert(XGetWindowAttributes(d, popup, &a));
            printf(\"%d\\n\", a.width);
            fflush(stdout);
        } else if (!strcmp(line,\"focus\")) {
            Window focused;
            int revert;
            XGetInputFocus(d, &focused, &revert);
            puts(focused == owner ? \"owner\" : focused == popup ? \"popup\" : \"other\");
            fflush(stdout);
        } else {
            type = XInternAtom(d, line, False);
            XChangeProperty(d, popup, property, XA_ATOM, 32, PropModeReplace, (unsigned char *)&type, 1);
            XSync(d, False);
        }
    }
    XCloseDisplay(d);
    return 0;
}
int main(int argc, char **argv) {
    if (argc > 1) return xclient();
    alarm(12);
    test_capture_timeout();
    test_full_control_queue_stop();
    test_input();
    return 0;
}")

(defun compile-fixture (executable)
  (uiop:with-temporary-file (:stream out :pathname file :type "c")
    (write-string *fixture-source* out)
    (close out)
    (let ((flags (uiop:run-program '("pkg-config" "--cflags" "--libs" "wlroots-0.20"
                                     "wayland-server" "xkbcommon" "pixman-1" "libdrm" "x11")
                                   :output '(:string :stripped t))))
      (uiop:run-program (append (list "cc" "-std=c11" "-DWLR_USE_UNSTABLE" "-I." "-Ibuild" "-pthread"
                                      (namestring file) "-o" (namestring executable))
                                (uiop:split-string flags) '("-lm")) :error-output *error-output*))))

(defun check-xwayland (be exe)
  (let* ((proc (uiop:launch-program (list "env" (format nil "DISPLAY=~A" (backend-xwayland-display be))
                                          (namestring exe) "xclient")
                                    :input :stream :output :stream :error-output *error-output*))
         (input (uiop:process-info-input proc)) owner popup (maps 0) (unmaps 0))
    (labels ((send (line) (write-line line input) (finish-output input))
             (observe (ev strings)
               (cond ((= +hal-ev-surface-map+ (event-kind ev))
                      (incf maps)
                      (let ((title (ring-decode-utf8 strings (event-surface-map-title-off ev)
                                                     (event-surface-map-title-len ev))))
                        (cond ((equal title "F1 owner") (setf owner (event-target ev)))
                              ((equal title "F1 popup") (setf popup (event-target ev))))))
                     ((= +hal-ev-surface-unmap+ (event-kind ev))
                      (incf unmaps)
                      (cond ((eql popup (event-target ev)) (setf popup nil))
                            ((eql owner (event-target ev)) (setf owner nil))
                            (t (error "Unmap of unknown window ~D" (event-target ev)))))))
             (until (stage predicate)
               (loop with deadline = (+ (get-internal-real-time) (* 5 internal-time-units-per-second))
                     do (backend-wait-events be 10) (backend-drain-events be #'observe)
                     when (funcall predicate) return t
                     do (assert (< (get-internal-real-time) deadline) () "XWayland timeout at ~A: ~D maps/~D unmaps" stage maps unmaps)))
             (owner-focused ()
               (send "focus") (equal "owner" (read-line (uiop:process-info-output proc) nil))))
      (unwind-protect
           (progn
             (until :owner-map (lambda () owner))
             ;; Wait for the tooltip's pixels before asserting it never mapped
             ;; as a toplevel. A timeout alone could pass before XWayland maps it.
             (until :popup-pixels (lambda ()
                      (multiple-value-bind (pixels w h) (backend-capture-rgba be 0)
                        (declare (ignore h))
                        (when pixels
                          (let ((i (* 4 (+ 153 (* 143 w)))))
                            (and (= #x12 (aref pixels i)) (= #xab (aref pixels (+ i 1)))
                               (= #x56 (aref pixels (+ i 2)))))))))
             (assert (and (= maps 1) (not popup)))
             (backend-focus-surface be 0 owner)
             (until :owner-focus #'owner-focused)
             (loop for type in '("TOOLTIP" "POPUP_MENU" "DROPDOWN_MENU" "COMBO" "NOTIFICATION" "DND" "SPLASH")
                   for width from 121 do
               (send "_NET_WM_WINDOW_TYPE_NORMAL")
               (until :managed-popup (lambda () popup))
               (backend-configure-surface be popup width 80 1)
               (until :geometry (lambda ()
                        (send "geometry")
                        (= width (parse-integer (read-line (uiop:process-info-output proc))))))
               (assert (owner-focused))
               (send (concatenate 'string "_NET_WM_WINDOW_TYPE_" type))
               (until :passive (lambda () (null popup)))
               (assert (owner-focused)))
             (assert (= maps 8)) (assert (= unmaps 7))
             (record-check "Seven non-override-redirect EWMH roles are passive; configuring a background X11 window preserves focus" t)
             (send "global")
             (send "_NET_WM_WINDOW_TYPE_NORMAL")
             (until :managed-popup (lambda () popup))
             (backend-focus-surface be 0 popup)
             (until :accept (lambda () (send "accept") (equal "accepted" (read-line (uiop:process-info-output proc)))))
             (until :focus (lambda () (send "focus") (equal "popup" (read-line (uiop:process-info-output proc)))))
             (record-check "Globally active X11 client accepted WM_TAKE_FOCUS" t)
             ;; Verify live unscaled HiDPI XWayland (:scaled <-> :native) on a 1.5x output
             (let* ((orig-heads (backend-probe-outputs be))
                    (hidpi-heads (copy-tree orig-heads)))
               (setf (getf (first hidpi-heads) :width) 900
                     (getf (first hidpi-heads) :height) 600
                     (getf (first hidpi-heads) :scale) 1.5f0)
               (assert (backend-apply-output-config be hidpi-heads))
               (backend-set-xwayland-scale be 0)
               (backend-configure-surface be popup 200 100 1)
               (until :xw-scaled-200 (lambda ()
                        (send "geometry")
                        (= 200 (parse-integer (read-line (uiop:process-info-output proc))))))
               (backend-set-xwayland-scale be 1)
               (until :xw-native-300 (lambda ()
                        (send "geometry")
                        (= 300 (parse-integer (read-line (uiop:process-info-output proc))))))
               (backend-set-xwayland-scale be 0)
               (until :xw-restored-200 (lambda ()
                        (send "geometry")
                        (= 200 (parse-integer (read-line (uiop:process-info-output proc))))))
               (assert (backend-apply-output-config be orig-heads)))
             (record-check "XWayland live :scaled <-> :native toggles 200 <-> 300 physical px at 1.5x output scale" t)
             (send "unmap")
             (until :unmap (lambda () (not (or owner popup)))))
        ;; The lazy XWayland process may have inherited a pipe descriptor.
        ;; Give the test client an explicit exit command instead of awaiting EOF.
        (ignore-errors (send "quit"))
        (close input)
        (assert (zerop (uiop:wait-process proc)))))))

(defun check-xwayland-scale-abi (be)
  (assert (= 0 (backend-get-xwayland-scale be)))
  (assert (= 0 (backend-set-xwayland-scale be 1)))
  (assert (= 1 (backend-get-xwayland-scale be)))
  (assert (= 0 (backend-set-xwayland-scale be 0)))
  (assert (= 0 (backend-get-xwayland-scale be)))
  (record-check "HAL backend-set/get-xwayland-scale round-trips 0 -> 1 -> 0" t))

(defun run (library &optional exe)
  (load-hal-library library)
  (let ((be (make-c-hal-backend :headless-p t :width 400 :height 300)))
    (unwind-protect
         (progn (backend-start be) (check-xwayland-scale-abi be) (check-gestures be) (when exe (check-xwayland be exe)))
      (destroy-c-hal-backend be))))

;; The mock HAL runs in a second image, which reports and exits by itself. An
;; ASSERT that fails ends the run, and the summary counts it as one failure.
(with-checks ((if (uiop:getenvp "GENERIX_F1_TEST_MOCK") "Wave F1, mock HAL" "Wave F1"))
  (if (uiop:getenvp "GENERIX_F1_TEST_MOCK")
      (run "build/libhal_mock.so")
      (progn
        (uiop:run-program '("bash" "-n" "scripts/build-container.sh"))
        (uiop:run-program (list "env" "GENERIX_F1_TEST_MOCK=1" "sbcl" "--noinform" "--non-interactive"
                                "--load" (namestring *load-truename*))
                          :output *standard-output* :error-output *error-output*)
        (uiop:with-temporary-file (:stream file :pathname exe)
          (close file)
          (compile-fixture exe)
          (uiop:run-program (list (namestring exe)) :error-output *error-output*)
          (record-check "capture cancellation, saturated queue shutdown, wlroots seat enter and release routing, ctrl:nocaps Ctrl+L and Return, and pinch signal payloads" t)
          (run "build/libhal_wlroots.so" exe)))))
