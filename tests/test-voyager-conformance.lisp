;;;; tests/test-voyager-conformance.lisp
;;;;
;;;; Externally-grounded conformance suite for Generix Voyager (v0.2.0+),
;;;; structured around three upstream browser specifications:
;;;;   [W3C-UI]  W3C UI Events (KeyboardEvent/MouseEvent/WheelEvent) & W3C WebDriver
;;;;             core user interactions across live libhal_kms.so -> GXBR -> voyager-wpe
;;;;   [WPE-API] Upstream WPE WebKit TestWebKitAPI/WebKitGLib embedder contract +
;;;;             Chromium badssl-style local TLS matrix (self-signed, wrong-host, pins)
;;;;   [UX-SPEC] Qutebrowser-style daily-driver flows (hibernation scroll restore,
;;;;             inline group rename, Reform SHM rendering & strict 0 B idle gate)

(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/voyager"))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-voyager-conformance
  (:use #:cl #:generix.voyager #:generix.ui #:generix.windows #:generix.protocol
        #:generix.session #:generix.hal #:generix.tier1 #:generix.canvas
        #:generix.theme #:generix.settings #:generix.test-helpers)
  (:local-nicknames (#:notify #:generix.notifications)))

(in-package #:generix.test-voyager-conformance)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (cond fmt &rest args)
  (if cond
      (progn (incf *pass*) (format t "  [PASS] ~?~%" fmt args))
      (progn (incf *fail*) (format t "  [FAIL] ~?~%" fmt args))))

(defun pump (session &optional (n 20) (timeout-ms 10))
  (dotimes (i n)
    (session-step session :timeout-ms timeout-ms)))

(defun eval-js-sync (session tab code &key (iters 120))
  (let ((done nil) (ok nil) (val nil))
    (web-eval-js tab code
                 :callback (lambda (o v e)
                             (declare (ignore e))
                             (setf done t ok o val v)))
    (loop repeat iters
          do (session-step session :timeout-ms 15)
          until done)
    (values ok val)))

;; Direct FFI binding to libhal_kms.so's exported synthetic input helpers
(sb-alien:define-alien-routine ("kms_bridge_forward_pointer_axis" %kms-forward-axis)
    sb-alien:void
  (ctx sb-alien:system-area-pointer)
  (source sb-alien:unsigned-int)
  (discrete sb-alien:int)
  (dx sb-alien:single-float)
  (dy sb-alien:single-float))

(defun inject-motion (session x y)
  (let ((ctx (generix.hal::c-hal-backend-ctx (session-backend session))))
    (generix.hal::%hal-inject-pointer-motion ctx (float x 1.0f0) (float y 1.0f0))))

(defun inject-button (session btn state &optional (mods 0))
  (let ((ctx (generix.hal::c-hal-backend-ctx (session-backend session))))
    (generix.hal::%hal-inject-pointer-button ctx btn state mods)))

(defun inject-key (session kc ks mods state)
  (let ((ctx (generix.hal::c-hal-backend-ctx (session-backend session))))
    (generix.hal::%hal-inject-key ctx kc ks mods state)))

(defun inject-wheel (session discrete &optional (dx 0.0f0) (dy 0.0f0))
  (let ((ctx (generix.hal::c-hal-backend-ctx (session-backend session))))
    (%kms-forward-axis ctx 0 discrete (float dx 1.0f0) (float dy 1.0f0))))

(defun vp-screen-origin (app)
  (let* ((nw (generix.voyager::%voyager-find-native-window app))
         (entry (and nw (window-entry nw))))
    (multiple-value-bind (fx fy fw fh)
        (frame-content-geometry *active-theme*
                                (surface-entry-width entry)
                                (surface-entry-height entry))
      (declare (ignore fw fh))
      (values (+ (surface-entry-x entry) fx (slot-value app 'generix.voyager::vp-x))
              (+ (surface-entry-y entry) fy (slot-value app 'generix.voyager::vp-y))))))

(defun click-vp (session app rx ry &key (button 272) (mods 0))
  (multiple-value-bind (ox oy) (vp-screen-origin app)
    (let ((sx (+ ox rx)) (sy (+ oy ry)))
      (inject-motion session sx sy)
      (pump session 4 10)
      (inject-button session button 1 mods)
      (pump session 3 10)
      (inject-button session button 0 mods)
      (pump session 6 10))))

(defun tap-key (session kc ks &optional (mods 0))
  (inject-key session kc ks mods 1)
  (pump session 2 8)
  (inject-key session kc ks mods 0)
  (pump session 3 8))

(format t "~&=== Generix Voyager Conformance Suite ([W3C-UI] + [WPE-API] + [UX-SPEC]) ===~%")

(with-temp-dir (tmp "voyager-conf-" :in "build/")
  (let* ((srv-py   (namestring (merge-pathnames "conf-srv.py" tmp)))
         (http-pf  (namestring (merge-pathnames "http-port.txt" tmp)))
         (tls1-pf  (namestring (merge-pathnames "tls1-port.txt" tmp)))
         (tls2-pf  (namestring (merge-pathnames "tls2-port.txt" tmp)))
         (cert1    (namestring (merge-pathnames "self.crt" tmp)))
         (key1     (namestring (merge-pathnames "self.key" tmp)))
         (cert2    (namestring (merge-pathnames "wrong.crt" tmp)))
         (key2     (namestring (merge-pathnames "wrong.key" tmp)))
         (dl-dir   (namestring (merge-pathnames "downloads/" tmp)))
         (up-file  (namestring (merge-pathnames "upload-sample.txt" tmp)))
         (state-d  (namestring (merge-pathnames "state/" tmp))))
    (ensure-directories-exist dl-dir)
    (ensure-directories-exist state-d)
    (with-open-file (o up-file :direction :output :if-exists :supersede)
      (write-string "VOYAGER-UPLOAD-CONTENT" o))

    ;; Generate BadSSL-style local certs:
    ;; 1) Self-signed matching 127.0.0.1 (unknown-ca)
    (sb-ext:run-program "openssl"
                        (list "req" "-x509" "-newkey" "rsa:2048" "-nodes"
                              "-keyout" key1 "-out" cert1 "-days" "1"
                              "-subj" "/CN=127.0.0.1"
                              "-addext" "subjectAltName=IP:127.0.0.1")
                        :search t :output nil :error nil :wait t)
    ;; 2) Wrong-host cert (bad-identity + unknown-ca)
    (sb-ext:run-program "openssl"
                        (list "req" "-x509" "-newkey" "rsa:2048" "-nodes"
                              "-keyout" key2 "-out" cert2 "-days" "1"
                              "-subj" "/CN=wrong.example.test"
                              "-addext" "subjectAltName=DNS:wrong.example.test")
                        :search t :output nil :error nil :wait t)

    ;; Local deterministic multi-endpoint HTTP + 2x HTTPS test server
    (with-open-file (o srv-py :direction :output :if-exists :supersede)
      (write-string
"import http.server, ssl, sys, threading, urllib.parse

class ConfHandler(http.server.BaseHTTPRequestHandler):
    def send_html(self, body, status=200, extra_headers=None):
        data = body.encode('utf-8')
        self.send_response(status)
        self.send_header('Content-Type', 'text/html; charset=utf-8')
        self.send_header('Content-Length', str(len(data)))
        if extra_headers:
            for k, v in extra_headers:
                self.send_header(k, v)
        self.end_headers()
        self.wfile.write(data)

    def do_GET(self):
        parsed = urllib.parse.urlparse(self.path)
        p = parsed.path
        qs = urllib.parse.parse_qs(parsed.query)
        if p == '/page1':
            self.send_html('''<!doctype html><html><head><title>PAGE-ONE</title>
<style>body{margin:0;padding:0;font-family:sans-serif;}
a{display:block;position:absolute;left:20px;width:260px;height:40px;background:#cce;}
#lnk{top:20px;} #bg{top:80px;}
#q{position:absolute;left:20px;top:140px;width:260px;height:36px;}
#clip{position:absolute;left:20px;top:200px;width:260px;height:36px;}
#src{position:absolute;left:20px;top:260px;width:260px;height:36px;}
#up{position:absolute;left:20px;top:320px;width:260px;height:36px;}
</style></head><body>
<a id=\"lnk\" href=\"/page2\">Go Page Two</a>
<a id=\"bg\" href=\"/bg-target\">Open In Background</a>
<form action=\"/submit\" method=\"get\"><input id=\"q\" name=\"q\" type=\"text\"></form>
<input id=\"clip\" type=\"text\" value=\"\">
<input id=\"src\" type=\"text\" value=\"WEBPAGE-COPY-99\">
<input id=\"up\" type=\"file\">
<script>
document.getElementById('q').addEventListener('keydown', function(e){
  document.body.dataset.lastKey = e.key;
  document.body.dataset.lastShift = String(!!e.shiftKey);
});
</script></body></html>''')
        elif p == '/page2':
            self.send_html('<!doctype html><html><head><title>PAGE-TWO</title></head><body><h1>Page Two</h1></body></html>')
        elif p == '/bg-target':
            self.send_html('<!doctype html><html><head><title>BG-TAB-OK</title></head><body><h1>BG</h1></body></html>')
        elif p == '/redir':
            self.send_response(302)
            self.send_header('Location', '/final')
            self.end_headers()
        elif p == '/final':
            self.send_html('<!doctype html><html><head><title>FINAL-REDIR</title></head><body><h1>Final</h1></body></html>')
        elif p == '/submit':
            qv = qs.get('q', [''])[0]
            self.send_html(f'<!doctype html><html><head><title>SUBMIT:{qv}</title></head><body>{qv}</body></html>')
        elif p == '/tall':
            rows = ''.join(f'<div style=\"height:40px\">Row {i} LILACBERRY</div>' if i < 4 else f'<div style=\"height:40px\">Row {i}</div>' for i in range(120))
            self.send_html(f'<!doctype html><html><head><title>TALL-PAGE</title></head><body style=\"margin:0\">{rows}</body></html>')
        elif p == '/set-cookie':
            self.send_html('<!doctype html><html><head><title>COOKIE-SET</title></head><body><script>localStorage.setItem(\"v_key\",\"LILAC_LS\");</script>Set</body></html>',
                           extra_headers=[('Set-Cookie', 'v_session=LILAC42; Path=/; Max-Age=3600')])
        elif p == '/check-cookie':
            ck = self.headers.get('Cookie', '')
            self.send_html(f'<!doctype html><html><head><title>CK:{ck}</title></head><body>{ck}</body></html>')
        elif p == '/download/report.txt':
            payload = b'VOYAGER-DL-PAYLOAD'
            self.send_response(200)
            self.send_header('Content-Type', 'application/octet-stream')
            self.send_header('Content-Disposition', 'attachment; filename=\"report.txt\"')
            self.send_header('Content-Length', str(len(payload)))
            self.end_headers()
            self.wfile.write(payload)
        elif p == '/reform-feed':
            posts = ''.join(f'<div style=\"padding:6px;border-bottom:1px solid #ccc;background:#f8f6f0\">Post #{i}: Generix Lisp Desktop on MNT Reform</div>' for i in range(200))
            self.send_html(f'<!doctype html><html><head><title>REFORM-FEED</title></head><body style=\"margin:0;background:#c84b31\">{posts}</body></html>')
        elif p == '/anim-shm':
            self.send_html('<!doctype html><html><head><title>ANIM-SHM-START</title></head><body style=\"margin:0;background:#eef\"><div id=\"c\" style=\"font:48px monospace;padding:40px\">0</div><script>let n=0; const t=setInterval(()=>{ n++; document.body.style.background=(n%2?\"#c84b31\":\"#2a6f97\"); document.getElementById(\"c\").textContent=\"Frame \"+n; if(n>=15){ clearInterval(t); document.title=\"ANIM-SHM-DONE\"; } }, 30);</script></body></html>')
        else:
            self.send_html('<!doctype html><html><head><title>TLS-OK</title></head><body><h1>TLS OK</h1></body></html>')

    def log_message(self, *a): pass

class TLSHandler(ConfHandler):
    def do_GET(self):
        self.send_html('<!doctype html><html><head><title>TLS-SELF-SIGNED-OK</title></head><body>TLS OK</body></html>')

http_srv = http.server.ThreadingHTTPServer(('127.0.0.1', 0), ConfHandler)
tls1_srv = http.server.ThreadingHTTPServer(('127.0.0.1', 0), TLSHandler)
ctx1 = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
ctx1.load_cert_chain(sys.argv[4], sys.argv[5])
tls1_srv.socket = ctx1.wrap_socket(tls1_srv.socket, server_side=True)

tls2_srv = http.server.ThreadingHTTPServer(('127.0.0.1', 0), TLSHandler)
ctx2 = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
ctx2.load_cert_chain(sys.argv[6], sys.argv[7])
tls2_srv.socket = ctx2.wrap_socket(tls2_srv.socket, server_side=True)

open(sys.argv[1], 'w').write(str(http_srv.server_address[1]))
open(sys.argv[2], 'w').write(str(tls1_srv.server_address[1]))
open(sys.argv[3], 'w').write(str(tls2_srv.server_address[1]))

for s in (http_srv, tls1_srv, tls2_srv):
    threading.Thread(target=s.serve_forever, daemon=True).start()
threading.Event().wait()
" o))

    (let ((srv (sb-ext:run-program "python3"
                                   (list srv-py http-pf tls1-pf tls2-pf cert1 key1 cert2 key2)
                                   :search t :wait nil :output nil :error nil)))
      (unwind-protect
           (progn
             (loop repeat 60 until (and (probe-file http-pf) (probe-file tls1-pf) (probe-file tls2-pf))
                   do (sleep 0.05))
             (let* ((http-port (string-trim '(#\Space #\Newline #\Return) (uiop:read-file-string http-pf)))
                    (tls1-port (string-trim '(#\Space #\Newline #\Return) (uiop:read-file-string tls1-pf)))
                    (tls2-port (string-trim '(#\Space #\Newline #\Return) (uiop:read-file-string tls2-pf)))
                    (base-http (format nil "http://127.0.0.1:~A" http-port))
                    (base-tls1 (format nil "https://127.0.0.1:~A/" tls1-port))
                    (base-tls2 (format nil "https://127.0.0.1:~A/" tls2-port))
                    (*voyager-state-dir* state-d)
                    (*voyager-profile-mode* :desktop)
                    (*voyager-force-shm-p* nil)
                    (*voyager-tls-pins* nil)
                    (*voyager-groups* nil)
                    (*voyager-windows* nil)
                    (*voyager-downloads* nil)
                    (session (make-workspace-session :backend :kms :nested-p nil :headless-p t
                                                     :width 1280 :height 800
                                                     :launch-listener-p nil
                                                     :launch-inspector-p nil)))
               (unwind-protect
                    (let* ((*active-session* session)
                           (be (session-backend session)))
                      (switch-theme :litho-stone)
                      (setf (setting-value :gpu-ui) t
                            generix.gpu-ui:*gpu-ui-enabled-p* t
                            (setting-value :gpu-ui-materials) :rich)
                      (pump session 6 8)
                      (let* ((app (voyager-open-window))
                             (tab (web-open (format nil "~A/page1" base-http) :window app)))
                        ;; Wait for page1 + GXBR surface claim
                        (loop repeat 160
                              do (session-step session :timeout-ms 25)
                              until (and (string= "PAGE-ONE" (web-tab-title tab))
                                         (/= (web-tab-surface-id tab) +hal-handle-null+)))
                        (pump session 10 10)

                        ;; ====================================================
                        ;; [W3C-UI] Live GXBR Input, Chords, Wheel, Clipboard, Resize
                        ;; ====================================================
                        (format t "~&--- [W3C-UI] Live GXBR Input & Viewport Conformance ---~%")
                        ;; Release chrome focus onto webpage by clicking neutral area
                        (click-vp session app 400 20)
                        (pump session 6 10)

                        ;; 1. Pointer motion -> hover URL (:tab-hover + status bar)
                        (multiple-value-bind (ox oy) (vp-screen-origin app)
                          (inject-motion session (+ ox 80) (+ oy 40))
                          (loop repeat 60
                                do (session-step session :timeout-ms 15)
                                until (search "/page2" (web-tab-hover-url tab)))
                          (check (search "/page2" (web-tab-hover-url tab))
                                 "[W3C-UI] Pointer motion over <a> updates :tab-hover (got ~S)"
                                 (web-tab-hover-url tab))
                          (check (search "Link:" (ui-label-text (generix.voyager::voyager-status-lbl app)))
                                 "[W3C-UI] Status bar displays hovered link URL (~S)"
                                 (ui-label-text (generix.voyager::voyager-status-lbl app))))

                        ;; 2. Middle-click link -> opens in background tab without stealing focus!
                        (let ((before-n (length (voyager-all-tabs))))
                          (click-vp session app 80 100 :button 274)
                          (loop repeat 80
                                do (session-step session :timeout-ms 20)
                                until (> (length (voyager-all-tabs)) before-n))
                          (let ((bg (find-if (lambda (x) (search "/bg-target" (web-tab-url x)))
                                             (voyager-all-tabs))))
                            (check (and bg (= (length (voyager-all-tabs)) (1+ before-n))
                                        (eq (voyager-active-tab app) tab))
                                   "[W3C-UI] Middle-click (BTN_MIDDLE=274) opens exactly 1 background tab without stealing focus (count ~D->~D)"
                                   before-n (length (voyager-all-tabs)))
                            (when bg (web-close-tab bg))))

                        ;; 3. Click into <input id="q">, type real keys with Shift, submit via Enter!
                        (click-vp session app 80 158 :button 272)
                        (pump session 6 10)
                        ;; 'h' (evdev 35), 'i' (evdev 23), Shift+'!' (evdev 2, ks #x21, mods 1)
                        (tap-key session 35 #x68 0)
                        (tap-key session 23 #x69 0)
                        (tap-key session 2 #x21 1)
                        (pump session 6 10)
                        (multiple-value-bind (ok val)
                            (eval-js-sync session tab "JSON.stringify({v:document.getElementById('q').value, k:document.body.dataset.lastKey, s:document.body.dataset.lastShift})")
                          (check (and ok (search "\"v\":\"hi!\"" val) (search "\"k\":\"!\"" val) (search "\"s\":\"true\"" val))
                                 "[W3C-UI] Real GXBR KeyboardEvent typed 'hi!' with shiftKey=true into <input> (got ~S)" val))

                        ;; 4. Browser chords while webpage <input> holds focus!
                        (check (not (app-wants-keyboard-grab-p app))
                               "[W3C-UI] Webpage focus releases keyboard grab (bare keys reach page)")
                        ;; Ctrl+= zooms in, Ctrl+0 resets
                        (tap-key session 13 #x3D 4)
                        (pump session 4 10)
                        (check (> (web-tab-zoom tab) 1.05)
                               "[W3C-UI] Ctrl+= chord works while webpage has focus (zoom=~,2F)" (web-tab-zoom tab))
                        (tap-key session 11 #x30 4)
                        (pump session 4 10)
                        (check (< (abs (- (web-tab-zoom tab) 1.0)) 0.01)
                               "[W3C-UI] Ctrl+0 resets zoom to 1.0 (zoom=~,2F)" (web-tab-zoom tab))
                        ;; Ctrl+Space opens Spacemacs leader HUD over live webpage; Esc closes it
                        (tap-key session 57 #x20 4)
                        (pump session 4 10)
                        (check (voyager-leader-active-p app)
                               "[W3C-UI] Ctrl+Space activates leader HUD while webpage has focus")
                        (tap-key session 1 #xFF1B 0)
                        (pump session 4 10)
                        (check (not (voyager-leader-active-p app))
                               "[W3C-UI] Esc dismisses leader HUD and returns focus to webpage")

                        ;; 5. Two-way GXBR Clipboard (Host -> WPE Ctrl+V AND WPE Ctrl+C -> Host)!
                        (backend-clipboard-set be "GENERIX-PASTE-42")
                        (pump session 6 10)
                        (click-vp session app 80 218 :button 272)
                        (pump session 6 10)
                        ;; Ctrl+V (evdev 47, ks #x76, mods 4)
                        (tap-key session 47 #x76 4)
                        (pump session 10 15)
                        (multiple-value-bind (ok val)
                            (eval-js-sync session tab "document.getElementById('clip').value")
                          (check (and ok (string= "GENERIX-PASTE-42" val))
                                 "[W3C-UI] Host->WPE GXBR clipboard paste (Ctrl+V) delivered text (got ~S)" val))

                        ;; Select text in #src and press Ctrl+C -> check Generix host clipboard!
                        (eval-js-sync session tab "(() => { const el = document.getElementById('src'); el.focus(); el.select(); return 'sel'; })()")
                        (pump session 6 10)
                        (tap-key session 46 #x63 4)
                        (loop repeat 40
                              do (session-step session :timeout-ms 15)
                              until (string= "WEBPAGE-COPY-99" (or (backend-clipboard-get be) "")))
                        (let ((got-clip (backend-clipboard-get be)))
                          (check (string= "WEBPAGE-COPY-99" (or got-clip ""))
                                 "[W3C-UI] WPE->Host GXBR clipboard copy (Ctrl+C) synced back to Generix (got ~S)" got-clip))

                        ;; 6. Form submit via Enter key + primary click navigation + 302 Redirect + Back/Forward
                        (click-vp session app 80 158 :button 272)
                        (pump session 4 10)
                        (tap-key session 28 #xFF0D 0) ;; Enter submits form
                        (loop repeat 120
                              do (session-step session :timeout-ms 20)
                              until (string= "SUBMIT:hi!" (web-tab-title tab)))
                        (check (string= "SUBMIT:hi!" (web-tab-title tab))
                               "[W3C-UI] Form submission via Enter key navigated cleanly (title=~S)" (web-tab-title tab))

                        ;; Navigate /page1 -> click #lnk -> /page2 -> /redir (302 -> /final) -> Back -> Forward
                        (web-navigate tab (format nil "~A/page1" base-http))
                        (loop repeat 100 do (session-step session :timeout-ms 15) until (string= "PAGE-ONE" (web-tab-title tab)))
                        (pump session 8 10)
                        (click-vp session app 80 40 :button 272)
                        (loop repeat 100 do (session-step session :timeout-ms 15) until (string= "PAGE-TWO" (web-tab-title tab)))
                        (check (string= "PAGE-TWO" (web-tab-title tab))
                               "[W3C-UI] Primary mouse click on <a> navigated to /page2 (title=~S)" (web-tab-title tab))

                        (web-navigate tab (format nil "~A/redir" base-http))
                        (loop repeat 100 do (session-step session :timeout-ms 15) until (string= "FINAL-REDIR" (web-tab-title tab)))
                        (check (and (string= "FINAL-REDIR" (web-tab-title tab)) (web-tab-can-back-p tab))
                               "[W3C-UI] HTTP 302 redirect followed cleanly with history back enabled")
                        (web-back tab)
                        (loop repeat 100 do (session-step session :timeout-ms 15) until (string= "PAGE-TWO" (web-tab-title tab)))
                        (check (and (string= "PAGE-TWO" (web-tab-title tab)) (web-tab-can-fwd-p tab))
                               "[W3C-UI] History web-back restored /page2 with forward enabled")
                        (web-forward tab)
                        (loop repeat 100 do (session-step session :timeout-ms 15) until (string= "FINAL-REDIR" (web-tab-title tab)))
                        (check (string= "FINAL-REDIR" (web-tab-title tab))
                               "[W3C-UI] History web-forward returned to /final")

                        ;; 7. Live Viewport Resize / Rail Toggle Reflow (window.innerWidth)
                        (multiple-value-bind (ok1 w1s) (eval-js-sync session tab "String(window.innerWidth)")
                          (let ((w1 (and ok1 (parse-integer w1s :junk-allowed t))))
                            (web-toggle-rail app)
                            (pump session 20 15)
                            (multiple-value-bind (ok2 w2s) (eval-js-sync session tab "String(window.innerWidth)")
                              (let ((w2 (and ok2 (parse-integer w2s :junk-allowed t))))
                                (check (and w1 w2 (> (- w2 w1) 180))
                                       "[W3C-UI] Ctrl+B rail toggle reflowed WPE viewport width (~A -> ~A px)" w1 w2)))
                            (web-toggle-rail app)
                            (pump session 15 15)))

                        ;; 8. W3C WheelEvent scroll direction & step magnitude
                        (web-navigate tab (format nil "~A/tall" base-http))
                        (loop repeat 100 do (session-step session :timeout-ms 15) until (string= "TALL-PAGE" (web-tab-title tab)))
                        (pump session 10 10)
                        (multiple-value-bind (ox oy) (vp-screen-origin app)
                          (inject-motion session (+ ox 200) (+ oy 200))
                          (pump session 4 10)
                          ;; Scroll DOWN (+3 discrete ticks)
                          (inject-wheel session 3)
                          (pump session 12 15)
                          (multiple-value-bind (ok1 sy1s) (eval-js-sync session tab "String(Math.round(window.scrollY))")
                            (let ((sy1 (and ok1 (parse-integer sy1s :junk-allowed t))))
                              (check (and sy1 (> sy1 20) (< sy1 800))
                                     "[W3C-UI] Discrete wheel down (+3) scrolled window.scrollY downward (y=~A)" sy1)
                              ;; Scroll UP (-3 discrete ticks)
                              (inject-wheel session -3)
                              (pump session 12 15)
                              (multiple-value-bind (ok2 sy2s) (eval-js-sync session tab "String(Math.round(window.scrollY))")
                                (let ((sy2 (and ok2 (parse-integer sy2s :junk-allowed t))))
                                  (check (and sy1 sy2 (< sy2 sy1))
                                         "[W3C-UI] Discrete wheel up (-3) scrolled back upward (~A -> ~A)" sy1 sy2))))))

                        ;; ====================================================
                        ;; [WPE-API] Embedder Contract + BadSSL Matrix
                        ;; ====================================================
                        (format t "~&--- [WPE-API] WebKitGLib Embedder Contract & BadSSL TLS Matrix ---~%")

                        ;; 9. Find-in-page match count (:tab-find-count + label)
                        (web-find tab "LILACBERRY")
                        (loop repeat 60 do (session-step session :timeout-ms 15) until (= 4 (web-tab-find-count tab)))
                        (check (and (= 4 (web-tab-find-count tab))
                                    (string= "4 matches" (ui-label-text (generix.voyager::voyager-find-count-lbl app))))
                               "[WPE-API] Find-in-page counted 4 matches & updated find bar label (count=~D lbl=~S)"
                               (web-tab-find-count tab) (ui-label-text (generix.voyager::voyager-find-count-lbl app)))
                        (web-find-clear tab)
                        (check (zerop (web-tab-find-count tab))
                               "[WPE-API] web-find-clear reset match count to 0")

                        ;; 10. JS Script Dialogs (alert / confirm / prompt)
                        (let ((seen-types nil))
                          (let ((*script-dialog-handler*
                                  (lambda (tb dtype msg def)
                                    (declare (ignore tb msg def))
                                    (push dtype seen-types)
                                    (ecase dtype
                                      (:alert   (values t ""))
                                      (:confirm (values t ""))
                                      (:prompt  (values t "Simon-Prompt"))))))
                            (multiple-value-bind (ok val)
                                (eval-js-sync session tab
                                              "(() => { alert('hi'); const c = confirm('ok?'); const p = prompt('who?', 'def'); return c + '|' + p; })()")
                              (check (and ok (string= "true|Simon-Prompt" val)
                                          (member :alert seen-types)
                                          (member :confirm seen-types)
                                          (member :prompt seen-types))
                                     "[WPE-API] WebKitScriptDialog alert/confirm/prompt round-trip (val=~S seen=~S)"
                                     val (nreverse seen-types)))))

                        ;; 11. File Chooser (<input type="file">)
                        (web-navigate tab (format nil "~A/page1" base-http))
                        (loop repeat 100 do (session-step session :timeout-ms 15) until (string= "PAGE-ONE" (web-tab-title tab)))
                        (pump session 8 10)
                        (let ((fc-called nil))
                          (let ((*file-chooser-handler*
                                  (lambda (tb mult)
                                    (declare (ignore tb mult))
                                    (setf fc-called t)
                                    (list up-file))))
                            (click-vp session app 80 338 :button 272)
                            (loop repeat 80 do (session-step session :timeout-ms 15) until fc-called)
                            (pump session 10 15)
                            (multiple-value-bind (ok fname)
                                (eval-js-sync session tab "(() => { const f = document.getElementById('up').files; return f && f.length ? f[0].name : ''; })()")
                              (check (and fc-called ok (string= "upload-sample.txt" fname))
                                     "[WPE-API] WebKitFileChooserRequest attached real file to <input type=file> (name=~S)" fname))))

                        ;; 12. Downloads end-to-end + duplicate filename deduplication
                        (let ((*download-policy-fn*
                                (lambda (dl)
                                  (values t (generix.voyager::%unique-download-path dl-dir (web-download-filename dl))))))
                          (web-navigate tab (format nil "~A/download/report.txt" base-http))
                          (loop repeat 120
                                do (session-step session :timeout-ms 20)
                                until (and *voyager-downloads*
                                           (eq :done (web-download-state (first *voyager-downloads*)))))
                          (let* ((dl1 (first *voyager-downloads*))
                                 (p1 (and dl1 (web-download-dest dl1))))
                            (check (and dl1 (eq :done (web-download-state dl1))
                                        (probe-file p1)
                                        (string= "VOYAGER-DL-PAYLOAD" (uiop:read-file-string p1)))
                                   "[WPE-API] WebKitDownload saved attachment with exact bytes (~S)" p1))
                          ;; Second download of same filename must dedupe to "report (1).txt"
                          (web-navigate tab (format nil "~A/download/report.txt" base-http))
                          (loop repeat 120
                                do (session-step session :timeout-ms 20)
                                until (and (>= (length *voyager-downloads*) 2)
                                           (eq :done (web-download-state (first *voyager-downloads*)))))
                          (let* ((dl2 (first *voyager-downloads*))
                                 (p2 (and dl2 (web-download-dest dl2))))
                            (check (and dl2 (eq :done (web-download-state dl2))
                                        (search "report (1).txt" p2)
                                        (probe-file p2))
                                   "[WPE-API] Duplicate download deduplicated without clobbering (~S)" p2)))

                        ;; 13. Load-failed native error card (connection refused on closed ephemeral port)
                        (let* ((closed-port
                                 (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
                                   (unwind-protect
                                        (progn
                                          (sb-bsd-sockets:socket-bind s #(127 0 0 1) 0)
                                          (nth-value 1 (sb-bsd-sockets:socket-name s)))
                                     (sb-bsd-sockets:socket-close s))))
                               (err-tab (web-open (format nil "http://127.0.0.1:~D/" closed-port) :window app)))
                          (loop repeat 120
                                do (session-step session :timeout-ms 20)
                                until (web-tab-load-error err-tab))
                          (let ((nw (generix.voyager::%voyager-find-native-window app)))
                            (check (and (web-tab-load-error err-tab)
                                        nw (zerop (surface-entry-embedded-foreign-id (window-entry nw))))
                                   "[WPE-API] Connection-refused triggers :tab-load-failed error card & detaches surface (err=~S)"
                                   (web-tab-load-error err-tab)))
                          (web-close-tab err-tab))

                        ;; 14. BadSSL matrix: wrong-host (bad-identity) + self-signed (unknown-ca) + persistent TLS pin
                        (let ((bad-tab (web-open base-tls2 :window app)))
                          (loop repeat 120
                                do (session-step session :timeout-ms 25)
                                until (web-tab-tls-error bad-tab))
                          (let ((te (web-tab-tls-error bad-tab)))
                            (check (and te (search "bad-identity" (or (getf te :errors) ""))
                                        (= 64 (length (or (getf te :fingerprint) ""))))
                                   "[WPE-API] BadSSL wrong-host triggers bad-identity + 64-hex SHA-256 fingerprint (~S)" te))
                          (web-close-tab bad-tab))

                        ;; Self-signed cert: Trust & Remember -> persists to tls-pins.sexp
                        (let ((pin-tab (web-open base-tls1 :window app)))
                          (loop repeat 120
                                do (session-step session :timeout-ms 25)
                                until (web-tab-tls-error pin-tab))
                          (check (and (web-tab-tls-error pin-tab)
                                      (search "unknown-ca" (getf (web-tab-tls-error pin-tab) :errors)))
                                 "[WPE-API] BadSSL self-signed triggers unknown-ca")
                          (web-allow-tls pin-tab t)
                          (loop repeat 140
                                do (session-step session :timeout-ms 25)
                                until (string= "TLS-SELF-SIGNED-OK" (web-tab-title pin-tab)))
                          (check (and (string= "TLS-SELF-SIGNED-OK" (web-tab-title pin-tab))
                                      (probe-file (merge-pathnames "tls-pins.sexp" state-d)))
                                 "[WPE-API] web-allow-tls :remember-p t loaded page & persisted tls-pins.sexp")
                          (web-close-tab pin-tab))

                        ;; 15. Persistent Cookies & localStorage + Remembered TLS Pin across FULL daemon restart!
                        (web-select-tab tab :window app)
                        (web-navigate tab (format nil "~A/set-cookie" base-http))
                        (loop repeat 100 do (session-step session :timeout-ms 20) until (string= "COOKIE-SET" (web-tab-title tab)))
                        (pump session 15 15)

                        ;; Hard restart voyager-wpe!
                        (voyager-stop-engine)
                        (setf (web-tab-lifecycle tab) :hibernated
                              (web-tab-surface-id tab) 0)
                        (setf *voyager-tls-pins* nil)
                        (voyager-load-tls-pins)
                        (pump session 5 10)

                        ;; Verify cookies + localStorage survived restart
                        (web-navigate tab (format nil "~A/check-cookie" base-http))
                        (loop repeat 160 do (session-step session :timeout-ms 25)
                              until (search "CK:" (web-tab-title tab)))
                        (multiple-value-bind (ok ls-val)
                            (eval-js-sync session tab "localStorage.getItem('v_key') || ''")
                          (check (and (search "v_session=LILAC42" (web-tab-title tab))
                                      ok (string= "LILAC_LS" ls-val))
                                 "[WPE-API] Persistent SQLite cookies & localStorage survived full voyager-wpe restart (title=~S ls=~S)"
                                 (web-tab-title tab) ls-val))

                        ;; Verify remembered TLS pin auto-trusts cert1 after restart (zero prompt!)
                        (let ((auto-tab (web-open base-tls1 :window app)))
                          (loop repeat 160
                                do (session-step session :timeout-ms 25)
                                until (string= "TLS-SELF-SIGNED-OK" (web-tab-title auto-tab)))
                          (check (and (string= "TLS-SELF-SIGNED-OK" (web-tab-title auto-tab))
                                      (null (web-tab-tls-error auto-tab)))
                                 "[WPE-API] Persisted SHA-256 TLS pin auto-trusted self-signed host after daemon restart")
                          (web-close-tab auto-tab))

                        ;; Verify MITM/rotated cert (cert2 on same host 127.0.0.1!) is STILL rejected!
                        (let ((mitm-tab (web-open base-tls2 :window app)))
                          (loop repeat 120
                                do (session-step session :timeout-ms 25)
                                until (web-tab-tls-error mitm-tab))
                          (check (not (null (web-tab-tls-error mitm-tab)))
                                 "[WPE-API] Different certificate on pinned host 127.0.0.1 is STILL blocked (SHA-256 pin enforces exact cert)")
                          (web-close-tab mitm-tab))

                        ;; ====================================================
                        ;; [UX-SPEC] Daily-Driver Flows & Reform SHM Perf/Idle
                        ;; ====================================================
                        (format t "~&--- [UX-SPEC] Qutebrowser-Style Flows & Reform SHM Audit ---~%")

                        ;; 16. Scroll position save & automatic restore across hibernation!
                        (web-select-tab tab :window app)
                        (web-navigate tab (format nil "~A/tall" base-http))
                        (loop repeat 120 do (session-step session :timeout-ms 20) until (string= "TALL-PAGE" (web-tab-title tab)))
                        (pump session 8 10)
                        (eval-js-sync session tab "window.scrollTo(0, 620); String(window.scrollY)")
                        (let ((synced nil))
                          (web-sync-scroll tab (lambda (y) (declare (ignore y)) (setf synced t)))
                          (loop repeat 60 do (session-step session :timeout-ms 15) until synced))
                        (check (>= (web-tab-scroll-y tab) 500)
                               "[UX-SPEC] web-sync-scroll captured scroll offset (~D px)" (web-tab-scroll-y tab))
                        (web-hibernate-tab tab)
                        (pump session 8 10)
                        (web-wake-tab tab :window app)
                        (loop repeat 160 do (session-step session :timeout-ms 25)
                              until (and (eq :live (web-tab-lifecycle tab))
                                         (string= "TALL-PAGE" (web-tab-title tab))))
                        (pump session 15 15)
                        (multiple-value-bind (ok restored-s)
                            (eval-js-sync session tab "String(Math.round(window.scrollY))")
                          (let ((ry (and ok (parse-integer restored-s :junk-allowed t))))
                            (check (and ry (>= ry 500))
                                   "[UX-SPEC] Waking hibernated tab automatically restored scroll position (scrollY=~A)" ry)))

                        ;; 17. Inline group rename via prompt bar (C-Spc g r)
                        (let ((grp (web-tab-group-ref tab)))
                          (generix.voyager::%execute-leader-action app :rename-group)
                          (check (eq :rename-group (generix.voyager::voyager-prompt-mode app))
                                 "[UX-SPEC] C-Spc g r opens inline group rename prompt bar")
                          (setf (ui-value (generix.voyager::voyager-prompt-input app)) "Research")
                          (generix.voyager::%voyager-submit-prompt app t)
                          (check (and (null (generix.voyager::voyager-prompt-mode app))
                                      (string= "Research" (web-tab-group-name grp)))
                                 "[UX-SPEC] Submitting inline rename updated group to ~S" (web-tab-group-name grp)))

                        ;; 18. Reform SHM mode (--shm --reform) live render + dirty-row dedupe + strict 0 B idle!
                        (voyager-stop-engine)
                        (let ((*voyager-profile-mode* :reform)
                              (*voyager-force-shm-p* t))
                          (setf (web-tab-lifecycle tab) :hibernated
                                (web-tab-surface-id tab) 0)
                          (web-navigate tab (format nil "~A/reform-feed" base-http))
                          (loop repeat 200
                                do (session-step session :timeout-ms 25)
                                until (and (string= "REFORM-FEED" (web-tab-title tab))
                                           (/= (web-tab-surface-id tab) +hal-handle-null+)))
                          (pump session 20 15)
                          (check (and (string= "REFORM-FEED" (web-tab-title tab))
                                      (/= (web-tab-surface-id tab) +hal-handle-null+))
                                 "[UX-SPEC] Reform SHM mode (--shm --reform) rendered 200-post feed over WPEBufferSHM")
                          (notify:dismiss-notification :all)
                          (pump session 40 12)
                          (sb-ext:gc :full t)
                          (let ((b0 (sb-ext:get-bytes-consed)))
                            (dotimes (i 4096)
                              (session-step session :timeout-ms 0))
                            (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                              (check (zerop delta)
                                     "[UX-SPEC] Strict 0 B steady-state idle gate in Reform SHM mode across 4,096 steps (consed=~D B)"
                                     delta))))
                        ;; 19. --shm multi-frame WPEBufferDMABuf -> wpe_buffer_import_to_pixels recycle stress
                        ;; Regression for UAF double-free when calling g_bytes_unref on (transfer none) GBytes.
                        (voyager-stop-engine)
                        (let ((*voyager-profile-mode* :desktop)
                              (*voyager-force-shm-p* t))
                          (setf (web-tab-lifecycle tab) :hibernated
                                (web-tab-surface-id tab) 0)
                          (web-navigate tab (format nil "~A/anim-shm" base-http))
                          (loop repeat 200
                                do (session-step session :timeout-ms 25)
                                until (string= "ANIM-SHM-DONE" (web-tab-title tab)))
                          (pump session 10 15)
                          (check (and *voyager-engine*
                                      (web-engine-connected-p *voyager-engine*)
                                      (string= "ANIM-SHM-DONE" (web-tab-title tab))
                                      (/= (web-tab-surface-id tab) +hal-handle-null+))
                                 "[WPE-API] --shm multi-frame WPEBuffer import_to_pixels survived 15 animated commits without UAF (title=~S)"
                                 (web-tab-title tab)))))
                 (voyager-stop-engine)
                 (destroy-desktop-session session))))
        (ignore-errors (sb-ext:process-kill srv 15))
        (ignore-errors (sb-ext:process-wait srv))))))

(format t "~&=== Voyager Conformance Suite: ~D passed, ~D failed ===~%" *pass* *fail*)
(when (> *fail* 0) (sb-ext:exit :code 1))
