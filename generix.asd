(eval-when (:compile-toplevel :load-toplevel :execute)
  (let* ((here (or *load-truename* *compile-file-truename*))
         (root (when here (make-pathname :name nil :type nil :defaults here)))
         (env-dir (uiop:getenv "CL_SIDE2_DIR"))
         (candidates
           (remove nil
                   (list (when (and env-dir (plusp (length env-dir)))
                           (merge-pathnames "cl-side2.asd"
                                            (uiop:ensure-directory-pathname env-dir)))
                         (when root
                           (merge-pathnames "../cl-side2/cl-side2.asd" root))
                         (merge-pathnames "Repos/lilac/cl-side2/cl-side2.asd"
                                          (user-homedir-pathname))))))
    (dolist (asd candidates)
      (when (probe-file asd)
        (asdf:load-asd (truename asd))
        (return))))
  (let* ((here (or *load-truename* *compile-file-truename*))
         (root (when here (make-pathname :name nil :type nil :defaults here)))
         (env-dir (uiop:getenv "GLISP_DIR"))
         (candidates
           (remove nil
                   (list (when (and env-dir (plusp (length env-dir)))
                           (merge-pathnames "glisp.asd"
                                            (uiop:ensure-directory-pathname env-dir)))
                         (when root
                           (merge-pathnames "../glisp/glisp.asd" root))
                         (merge-pathnames "Repos/lilac/glisp/glisp.asd"
                                          (user-homedir-pathname))))))
    (dolist (asd candidates)
      (when (probe-file asd)
        (asdf:load-asd (truename asd))
        (return)))))

(asdf:defsystem "generix/base"
  :description "Generix core foundation: compositor, HAL, Motif/BeOS/Amiga themes, retained UI toolkit, editor/shell/terminal, Side2 client/UI, front panel, Workbench core, and desktop session"
  :version "0.1.0"
  :depends-on ("cl-side2" "glisp" "glisp/egl")
  :components
  ((:module "lisp-core"
    :pathname ""
    :components
    (;; Foundation: packages, JSON, async jobs, structural/syntax engines, brightness
     (:file "package"            :pathname "lisp/package")
     (:file "local-listener"     :pathname "lisp/local-listener"     :depends-on ("package"))
     (:file "json"               :pathname "lisp/json"               :depends-on ("package"))
     (:file "mcp-core"           :pathname "lisp/mcp-core"           :depends-on ("json" "local-listener"))
     (:file "async-jobs"         :pathname "lisp/async-jobs"         :depends-on ("package"))
     (:file "lisp-structural"    :pathname "lisp/lisp-structural")
     (:file "syntax-engine"      :pathname "lisp/syntax-engine")
     (:file "hostd-client"       :pathname "lisp/hostd-client"       :depends-on ("package"))
     (:file "brightness"         :pathname "lisp/brightness"         :depends-on ("async-jobs" "hostd-client"))
     ;; Protocols, audio/motion feedback, fault isolation, HAL ABI, framebuffer & Tier-1 engine
     (:file "protocol"           :pathname "lisp/protocol"           :depends-on ("package"))
     (:file "world"              :pathname "lisp/world"              :depends-on ("protocol"))
     (:file "sound"              :pathname "lisp/sound"              :depends-on ("protocol"))
     (:file "motion"             :pathname "lisp/motion"             :depends-on ("protocol"))
     (:file "isolation"          :pathname "lisp/isolation"          :depends-on ("package"))
     (:file "hal-abi"            :pathname "lisp/hal-abi"            :depends-on ("protocol"))
     (:file "backend-fb"         :pathname "lisp/backend-fb"         :depends-on ("hal-abi"))
     (:file "tier1"              :pathname "lisp/tier1"              :depends-on ("isolation" "hal-abi" "motion"))
     (:file "worker"             :pathname "lisp/worker"             :depends-on ("protocol"))
     ;; Rendering: canvas, icons, image codecs, themes, overlays & desktop menus
     (:file "canvas"             :pathname "lisp/canvas"             :depends-on ("package"))
     (:file "patch-geometry"     :pathname "lisp/patch-geometry"     :depends-on ("canvas"))
     (:file "icons"              :pathname "lisp/icons"              :depends-on ("canvas"))
     (:file "image-codec"        :pathname "lisp/image-codec"        :depends-on ("protocol" "icons" "async-jobs"))
     (:file "theme"              :pathname "lisp/theme"              :depends-on ("protocol" "canvas"))
     (:file "shader"             :pathname "lisp/shader"             :depends-on ("canvas" "theme"))
     (:file "shader-hal"         :pathname "lisp/shader-hal"         :depends-on ("hal-abi" "canvas" "shader"))
     (:file "gpu-ui"             :pathname "lisp/gpu-ui"             :depends-on ("canvas" "icons" "shader" "shader-hal"))
     (:file "overview"           :pathname "lisp/overview"           :depends-on ("sound" "motion" "tier1" "theme"))
     (:file "desktop-menu"       :pathname "lisp/desktop-menu"       :depends-on ("tier1" "theme"))
     (:file "object-shelf"       :pathname "lisp/object-shelf"       :depends-on ("tier1" "notifications"))
     (:file "presentation-menu"  :pathname "lisp/presentation-menu"  :depends-on ("desktop-menu" "object-shelf"))
     (:file "keymap-overlay"     :pathname "lisp/keymap-overlay"     :depends-on ("presentation-menu"))
     (:file "overlay"            :pathname "lisp/overlay"            :depends-on ("tier1" "worker" "canvas" "theme"))
     (:file "screenshot-overlay" :pathname "lisp/screenshot-overlay" :depends-on ("async-jobs" "sound" "tier1" "image-codec" "theme"))
     ;; Windows, retained UI toolkit, core apps, editor, shell, terminal, palette, settings
     (:file "windows"            :pathname "lisp/windows"            :depends-on ("tier1" "theme" "gpu-ui"))
     (:file "ui-core"            :pathname "lisp/ui-core"            :depends-on ("windows"))
     (:file "games"             :pathname "lisp/games"             :depends-on ("image-codec"))
     (:file "ui-widgets"         :pathname "lisp/ui-widgets"         :depends-on ("image-codec" "ui-core"))
     (:file "ui-rich-text"       :pathname "lisp/ui-rich-text"       :depends-on ("ui-widgets"))
     (:file "ui-secret"          :pathname "lisp/ui-secret"          :depends-on ("ui-widgets"))
     (:file "ui-primitives"      :pathname "lisp/ui-primitives"      :depends-on ("ui-widgets"))
     (:file "ui-diff"            :pathname "lisp/ui-diff"            :depends-on ("syntax-engine" "ui-primitives"))
     (:file "ui-transient"       :pathname "lisp/ui-transient"       :depends-on ("ui-primitives"))
     (:file "ui-shader-view"     :pathname "lisp/ui-shader-view"     :depends-on ("ui-core" "shader" "shader-hal"))
     (:file "apps"               :pathname "lisp/apps"               :depends-on ("worker" "ui-primitives" "object-shelf"))
     (:file "editor"             :pathname "lisp/editor"             :depends-on ("lisp-structural" "syntax-engine" "world" "worker" "desktop-menu" "windows"))
     (:file "editor-completion"  :pathname "lisp/editor-completion"  :depends-on ("editor" "ui-core"))
     (:file "editor-view"        :pathname "lisp/editor-view"        :depends-on ("ui-core" "editor" "editor-completion"))
     (:file "shell"              :pathname "lisp/shell"              :depends-on ("async-jobs" "ui-widgets"))
     (:file "terminal"           :pathname "lisp/terminal"           :depends-on ("async-jobs" "ui-core" "notifications"))
     (:file "palette"            :pathname "lisp/palette"            :depends-on ("async-jobs" "ui-rich-text" "editor"))
     (:file "settings"           :pathname "lisp/settings"           :depends-on ("ui-widgets"))
     (:file "display-emulation"  :pathname "lisp/display-emulation"  :depends-on ("shader-hal" "settings"))
     (:file "display-profiles"   :pathname "lisp/display-profiles"   :depends-on ("display-emulation" "tier1"))
     ;; Side2 shared client and Workbench projection, front panel, extensible bar widgets, notifications
     (:file "side2-client"       :pathname "apps/side2/side2-client" :depends-on ("windows"))
     (:file "side2-cl-backend"   :pathname "apps/side2/side2-cl-backend" :depends-on ("side2-client"))
     (:file "side2-streams"      :pathname "apps/side2/side2-streams" :depends-on ("side2-cl-backend"))
     (:file "side2-actions"      :pathname "apps/side2/side2-actions" :depends-on ("side2-streams"))
     (:file "front-panel"        :pathname "lisp/front-panel"        :depends-on ("hostd-client" "json" "async-jobs" "overlay" "apps" "editor" "settings" "side2-actions"))
     (:file "temperature"        :pathname "lisp/temperature"        :depends-on ("front-panel"))
     (:file "bar-widgets"        :pathname "lisp/bar-widgets"        :depends-on ("front-panel"))
     (:file "notifications"      :pathname "lisp/notifications"      :depends-on ("theme"))
     ;; Workbench core (evaluator, tour/inspector, handbook, studio shell) & Side2 Mission Control UI
     (:file "workbench-eval"     :pathname "apps/workbench/workbench-eval"     :depends-on ("worker" "world"))
     (:file "workbench-tour"     :pathname "apps/workbench/workbench-tour"     :depends-on ("apps" "editor" "settings" "workbench-eval"))
     (:file "workbench-handbook" :pathname "apps/workbench/workbench-handbook" :depends-on ("ui-widgets"))
     (:file "workbench"          :pathname "apps/workbench/workbench"          :depends-on ("sound" "motion" "shell" "workbench-tour" "workbench-handbook"))
     (:file "world-session"      :pathname "lisp/world-session"    :depends-on ("workbench" "notifications" "async-jobs" "hostd-client"))
     (:file "side2-ui"           :pathname "apps/side2/side2-ui"               :depends-on ("json" "ui-widgets" "side2-actions" "notifications" "workbench-eval"))
     (:file "side2-stream-ui"    :pathname "apps/side2/side2-stream-ui"        :depends-on ("side2-ui"))
     (:file "side2-ui-ext"       :pathname "apps/side2/side2-ui-ext"           :depends-on ("side2-stream-ui"))
     (:file "side2-chat-ui"      :pathname "apps/side2/side2-chat-ui"          :depends-on ("side2-ui-ext"))
     (:file "side2-dialogs"      :pathname "apps/side2/side2-dialogs"          :depends-on ("side2-chat-ui"))
     (:file "side2-detach"       :pathname "apps/side2/side2-detach"           :depends-on ("side2-dialogs"))
     (:file "side2-cleanup"      :pathname "apps/side2/side2-cleanup"          :depends-on ("side2-detach"))
     (:file "side2-activity"     :pathname "apps/side2/side2-activity"         :depends-on ("side2-cleanup"))
     (:file "side2-workbench"    :pathname "apps/side2/side2-workbench"        :depends-on ("workbench" "side2-activity"))
     ;; Plugins, Tier 2 Live Packages, Litho overlays & desktop session
     (:file "litho-overlays"     :pathname "lisp/litho-overlays"     :depends-on ("tier1" "theme" "windows" "front-panel"))
     (:file "plugins"            :pathname "lisp/plugins"            :depends-on ("workbench"))
     (:file "packages"           :pathname "lisp/packages"           :depends-on ("worker" "plugins"))
     (:file "session"            :pathname "lisp/session"            :depends-on ("display-profiles" "brightness" "overview" "screenshot-overlay" "palette" "front-panel" "side2-ui" "side2-ui-ext" "side2-chat-ui" "side2-dialogs" "side2-detach" "side2-cleanup" "side2-activity" "side2-workbench" "world-session" "litho-overlays" "plugins" "packages"))
     (:file "session-chrome"     :pathname "lisp/session-chrome"     :depends-on ("bar-widgets" "temperature" "session" "shader-hal" "shader"))
     (:file "session-input"      :pathname "lisp/session-input"      :depends-on ("session-chrome"))
     (:file "session-workspace"  :pathname "lisp/session-workspace"  :depends-on ("bar-widgets" "session" "session-chrome"))
     (:file "display-lab"        :pathname "lisp/display-lab"        :depends-on ("display-emulation" "session-workspace"))
     (:file "stream-export"      :pathname "lisp/stream-export"      :depends-on ("session-workspace"))
     (:file "side2-markdown"     :pathname "apps/side2/side2-markdown" :depends-on ("session-workspace" "editor-view" "async-jobs"))
     (:file "user-facade"        :pathname "lisp/user-facade"        :depends-on ("session-workspace"))
     (:file "key-actions"        :pathname "lisp/key-actions"       :depends-on ("session-input" "user-facade"))
     (:file "workspace-blueprints" :pathname "lisp/workspace-blueprints" :depends-on ("user-facade"))))))

(asdf:defsystem "generix/workbench"
  :description "Super-Workbench feature modules (Notes, Terminal, Logs, Pins, Quick-Jump, Settings, MCP)"
  :version "0.1.1"
  :depends-on ("generix/base")
  :components
  ((:module "workbench"
    :pathname "apps/workbench"
    :components
    ((:file "workbench-notes")
     (:file "workbench-terminal")
     (:file "workbench-logs")
     (:file "workbench-shaders"  :depends-on ())
     (:file "workbench-pins"     :depends-on ("workbench-notes" "workbench-terminal"))
     (:file "workbench-jump"     :depends-on ("workbench-logs" "workbench-pins"))
     (:file "workbench-meta-run" :depends-on ("workbench-jump"))
     (:file "workbench-settings" :depends-on ("workbench-notes" "workbench-terminal" "workbench-logs"))
     (:file "workbench-marginalia" :depends-on ("workbench-settings" "workbench-jump"))
     (:file "workbench-mcp"      :depends-on ("workbench-pins" "workbench-settings"))))))

(asdf:defsystem "generix/workbench-ide"
  :description "Super-Workbench Lisp/LSP IDE layer (lisp-intel, lsp-client, workbench-ide)"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "workbench-ide"
    :pathname ""
    :components
    ((:file "lisp-intel"    :pathname "lisp/lisp-intel")
     (:file "lsp-client"    :pathname "lisp/lsp-client")
     (:file "workbench-ide" :pathname "apps/workbench/workbench-ide"
                            :depends-on ("lisp-intel" "lsp-client"))))))

(asdf:defsystem "generix/core"
  :description "Generix core compositor, HAL, Motif/BeOS/Amiga themes, retained UI toolkit, and core shell/workbench/side2 session"
  :version "0.1.0"
  :depends-on ("generix/base"
               "generix/workbench"
               "generix/workbench-ide"))

(asdf:defsystem "generix/file-browser"
  :description "File Browser v2: Places/bookmarks, breadcrumbs, Dired marks, Lisp predicates, file ops, and inline image/text previews"
  :version "0.2.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/file-browser"
    :serial t
    :components ((:file "fs-ops")
                 (:file "file-browser")))))

(asdf:defsystem "generix/process-inspector"
  :description "Activity Monitor v2: pure-Lisp /proc process drill-down, hardware telemetry, /sys device tree, lilac-init services, and SBCL VM monitor"
  :version "0.2.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/process-inspector"
    :serial t
    :components ((:file "telemetry")
                 (:file "device-tree")
                 (:file "process-inspector")))))

(asdf:defsystem "generix/ai-quota"
  :description "Passive AI model quota bar instrument and detail view (kde-ai-quota port)"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/ai-quota"
    :serial t
    :components ((:file "ai-quota")))))

(asdf:defsystem "generix/switchyard"
  :description "Native Switchyard fleet, lease, compute pool, and artifact desk"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/switchyard"
    :serial t
    :components ((:file "switchyard-app")))))

(asdf:defsystem "generix/nyxt-bridge"
  :description "Asynchronous Common Lisp bridge, Evil/Motif Nyxt 5 preset, and Browser Desk for Nyxt"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/nyxt-bridge"
    :serial t
    :components ((:file "nyxt-bridge")
                 (:file "nyxt-preset")))))

(asdf:defsystem "generix/firefox-bridge"
  :description "Zero-eval bidirectional Firefox Native Messaging bridge, Meta-Run tab surfacing, live theme sync, and Browser Desk"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/firefox-bridge"
    :serial t
    :components ((:file "firefox-bridge")
                 (:file "firefox-modeline")))))

(asdf:defsystem "generix/voyager"
  :description "Voyager: native Lisp-driven WPE WebKit 2.54+ browser with vertical persistent tab groups, Reform resource diet, Spacemacs leader, and :gpu-ui link hints"
  :version "0.1.0"
  :depends-on ("generix/base" "sb-bsd-sockets" "sb-posix")
  :components
  ((:module "apps/voyager"
    :serial t
    :components ((:file "package")
                 (:file "policy")
                 (:file "session-store")
                 (:file "protocol")
                 (:file "hints-leader")
                 (:file "integrations")
                 (:file "voyager-ui")))))

(asdf:defsystem "generix/displays"
  :description "EDID-fingerprinted display profiles, KEEP/REVERT timer, and Display Arranger"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/displays"
    :serial t
    :components ((:file "displays")))))

(asdf:defsystem "generix/agentic"
  :description "Desktop-wide agentic integration primitives, context packets, and unified Agent Desk"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/agentic"
    :serial t
    :components ((:file "agentic")))))

(asdf:defsystem "generix/merge-train"
  :description "Standalone headless Merge Master worktree queue CLI and optional stdio MCP"
  :version "0.1.0"
  :depends-on ("uiop" "sb-posix")
  :serial t
  :components ((:file "apps/merge-train/package")
               (:file "lisp/json")
               (:file "apps/merge-train/merge-train")))

(asdf:defsystem "generix/agent-bus"
  :description "System MCP endpoint, local agent discovery and Merge Master worktree trains"
  :version "0.1.0"
  :depends-on ("generix/core" "generix/agentic")
  :components
  ((:module "apps/agent-bus"
    :serial t
    :components ((:file "bus")
                 (:file "merge-master")
                 (:file "bus-ui")))))

(asdf:defsystem "generix/hardware-rack"
  :description "Hardware Rack for audio, displays, power, networking and Bluetooth"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/displays" "generix/agentic")
  :components
  ((:module "apps/hardware-rack"
    :serial t
    :components ((:file "protocol")
                 (:file "backends")
                 (:file "hardware-rack")))))

(asdf:defsystem "generix/gbc-studio"
  :description "CHROMA Studio for Game Boy Color emulation, debugging, VRAM/OAM inspection and MCP control with libsameboy"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic")
  :components
  ((:module "apps/gbc-studio"
    :serial t
    :components ((:file "package")
                 (:file "protocol")
                 (:file "symbols")
                 (:file "disasm")
                 (:file "sameboy-backend")
                 (:file "link-cable")
                 (:file "gamepad-rewind")
                 (:file "studio-ui")
                 (:file "agentic")
                 (:file "mcp-server")
                 (:file "cdl-lifter")
                 (:file "power-debug")
                 (:file "mcp-stdio")))))

(asdf:defsystem "generix/image-studio"
  :description "Native Image Viewer & Pixel Loupe and Compositor Screenshot & Capture Studio"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/file-browser" "generix/agentic")
  :components
  ((:module "apps/image-studio"
    :serial t
    :components ((:file "presentations")
                 (:file "image-viewer")
                 (:file "screenshot-studio")))))

(asdf:defsystem "generix/lispcalc"
  :description "LispCalc exact arithmetic, RPN stack, programmer registers and presentation tape"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/workbench" "generix/agentic")
  :components
  ((:module "apps/lispcalc"
    :serial t
    :components ((:file "engine")
                 (:file "lispcalc")))))

(asdf:defsystem "generix/lispamp"
  :description "LispAmp bitmap player with YouTube Music, MPRIS, stereo meters and GLisp visuals"
  :version "0.4.0"
  :depends-on ("generix/core" "generix/agentic" "generix/nyxt-bridge" "generix/image-studio")
  :components
  ((:module "apps/lispamp"
    :serial t
    :components ((:file "protocol")
                 (:static-file "sleeves.png")
                 (:file "artwork")
                 (:file "fft")
                 (:file "backends")
                 (:file "meters")
                 (:file "buttons")
                 (:file "lispamp")
                 (:file "faceplate")
                 (:file "scenes")
                 (:file "visualizer")
                 (:file "remix")
                 (:file "workspace")))))

(asdf:defsystem "generix/conductor"
  :description "Conductor visual desktop patches and live studio controls"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components ((:module "apps/conductor" :serial t
                :components ((:file "graph") (:file "lisp-eval") (:file "modules") (:file "documents")
                             (:file "runtime") (:file "instruments") (:file "builds") (:file "events")
                             (:file "history") (:file "resident") (:file "board") (:file "conductor")))))

(asdf:defsystem "generix/afterimage"
  :description "Afterimage audio patches and live GLisp visuals"
  :version "0.7.1"
  :depends-on ("generix/lispamp")
  :components ((:module "apps/afterimage" :serial t
                :components ((:file "signals") (:file "audio") (:file "patch") (:file "score") (:file "pictures") (:file "palette")
                             (:file "instruments") (:file "afterimage") (:file "cables")
                             (:file "library") (:file "subpatch")
                             (:file "perform") (:file "projector") (:file "record")
                             (:file "deck") (:file "events") (:file "media")
                             (:file "desktop") (:file "connections")))))

(asdf:defsystem "generix/chroma"
  :description "CHROMA: Color Hardware-Oriented Macro-Assembler, GOAL Layer 2 structs/entities, MBC5 linker, asset compiler, and live SameBoy semantic debug/MCP bridge"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/gbc-studio")
  :components
  ((:module "apps/chroma"
    :serial t
    :components ((:file "package")
                 (:file "ir")
                 (:file "sm83-asm")
                 (:file "macros")
                 (:file "linker")
                 (:file "rgbds-export")
                 (:file "assets")
                 (:file "runtime")
                 (:file "audio")
                 (:file "types-exprs")
                 (:file "entities")
                 (:file "demo-rom")
                 (:file "goal-game")
                 (:file "scene-dsl")
                 (:file "studio-bridge")
                 (:file "uge-audition")
                 (:file "visual-editors")
                 (:file "maker-editors")
                 (:file "sfx-uge-deck")
                 (:file "cart-workflow")
                 (:file "data-inspector")
                 (:file "code-editor")
                 (:file "hack-lifter")
                 (:file "rom-patcher")
                 (:file "lockstep-view")
                 (:file "vram-provenance")
                 (:file "live-roundtrip")
                 (:file "studio-flows")
                 (:file "session-store")
                 (:file "cart-scaffolds")
                 (:file "cart-outline")
                 (:file "freespace-detour")
                 (:file "state-diff")
                 (:file "scenarios")
                 (:file "semantic-debug")))))

(asdf:defsystem "generix/handbook"
  :description "Native Handbook reader and Workbench documentation panel"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/handbook"
    :serial t
    :components ((:file "edition")
                 (:file "article")
                 (:file "handbook")))))

(asdf:defsystem "generix/atlas"
  :description "Local passage index for Meta-Run"
  :version "0.1.0"
  :depends-on ("generix/handbook" "generix/workbench" "generix/file-browser")
  :serial t
  :components ((:file "lisp/atlas-index")
               (:file "lisp/atlas")
               (:file "lisp/atlas-live")
               (:file "lisp/atlas-actions")))

(asdf:defsystem "generix/screensaver"
  :description "Classic Lisp animations and native screensaver settings"
  :version "0.2.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/screensaver"
    :serial t
    :components ((:file "scenes")
                 (:file "screensaver")))))

(asdf:defsystem "generix/garden"
  :description "The Garden, a living Japanese maple painted with GLisp"
  :version "0.2.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:module "apps/garden"
                :serial t
                :components ((:file "package") (:file "maple") (:file "canopy") (:file "drawing")
                             (:static-file "pot.png") (:static-file "atlas.png") (:static-file "veranda.png")
                             (:file "wind") (:file "light") (:file "print")
                             (:static-file "wildlife.png") (:file "wildlife")
                             (:file "save") (:file "rustle") (:file "view") (:file "garden")))))

(asdf:defsystem "generix/mahjong"
  :description "Mahjong Solitaire with the Lisp in Bloom tile set"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:module "apps/mahjong"
                :serial t
                :components ((:file "package") (:file "bloom") (:file "turtle") (:file "save")
                             (:static-file "bloom.png") (:static-file "silk.png")
                             (:file "table") (:file "mahjong")))))

(asdf:defsystem "generix/solitaire"
  :description "Klondike with the LILAC deck"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components ((:module "apps/solitaire"
                :serial t
                :components ((:file "klondike") (:file "history")
                             (:static-file "lilac.png") (:file "deck")
                             (:file "table") (:file "solitaire")))))

(asdf:defsystem "generix/calendar"
  :description "Calendar, Clock & Agenda with reusable ui-calendar-grid, local RFC 5545 .ics storage, world clocks, and SilverBullet Daily Notes"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic")
  :components
  ((:module "apps/calendar"
    :serial t
    :components ((:file "ics")
                 (:file "mirrors")
                 (:file "calendar")))))

(asdf:defsystem "generix/relay"
  :description "Personal phone companion with an isolated KDE Connect v8 worker"
  :depends-on ("generix/base" "generix/agentic" "generix/file-browser"
               "generix/image-studio" "generix/firefox-bridge" "generix/nyxt-bridge" "generix/lispamp")
  :serial t
  :components ((:module "apps/relay" :serial t
                :components ((:file "policy") (:file "backend") (:file "model")
                             (:file "relay") (:static-file "worker.lisp") (:static-file "alpine.png")))))

(asdf:defsystem "generix/weather"
  :description "Native Weather app & Top Strip/Front Panel instrument with keyless Open-Meteo + NWS backends, popover card, hourly sparkline, alerts, and explicit SilverBullet Daily Note clipping"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic")
  :components
  ((:module "apps/weather"
    :serial t
    :components ((:file "protocol")
                 (:file "backends")
                 (:file "state")
                 (:file "widget")
                 (:file "weather")))))

(asdf:defsystem "generix/signal"
  :description "Generix Signal, Reticulum station diagnostics, route discovery and rnsh launcher"
  :version "0.2.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/signal"
    :serial t
    :components ((:file "model")
                 (:static-file "snapshot.py")
                 (:file "telemetry")
                 (:file "signal")))))

(asdf:defsystem "generix/smallweb"
  :description "Folio feed, small-web, Hacker News, Lobsters, Lemmy and Mastodon reader"
  :version "0.8.0"
  :depends-on ("generix/base" "generix/agentic" "sb-bsd-sockets")
  :components
  ((:module "apps/smallweb"
    :serial t
    :components ((:file "protocol")
                 (:file "addresses")
                 (:file "feeds")
                 (:file "gopher-art")
                 (:file "pages")
                 (:file "transport")
                 (:file "library")
                 (:file "gopher-view")
                 (:file "controls")
                 (:file "reader")
                 (:file "folio")
                 (:file "previews")
                 (:file "accounts")
                 (:module "hn" :serial t
                   :components ((:file "protocol")
                                (:file "backends")
                                (:file "store")
                                (:file "lobsters")
                                (:file "lemmy")
                                (:file "mastodon")
                                (:file "provider")
                                (:file "matches")
                                (:file "widgets")
                                (:file "communities")
                                (:file "timelines")
                                (:file "reader")))
                 (:file "package")))))

(asdf:defsystem "generix/irc"
  :description "Native IRC messaging with verified TLS, channel and direct-message buffers, and offline demo"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/irc"
    :serial t
    :components ((:file "protocol")
                 (:file "client")
                 (:file "state")
                 (:file "irc")))))

(asdf:defsystem "generix/llm-chat"
  :description "Native Common Lisp LLM Studio with multi-backend SSE/NDJSON streaming (Avalon/llama.cpp, Ollama, Open WebUI, Mock), live telemetry, vision splicing, sandbox eval, and branchable chats"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic")
  :components
  ((:module "apps/llm-chat"
    :serial t
    :components ((:file "protocol")
                 (:file "backends")
                 (:file "state")
                 (:file "llm-chat")))))

(asdf:defsystem "generix/diffusion-studio"
  :description "Native Diffusion Studio darkroom, persistent queue & gallery for BC-250 Playground (:8190), sd-server/A1111 (:8189), and ComfyUI saved workflows (:8188)"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic" "generix/image-studio" "generix/file-browser")
  :components
  ((:module "apps/diffusion-studio"
    :serial t
    :components ((:file "protocol")
                 (:file "state")
                 (:file "backends")
                 (:file "diffusion-studio")))))

(asdf:defsystem "generix/model-lab"
  :description "Unified Generix Model Lab workbench combining Text Lab (Token X-Ray, A/B), Image Lab (Prompt Chips, X/Y Sweep, Wipe), Multimodal Director, Voice Lab, and Fleet model-ctl"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic" "generix/image-studio")
  :components
  ((:module "apps/model-lab"
    :serial t
    :components ((:file "package")
                 (:file "params")
                 (:file "fleet")
                 (:file "views")
                 (:file "model-lab")))))

(asdf:defsystem "generix/service-protocol"
  :description "Shared service and generation providers for Service Manager and Epoch"
  :depends-on ("generix/base" "generix/agentic")
  :serial t
  :components ((:file "apps/service-manager/protocol")
               (:file "apps/service-manager/backends")))

(asdf:defsystem "generix/epoch"
  :description "Generix Epoch • desktop generations, Herbarium, OS snapshots and recovery"
  :depends-on ("generix/service-protocol")
  :components
  ((:module "apps/epoch"
    :serial t
    :components ((:file "model")
                 (:file "herbarium")
                 (:file "operations")
                 (:file "graphics")
                 (:file "widgets")
                 (:file "views")
                 (:file "epoch")))))

(asdf:defsystem "generix/microbench-core"
  :description "Headless Common Lisp microcontroller lab bench core (serial FFI, USB board discovery, local board locking, toolchain CLOS protocol)"
  :version "0.1.0"
  :depends-on ("uiop" "sb-posix")
  :components
  ((:module "apps/microbench"
    :serial t
    :components ((:file "package")
                 (:file "protocol")
                 (:file "serial")
                 (:file "locks")))))

(asdf:defsystem "generix/microbench-backends"
  :description "Headless MicroBench PlatformIO, ESP-IDF and live uLisp backends"
  :version "0.1.0"
  :depends-on ("generix/microbench-core")
  :components
  ((:module "apps/microbench"
    :serial t
    :components ((:file "backend-pio")
                 (:file "backend-espidf")
                 (:file "ulisp")))))

(asdf:defsystem "generix/microbench"
  :description "MicroBench serial monitor, firmware and filesystem tools, and uLisp REPL"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/microbench-core" "generix/microbench-backends")
  :components ((:file "apps/microbench/ui")))

(asdf:defsystem "generix/microbench-tui"
  :description "Standalone TrueColor terminal for MicroBench"
  :version "0.1.0"
  :depends-on ("generix/microbench-core")
  :components ((:file "apps/microbench/tui")))

(asdf:defsystem "generix/microbench-mcp"
  :description "Standalone MicroBench JSON-RPC 2.0 MCP server over stdio"
  :version "0.1.0"
  :depends-on ("generix/microbench-core")
  :serial t
  :components ((:file "apps/microbench/mcp-server")
               (:file "lisp/json")
               (:file "apps/microbench/mcp-stdio")))

(asdf:defsystem "generix/service-manager"
  :description "Service Manager for lilac-init and systemd with faults, logs and power controls"
  :version "0.1.0"
  :depends-on ("generix/epoch")
  :components ((:file "apps/service-manager/service-manager")))

(asdf:defsystem "generix/passwords"
  :description "Read-only Passwords vault browser wrapping the official Bitwarden CLI behind VAULT-PROTOCOL"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic")
  :components
  ((:module "apps/passwords"
    :serial t
    :components ((:file "protocol")
                 (:file "backends")
                 (:file "passwords")))))

(asdf:defsystem "generix/git-core"
  :description "Bounded async Git CLI plumbing, unified diff parser, intraline word-diff, Lisp outline resolver, partial-patch synthesizer, and typed Git presentations"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic")
  :components
  ((:module "apps/git-workbench"
    :serial t
    :components ((:file "package")
                 (:file "git-model")
                 (:file "git-diff-parser")
                 (:file "git-plumbing")))))

(asdf:defsystem "generix/code-insight"
  :description "Code Insight: spatial isometric architecture map, coupling/drift analyzer, live SBCL introspection, code-search provider, and pluggable Agent Summarize for Super-Workbench"
  :version "0.1.2"
  :depends-on ("generix/core")
  :components
  ((:module "apps/code-insight"
    :serial t
    :components ((:file "package")
                 (:file "ir")
                 (:file "providers")
                 (:file "summarizer")
                 (:file "canvas-widget")
                 (:file "workbench-mode")))))

(asdf:defsystem "generix/git-workbench"
  :description "Interactive LazyGit x Magit Git & Diff Workbench (Super-Workbench :git mode and standalone window)"
  :version "0.1.0"
  :depends-on ("generix/core" "generix/git-core" "generix/agentic")
  :components
  ((:module "apps/git-workbench"
    :serial t
    :components ((:file "git-actions")
                 (:file "git-view")
                 (:file "git-workbench")))))

(asdf:defsystem "generix/sheet"
  :description "Lisp Sheet: Structured Data Explorer & Tabular Inspector for Generix Super-Workbench"
  :version "0.1.0"
  :depends-on ("generix/core"
               "generix/agentic"
               "generix/file-browser"
               "generix/process-inspector"
               "generix/switchyard")
  :components
  ((:module "apps/sheet"
    :serial t
    :components ((:file "package")
                 (:file "protocol")
                 (:file "parsers")
                 (:file "sources")
                 (:file "query")
                 (:file "export")
                 (:file "sheet")))))

(asdf:defsystem "generix/akiba"
  :description "Akiba: native Amazon Japan browser with Avalon EN<->JP translation, USD conversion, Vision OCR, and Japan Rabbit basket estimator"
  :version "0.1.0"
  :depends-on ("generix/base")
  :components
  ((:module "apps/akiba"
    :serial t
    :components ((:file "protocol")
                 (:file "backends")
                 (:file "state")
                 (:file "akiba")))))

(asdf:defsystem "generix/generix-tube"
  :description "Generix Tube: LAN YouTube companion frontend, mpv IPC/GXBR player, and 1-key LispAmp audio handoff"
  :version "0.5.0"
  :depends-on ("generix/base" "generix/lispamp")
  :components
  ((:module "apps/generix-tube"
    :serial t
    :components ((:file "package")
                 (:file "protocol")
                 (:file "client")
                 (:file "mpv-backend")
                 (:file "gxbr-mpv-backend")
                 (:file "tube-ui")))))

(asdf:defsystem "generix"
  :description "Symbolics-inspired dynamic Common Lisp desktop environment"
  :version "0.1.0"
  :depends-on ("generix/core"
               "generix/file-browser"
               "generix/process-inspector"
               "generix/ai-quota"
               "generix/switchyard"
               "generix/nyxt-bridge"
               "generix/firefox-bridge"
               "generix/displays"
               "generix/agentic"
               "generix/agent-bus"
               "generix/git-core"
               "generix/git-workbench"
               "generix/code-insight"
               "generix/hardware-rack"
               "generix/microbench"
               "generix/gbc-studio"
               "generix/image-studio"
               "generix/lispcalc"
               "generix/lispamp"
               "generix/afterimage"
               "generix/conductor"
               "generix/chroma"
               "generix/solitaire"
               "generix/mahjong"
               "generix/garden"
               "generix/calendar"
               "generix/screensaver"
               "generix/weather"
               "generix/relay"
               "generix/handbook"
               "generix/atlas"
               "generix/signal"
               "generix/smallweb"
               "generix/irc"
               "generix/llm-chat"
               "generix/diffusion-studio"
               "generix/model-lab"
               "generix/epoch"
               "generix/service-manager"
               "generix/passwords"
               "generix/sheet"
               "generix/akiba"
               "generix/voyager"
               "generix/generix-tube"))
