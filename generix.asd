(asdf:defsystem "generix/core"
  :description "Generix core compositor, HAL, Motif/BeOS/Amiga themes, retained UI toolkit, and core shell/workbench/side2 session"
  :version "0.1.0"
  :serial t
  :components
  ((:module "lisp-core"
    :pathname "lisp"
    :serial t
    :components
    ((:file "package")
     (:file "json")
     (:file "async-jobs")
     (:file "lisp-intel")
     (:file "lisp-structural")
     (:file "syntax-engine")
     (:file "lsp-client")
     (:file "brightness")
     (:file "protocol")
     (:file "sound")
     (:file "motion")
     (:file "isolation")
     (:file "hal-abi")
     (:file "backend-fb")
     (:file "tier1")
     (:file "worker")
     (:file "canvas")
     (:file "icons")
     (:file "image-codec")
     (:file "theme")
     (:file "overview")
     (:file "desktop-menu")
     (:file "overlay")
     (:file "screenshot-overlay")
     (:file "windows")
     (:file "ui-core")
     (:file "ui-widgets")
     (:file "apps")
     (:file "editor")
     (:file "editor-view")
     (:file "shell")
     (:file "terminal")
     (:file "palette")
     (:file "settings")))
   (:module "side2-client"
    :pathname "apps/side2"
    :serial t
    :components
    ((:file "side2-client")))
   (:module "lisp-bars"
    :pathname "lisp"
    :serial t
    :components
    ((:file "front-panel")
     (:file "bar-widgets")
     (:file "notifications")))
   (:module "workbench"
    :pathname "apps/workbench"
    :serial t
    :components
    ((:file "workbench-eval")
     (:file "workbench-tour")
     (:file "workbench-handbook")
     (:file "workbench")
     (:file "workbench-notes")
     (:file "workbench-terminal")
     (:file "workbench-logs")
     (:file "workbench-pins")
     (:file "workbench-jump")
     (:file "workbench-ide")
     (:file "workbench-settings")
     (:file "workbench-mcp")))
   (:module "side2-ui"
    :pathname "apps/side2"
    :serial t
    :components
    ((:file "side2-ui")))
   (:module "lisp-session"
    :pathname "lisp"
    :serial t
    :components
    ((:file "plugins")
     (:file "session")
     (:file "session-chrome")
     (:file "session-input")
     (:file "session-workspace")))))

(asdf:defsystem "generix/file-browser"
  :description "File Browser v2: Places/bookmarks, breadcrumbs, Dired marks, Lisp predicates, file ops, and inline image/text previews"
  :version "0.2.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/file-browser"
    :serial t
    :components ((:file "fs-ops")
                 (:file "file-browser")))))

(asdf:defsystem "generix/process-inspector"
  :description "Activity Monitor v2: pure-Lisp /proc process drill-down, hardware telemetry, /sys device tree, lilac-init services, and SBCL VM monitor"
  :version "0.2.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/process-inspector"
    :serial t
    :components ((:file "telemetry")
                 (:file "device-tree")
                 (:file "process-inspector")))))

(asdf:defsystem "generix/ai-quota"
  :description "Passive AI model quota bar instrument and detail view (kde-ai-quota port)"
  :version "0.1.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/ai-quota"
    :serial t
    :components ((:file "ai-quota")))))

(asdf:defsystem "generix/switchyard"
  :description "Native Switchyard fleet, lease, compute pool, and artifact desk"
  :version "0.1.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/switchyard"
    :serial t
    :components ((:file "switchyard-app")))))

(asdf:defsystem "generix/nyxt-bridge"
  :description "Asynchronous Common Lisp bridge, Evil/Motif Nyxt 5 preset, and Browser Desk for Nyxt"
  :version "0.1.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/nyxt-bridge"
    :serial t
    :components ((:file "nyxt-bridge")
                 (:file "nyxt-preset")))))

(asdf:defsystem "generix/displays"
  :description "EDID-fingerprinted display profiles, KEEP/REVERT timer, and Display Arranger"
  :version "0.1.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/displays"
    :serial t
    :components ((:file "displays")))))

(asdf:defsystem "generix/agentic"
  :description "Desktop-wide agentic integration primitives, context packets, and unified Agent Desk"
  :version "0.1.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/agentic"
    :serial t
    :components ((:file "agentic")))))

(asdf:defsystem "generix/hardware-rack"
  :description "Hardware Rack for audio, displays, power, networking and Bluetooth"
  :version "0.1.0"
  :depends-on ("generix/core" "generix/displays" "generix/agentic")
  :components
  ((:module "apps/hardware-rack"
    :serial t
    :components ((:file "protocol")
                 (:file "backends")
                 (:file "hardware-rack")))))

(asdf:defsystem "generix/gbc-studio"
  :description "Native Game Boy Color emulator, debugger, VRAM/OAM inspector, and agent MCP studio over libsameboy"
  :version "0.1.0"
  :depends-on ("generix/core" "generix/agentic")
  :components
  ((:module "apps/gbc-studio"
    :serial t
    :components ((:file "package")
                 (:file "protocol")
                 (:file "symbols")
                 (:file "disasm")
                 (:file "sameboy-backend")
                 (:file "gamepad-rewind")
                 (:file "studio-ui")
                 (:file "agentic")
                 (:file "mcp-server")
                 (:file "cdl-lifter")
                 (:file "mcp-stdio")))))

(asdf:defsystem "generix/image-studio"
  :description "Native Image Viewer & Pixel Loupe and Compositor Screenshot & Capture Studio"
  :version "0.1.0"
  :depends-on ("generix/core" "generix/file-browser" "generix/agentic")
  :components
  ((:module "apps/image-studio"
    :serial t
    :components ((:file "presentations")
                 (:file "image-viewer")
                 (:file "screenshot-studio")))))

(asdf:defsystem "generix/lispcalc"
  :description "LispCalc exact arithmetic, RPN stack, programmer registers and presentation tape"
  :version "0.1.0"
  :depends-on ("generix/core" "generix/agentic")
  :components
  ((:module "apps/lispcalc"
    :serial t
    :components ((:file "engine")
                 (:file "lispcalc")))))

(asdf:defsystem "generix/lispamp"
  :description "LispAmp audio deck, Nyxt YouTube Music and MPRIS controls, and pure Lisp spectrum analyzer"
  :version "0.1.0"
  :depends-on ("generix/core" "generix/agentic" "generix/nyxt-bridge")
  :components
  ((:module "apps/lispamp"
    :serial t
    :components ((:file "protocol")
                 (:file "fft")
                 (:file "backends")
                 (:file "lispamp")))))

(asdf:defsystem "generix/chroma"
  :description "CHROMA: Color Hardware-Oriented Macro-Assembler, GOAL Layer 2 structs/entities, MBC5 linker, asset compiler, and live SameBoy semantic debug/MCP bridge"
  :version "0.1.0"
  :depends-on ("generix/core" "generix/gbc-studio")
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
                 (:file "visual-editors")
                 (:file "scenarios")
                 (:file "semantic-debug")))))

(asdf:defsystem "generix/calendar"
  :description "Calendar, Clock & Agenda with reusable ui-calendar-grid, local RFC 5545 .ics storage, world clocks, and SilverBullet Daily Notes"
  :version "0.1.0"
  :depends-on ("generix/core" "generix/agentic")
  :components
  ((:module "apps/calendar"
    :serial t
    :components ((:file "ics")
                 (:file "calendar")))))

(asdf:defsystem "generix"
  :description "Symbolics-inspired dynamic Common Lisp desktop environment"
  :version "0.1.0"
  :depends-on ("generix/core"
               "generix/file-browser"
               "generix/process-inspector"
               "generix/ai-quota"
               "generix/switchyard"
               "generix/nyxt-bridge"
               "generix/displays"
               "generix/agentic"
               "generix/hardware-rack"
               "generix/gbc-studio"
               "generix/image-studio"
               "generix/lispcalc"
               "generix/lispamp"
               "generix/chroma"
               "generix/calendar"))
