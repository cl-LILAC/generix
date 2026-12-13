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
     (:file "theme")
     (:file "desktop-menu")
     (:file "overlay")
     (:file "windows")
     (:file "ui-core")
     (:file "ui-widgets")
     (:file "apps")
     (:file "editor")
     (:file "shell")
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
     (:file "workbench")
     (:file "workbench-notes")))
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
  :description "Genera-style typed filesystem and object browser"
  :version "0.1.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/file-browser"
    :serial t
    :components ((:file "file-browser")))))

(asdf:defsystem "generix/process-inspector"
  :description "Pure-Lisp /proc process table and lilac-init service inspector"
  :version "0.1.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/process-inspector"
    :serial t
    :components ((:file "process-inspector")))))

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
  :description "Asynchronous Common Lisp bridge and Browser Desk for Nyxt"
  :version "0.1.0"
  :depends-on ("generix/core")
  :components
  ((:module "apps/nyxt-bridge"
    :serial t
    :components ((:file "nyxt-bridge")))))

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
                 (:file "studio-ui")
                 (:file "agentic")
                 (:file "mcp-server")))))

(asdf:defsystem "generix/chroma"
  :description "CHROMA: Color Hardware-Oriented Macro-Assembler, MBC5 linker, asset compiler, and live SameBoy hot-patch bridge"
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
                 (:file "demo-rom")
                 (:file "studio-bridge")))))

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
               "generix/gbc-studio"
               "generix/chroma"))
