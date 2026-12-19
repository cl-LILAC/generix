;;;; MicroBench — Common Lisp Microcontroller Lab Bench (Core Package).
;;;;
;;;; Shared headless core for the Generix GUI, standalone TUI, and agent MCP.
;;;; Zero Wayland/GUI dependencies.

(defpackage #:generix.microbench
  (:use #:cl)
  (:nicknames #:microbench #:mb)
  (:export
   ;; Shim & low-level helpers
   #:*microbench-shim-path*
   #:ensure-microbench-shim
   #:monotonic-ms
   #:pid-alive-p
   #:open-pty-pair
   #:tty-enter-raw
   #:tty-leave-raw
   #:tty-size
   #:+poll-in+
   #:+poll-out+
   #:+poll-err+
   #:+poll-hup+
   #:poll-fds

   ;; Conditions
   #:microbench-error
   #:board-locked-error
   #:board-locked-error-board-id
   #:board-locked-error-lease
   #:board-not-found-error
   #:backend-unavailable-error

   ;; Core models
   #:board-info
   #:board-info-p
   #:make-board-info
   #:board-id
   #:board-by-id-path
   #:board-device-path
   #:board-alias
   #:board-vid
   #:board-pid
   #:board-manufacturer
   #:board-product
   #:board-serial-number
   #:board-chip-family
   #:board-ignored-p
   #:board-online-p
   #:board-last-seen-ms
   #:board-display-label

   #:board-lease
   #:board-lease-p
   #:make-board-lease
   #:lease-id
   #:lease-board-id
   #:lease-holder
   #:lease-scope
   #:lease-pid
   #:lease-acquired-at
   #:lease-expires-at
   #:lease-mode
   #:lease-expired-p

   #:partition-entry
   #:partition-entry-p
   #:make-partition-entry
   #:partition-name
   #:partition-type
   #:partition-subtype
   #:partition-offset
   #:partition-size
   #:partition-flags
   #:parse-partitions-csv

   #:fs-entry
   #:fs-entry-p
   #:make-fs-entry
   #:fs-entry-path
   #:fs-entry-size
   #:fs-entry-kind
   #:fs-entry-partition
   #:fs-entry-fs-type

   #:serial-line
   #:serial-line-p
   #:make-serial-line
   #:serial-line-seq
   #:serial-line-timestamp-ms
   #:serial-line-raw
   #:serial-line-text
   #:serial-line-level
   #:serial-line-tag
   #:serial-line-ansi-p
   #:strip-ansi
   #:parse-serial-line
   #:extract-backtrace-addresses
   #:extract-telemetry-pairs

   #:backtrace-frame
   #:backtrace-frame-p
   #:make-backtrace-frame
   #:backtrace-frame-pc
   #:backtrace-frame-sp
   #:backtrace-frame-function
   #:backtrace-frame-file
   #:backtrace-frame-line

   #:bench-job
   #:bench-job-p
   #:make-bench-job
   #:job-id
   #:job-kind
   #:job-board-id
   #:job-project-dir
   #:job-status
   #:job-exit-code
   #:job-started-ms
   #:job-finished-ms
   #:job-output-lines
   #:job-summary

   ;; Board discovery & config persistence
   #:*config-path-override*
   #:*state-dir-override*
   #:*serial-by-id-dir*
   #:*sys-tty-dir*
   #:microbench-config-path
   #:microbench-state-dir
   #:load-microbench-config
   #:save-microbench-config
   #:discover-boards
   #:find-board
   #:resolve-board-id
   #:set-board-alias
   #:remove-board-alias
   #:set-board-ignored
   #:set-board-project
   #:board-project-dir
   #:board-macros
   #:set-board-macros
   #:default-ignored-usb-p
   #:classify-usb-board

   ;; Serial session & port yield/reclaim
   #:serial-session
   #:make-serial-session
   #:session-board-id
   #:session-device-path
   #:session-baud
   #:session-fd
   #:session-state
   #:session-yield-reason
   #:session-rx-bytes
   #:session-tx-bytes
   #:session-auto-reconnect-p
   #:session-ulisp-detected-p
   #:session-connect
   #:session-disconnect
   #:session-set-baud
   #:session-yield
   #:session-reclaim
   #:session-poll
   #:session-send-string
   #:session-send-bytes
   #:session-reset
   #:session-enter-bootloader
   #:session-lines
   #:session-clear-lines
   #:session-add-line-hook
   #:session-remove-line-hook
   #:session-check-external-lock
   #:register-active-session
   #:unregister-active-session
   #:find-active-session
   #:list-active-sessions

   ;; Local host-level board locking
   #:acquire-board-lock
   #:renew-board-lock
   #:release-board-lock
   #:board-lock-status
   #:list-board-locks
   #:reap-stale-board-locks
   #:with-board-lock

   ;; Toolchain backend CLOS protocol
   #:microbench-backend
   #:*backends*
   #:register-backend
   #:unregister-backend
   #:find-backend
   #:list-backends
   #:detect-project-backend
   #:backend-name
   #:backend-description
   #:backend-available-p
   #:backend-detect-p
   #:backend-environments
   #:backend-build
   #:backend-flash
   #:backend-erase
   #:backend-partitions
   #:backend-fs-list
   #:backend-fs-read
   #:backend-fs-write
   #:backend-elf-path
   #:backend-monitor-baud
   #:backend-decode-backtrace
   #:backend-ulisp-p
   #:backend-ulisp-eval))
