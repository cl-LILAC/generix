;;;; Package definition for Generix Tube — LAN YouTube frontend, mpv IPC player,
;;;; and 1-key LispAmp audio handoff.

(defpackage #:generix.tube
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:async   #:generix.async)
                    (#:json    #:generix.json)
                    (#:img     #:generix.image)
                    (#:hal     #:generix.hal)
                    (#:session #:generix.session)
                    (#:win     #:generix.windows)
                    (#:wm      #:generix.tier1)
                    (#:pal     #:generix.palette)
                    (#:shelf   #:generix.shelf)
                    (#:lamp    #:generix.lispamp)
                    (#:notif   #:generix.notifications))
  (:export
   ;; Domain objects & presentation helpers
   #:tube-video #:make-tube-video #:tube-video-p
   #:tube-video-id #:tube-video-url #:tube-video-title
   #:tube-video-channel-id #:tube-video-channel-title #:tube-video-description
   #:tube-video-published-at #:tube-video-duration-sec #:tube-video-view-count
   #:tube-video-thumbnail-url #:tube-video-thumbnail-png-url
   #:tube-video-short-p #:tube-video-live-p #:tube-video-watched-p
   #:tube-video-position-sec #:tube-video-in-queue-p #:tube-video-queue-note
   #:tube-channel #:make-tube-channel #:tube-channel-p
   #:tube-channel-id #:tube-channel-handle #:tube-channel-title
   #:tube-channel-rss-url #:tube-channel-video-count #:tube-channel-unwatched-count
   #:tube-channel-last-polled-at #:tube-channel-last-error #:tube-channel-muted-p
   #:tube-chapter #:make-tube-chapter #:tube-chapter-title
   #:tube-chapter-start-sec #:tube-chapter-end-sec
   #:tube-transcript-cue #:make-tube-transcript-cue
   #:tube-transcript-cue-start-sec #:tube-transcript-cue-end-sec #:tube-transcript-cue-text
   #:tube-comment #:make-tube-comment #:tube-comment-p
   #:tube-comment-id #:tube-comment-author #:tube-comment-channel-id
   #:tube-comment-creator-p #:tube-comment-verified-p
   #:tube-comment-published-time #:tube-comment-likes #:tube-comment-reply-count
   #:tube-comment-text
   #:tube-resolved-stream #:make-tube-resolved-stream #:tube-resolved-stream-p
   #:tube-stream-video-id #:tube-stream-title #:tube-stream-channel-title
   #:tube-stream-channel-id #:tube-stream-description #:tube-stream-duration-sec
   #:tube-stream-view-count #:tube-stream-live-p #:tube-stream-used-cookies-p
   #:tube-stream-premium-available-p #:tube-stream-presets
   #:tube-stream-chapters #:tube-stream-subtitles #:tube-stream-expires-at
   #:tube-stream-preset #:tube-format-duration #:tube-format-views
   ;; Settings & client hooks
   #:*tube-http-request-fn* #:*tube-thumbnail-cache-dir*
   #:tube-service-url #:tube-token-file #:tube-ca-cert-path
   #:tube-fetch-status #:tube-fetch-feed #:tube-fetch-recommended
   #:tube-fetch-related #:tube-fetch-comments #:tube-search
   #:tube-fetch-subscriptions #:tube-subscribe #:tube-unsubscribe
   #:tube-sync-youtube-subscriptions #:tube-refresh-feed
   #:tube-fetch-queue #:tube-queue-add #:tube-queue-remove
   #:tube-fetch-history #:tube-fetch-playlist
   #:tube-resolve-video #:tube-fetch-transcript #:tube-fetch-subtitle-vtt
   #:tube-update-watch-state #:tube-trigger-ytdlp-update
   #:tube-fetch-thumbnail-png #:tube-thumbnail-cache-path
   ;; Video player backend protocol & implementations
   #:video-player-protocol #:video-player-backend
   #:player-name #:player-alive-p #:player-playing-p
   #:player-position-sec #:player-duration-sec #:player-speed #:player-volume
   #:player-muted-p #:player-repeat-p
   #:player-current-video-id #:player-current-title #:player-status-text
   #:player-start-video #:player-play-pause #:player-seek
   #:player-set-speed #:player-set-volume #:player-toggle-mute
   #:player-toggle-repeat #:player-toggle-captions
   #:player-load-subtitle #:player-set-subtitle-style
   #:player-has-subtitle-p #:player-captions-visible-p
   #:player-poll-state #:player-stop #:player-shutdown
   #:player-resize #:player-set-visible
   #:player-surface-tag #:player-surface-id
   #:player-embedded-p #:player-fullscreen-p #:player-render-mode
   #:mpv-ipc-backend #:gxbr-mpv-backend #:mock-video-player-backend
   #:find-generix-mpv-binary #:make-default-tube-player
   #:gxbr-mpv-version #:gxbr-mpv-frames-rendered
   #:gxbr-mpv-last-top-rgb #:gxbr-mpv-last-bot-rgb
   #:mpv-wayland-app-id #:mpv-surface-id #:mpv-embedded-p #:mpv-fullscreen-p
   ;; LispAmp 1-key audio handoff & live video deck source
   #:tube-lispamp-backend #:tube-deck-source #:tube-lispamp-source
   #:tube-handoff-to-lispamp
   ;; Application, commands, integrations & packaging
   #:generix-tube-app #:generix-tube #:open-generix-tube #:generix-tube-open-url
   #:tube-active-tab #:tube-detail-tab #:tube-selected-video #:tube-player
   #:tube-videos #:tube-channels #:tube-active-stream #:tube-transcript-cues
   #:tube-related-videos #:tube-comments
   #:tube-video-popped-out-p #:tube-video-fullscreen-p #:tube-theater-mode-p
   #:tube-select-tab #:tube-select-detail-tab #:tube-play-selected
   #:tube-play-next #:tube-play-prev
   #:tube-toggle-popout #:tube-toggle-fullscreen #:tube-toggle-theater
   #:tube-toggle-captions #:tube-toggle-sub-style-bar #:tube-apply-subtitle-style
   #:tube-handoff-selected-to-lispamp #:tube-clip-selected-to-shelf
   #:tube-register-integrations
   #:generix-tube-package-version #:generix-tube-package-self-check))
