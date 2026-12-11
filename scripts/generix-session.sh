#!/usr/bin/env bash
set -euo pipefail

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_DIR"

export XDG_SESSION_TYPE=wayland
export XDG_CURRENT_DESKTOP=generix
export MOZ_ENABLE_WAYLAND=1
export QT_QPA_PLATFORM=wayland
export WINIT_UNIX_BACKEND=wayland

# Ensure shared libraries are built before entering DRM/KMS
if [[ ! -f build/libhal_wlroots.so || ! -f build/libgenerix_font.so || ! -f build/libgenerix_pty.so ]]; then
    make wlroots font pty
fi

# Note: WAYLAND_DISPLAY is exported to systemd/D-Bus by generix once the Wayland socket opens.
exec sbcl --noinform --load scripts/run-standalone.lisp 2>&1 | tee /tmp/generix-session.log
