#!/usr/bin/env bash
set -euo pipefail

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_DIR"

export XDG_SESSION_TYPE=wayland
export XDG_CURRENT_DESKTOP=lisp-de
export MOZ_ENABLE_WAYLAND=1
export QT_QPA_PLATFORM=wayland
export WINIT_UNIX_BACKEND=wayland

# Ensure shared libraries are built before entering DRM/KMS
if [[ ! -f build/libhal_wlroots.so || ! -f build/liblispde_font.so || ! -f build/liblispde_pty.so ]]; then
    make wlroots font pty
fi

exec sbcl --noinform --load scripts/run-standalone.lisp 2>&1 | tee /tmp/lisp-de-session.log
