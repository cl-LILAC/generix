#!/usr/bin/env bash
set -euo pipefail

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
SELF_PATH="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/$(basename "${BASH_SOURCE[0]}")"
cd "$REPO_DIR"

in_kmscon() {
    if [[ "${TERM:-}" == kmscon* ]]; then
        return 0
    fi
    local pid="$$" comm ppid
    while [[ -n "$pid" && "$pid" -gt 1 ]]; do
        comm="$(ps -o comm= -p "$pid" 2>/dev/null | tr -d '[:space:]' || true)"
        if [[ "$comm" == "kmscon" ]]; then
            return 0
        fi
        ppid="$(ps -o ppid= -p "$pid" 2>/dev/null | tr -d '[:space:]' || true)"
        [[ -z "$ppid" || "$ppid" == "$pid" ]] && break
        pid="$ppid"
    done
    return 1
}

# Ensure shared libraries are built BEFORE handing off DRM/KMS so any build output is visible.
if [[ ! -f build/libhal_wlroots.so || ! -f build/libgenerix_font.so || ! -f build/libgenerix_pty.so ]]; then
    if command -v wayland-scanner >/dev/null 2>&1 && pkg-config --exists wlroots-0.20 wayland-protocols freetype2 2>/dev/null; then
        make wlroots font pty
    else
        ./scripts/build-container.sh wlroots font pty
    fi
fi

# On distros using kmscon for VTs (e.g. Fedora 45 / Bazzite 45), kmscon holds exclusive DRM master
# on the active VT. Starting wlroots directly inside kmscon wedges DRM/KMS and the local console.
# Re-exec through kmscon-launch-gui so kmscon drops DRM master first and reclaims it on exit.
if [[ -z "${WAYLAND_DISPLAY:-}" && "${GENERIX_KMSCON_WRAPPED:-0}" != "1" ]] && in_kmscon; then
    if command -v kmscon-launch-gui >/dev/null 2>&1; then
        echo "==> Detected kmscon VT: handing off DRM master via kmscon-launch-gui..."
        GENERIX_KMSCON_WRAPPED=1 exec kmscon-launch-gui "$SELF_PATH" "$@"
    else
        echo "ERROR: Running inside kmscon, but kmscon-launch-gui was not found on PATH." >&2
        echo "  Starting bare DRM/KMS directly inside kmscon causes a DRM master collision and locks up the console." >&2
        echo "  Install kmscon-launch-gui, switch to a getty/fbcon VT, or launch from a Wayland display manager." >&2
        exit 1
    fi
fi

# On a foreground Linux console the kernel keymap is a second consumer of
# physical keys (including Console_Decr/Incr). Quiesce only our login VT;
# libseat/logind still owns device/session switching. A pty or display-manager
# handoff has no controlling console to modify here.
console=$(tty 2>/dev/null || true)
if [[ -z ${DISPLAY:-}${WAYLAND_DISPLAY:-} && ${GENERIX_KMSCON_WRAPPED:-0} != 1 &&
      $console =~ ^/dev/tty[1-9][0-9]*$ && -r /sys/class/tty/tty0/active &&
      ${console##*/} == "$(cat /sys/class/tty/tty0/active)" ]]; then
    console_mode() {
        python3 - "$console" "$@" <<'PY'
import array, fcntl, os, sys
fd = os.open(sys.argv[1], os.O_RDWR | os.O_NOCTTY)
if len(sys.argv) == 2:
    mode = array.array('i', [0])
    fcntl.ioctl(fd, 0x4B44, mode)  # KDGKBMODE
    print(mode[0])
else:
    fcntl.ioctl(fd, 0x4B45, int(sys.argv[2]))  # KDSKBMODE
PY
    }
    if original_mode=$(console_mode) && [[ $original_mode != 4 ]]; then
        # Install cleanup before disabling console input, including interrupted launches.
        trap 'console_mode "$original_mode"' EXIT
        if ! console_mode 4; then  # K_OFF on the local controlling VT
            trap - EXIT
        fi
    fi
fi

export XDG_SESSION_TYPE=wayland
export XDG_CURRENT_DESKTOP=generix
export MOZ_ENABLE_WAYLAND=1
export QT_QPA_PLATFORM=wayland
export WINIT_UNIX_BACKEND=wayland

STATE_DIR="${XDG_STATE_HOME:-$HOME/.local/state}/generix"
mkdir -p "$STATE_DIR"
STATE_LOG="${STATE_DIR}/session.log"

{
    echo "=== generix-session.sh starting at $(date -Is) ==="
    sbcl --noinform --disable-debugger --load scripts/run-standalone.lisp
} 2>&1 | tee /tmp/generix-session.log "$STATE_LOG"
