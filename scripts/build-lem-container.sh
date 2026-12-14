#!/usr/bin/env bash
# Build the Common Lisp Lem editor (native SDL2 Wayland + ncurses) inside a
# matching Fedora container defined by containers/lem-build.Containerfile.
#
# Designed for atomic/immutable Fedora hosts (Bazzite / Silverblue) as well as
# standard Linux workstations: zero host -devel layering, zero Ubuntu AppImage
# WebKitGTK/GIO conflicts, and bundles only the optional runtime addon .so
# files (such as libSDL2_ttf) that atomic hosts may omit.
set -euo pipefail

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
CONTAINERFILE="${REPO_DIR}/containers/lem-build.Containerfile"

REBUILD_IMAGE=0
INSTALL_BIN=0
TARGET="${LEM_TARGET:-sdl2-ncurses}"
LEM_DIR="${LEM_DIR:-${HOME}/Repos/lem}"
LEM_REPO="${LEM_REPO:-https://github.com/lem-project/lem.git}"
LEM_REF="${LEM_REF:-}"
OUT_DIR="${LEM_OUT_DIR:-${REPO_DIR}/build/lem}"

usage() {
    cat <<EOF
Usage: $(basename "$0") [options]

Options:
  --rebuild-image       Force rebuild of the cached lem-build container image
  --target TARGET       Lem Makefile target (default: sdl2-ncurses; also: sdl2, ncurses)
  --lem-dir DIR         Path to Lem git checkout (default: ~/Repos/lem; cloned if absent)
  --ref REF             Optional git branch/tag/commit to checkout when cloning
  --out-dir DIR         Output bundle directory (default: <generix>/build/lem)
  --install             Symlink ~/.local/bin/lem -> <out-dir>/lem after building
  -h, --help            Show this help
EOF
}

while [[ $# -gt 0 ]]; do
    case "$1" in
        --rebuild-image) REBUILD_IMAGE=1; shift ;;
        --install)       INSTALL_BIN=1; shift ;;
        --target)        TARGET="$2"; shift 2 ;;
        --lem-dir)       LEM_DIR="$2"; shift 2 ;;
        --ref)           LEM_REF="$2"; shift 2 ;;
        --out-dir)       OUT_DIR="$2"; shift 2 ;;
        -h|--help)       usage; exit 0 ;;
        *)
            echo "error: unknown option: $1" >&2
            usage >&2
            exit 2
            ;;
    esac
done

if command -v podman >/dev/null 2>&1; then
    RUNTIME=podman
    RUN_OPTS=(--security-opt label=disable --userns=keep-id)
elif command -v docker >/dev/null 2>&1; then
    RUNTIME=docker
    RUN_OPTS=(--user "$(id -u):$(id -g)")
else
    echo "error: neither podman nor docker found on PATH" >&2
    exit 1
fi

FEDORA_VERSION="${FEDORA_VERSION:-}"
if [[ -z "$FEDORA_VERSION" && -r /etc/os-release ]]; then
    # shellcheck disable=SC1091
    . /etc/os-release
    if [[ "${ID:-}" == "fedora" || "${ID_LIKE:-}" == *fedora* ]]; then
        FEDORA_VERSION="${VERSION_ID:-}"
    fi
fi
FEDORA_VERSION="${FEDORA_VERSION:-45}"

IMAGE_TAG="${GENERIX_LEM_BUILD_IMAGE:-localhost/generix-lem-build:fedora-${FEDORA_VERSION}-v1}"

if [[ "$REBUILD_IMAGE" -eq 1 ]] || ! "$RUNTIME" image inspect "$IMAGE_TAG" >/dev/null 2>&1; then
    echo "==> Building cached container image ${IMAGE_TAG} from containers/lem-build.Containerfile..."
    "$RUNTIME" build \
        --build-arg "FEDORA_VERSION=${FEDORA_VERSION}" \
        -f "$CONTAINERFILE" \
        -t "$IMAGE_TAG" \
        "${REPO_DIR}/containers"
fi

if [[ ! -d "${LEM_DIR}/.git" ]]; then
    echo "==> Cloning Lem (${LEM_REPO}) into ${LEM_DIR}..."
    mkdir -p "$(dirname "$LEM_DIR")"
    if [[ -n "$LEM_REF" ]]; then
        git clone --recursive --depth 1 --branch "$LEM_REF" "$LEM_REPO" "$LEM_DIR"
    else
        git clone --recursive --depth 1 "$LEM_REPO" "$LEM_DIR"
    fi
else
    echo "==> Using existing Lem checkout: ${LEM_DIR}"
fi

LEM_DIR_REAL="$(cd "$LEM_DIR" && pwd -P)"
mkdir -p "$OUT_DIR"
OUT_DIR_REAL="$(cd "$OUT_DIR" && pwd -P)"

CACHE_DIR="${XDG_CACHE_HOME:-${HOME}/.cache}/generix-lem-build"
mkdir -p "${CACHE_DIR}/home" "${CACHE_DIR}/xdg-cache"

echo "==> Building Lem target [${TARGET}] inside ${IMAGE_TAG}..."
# Mount LEM_DIR and cache at their exact host paths so SBCL's saved core
# records real host paths for CFFI libraries (e.g. libasyncprocess.so, terminal.so).
"$RUNTIME" run --rm \
    "${RUN_OPTS[@]}" \
    --memory=8g \
    --memory-swap=8g \
    -e HOME="${CACHE_DIR}/home" \
    -e XDG_CACHE_HOME="${CACHE_DIR}/xdg-cache" \
    -e LEM_BUILD_TARGET="${TARGET}" \
    -e LEM_SRC_DIR="${LEM_DIR_REAL}" \
    -e LEM_STAGE_DIR="${OUT_DIR_REAL}" \
    -v "${LEM_DIR_REAL}:${LEM_DIR_REAL}" \
    -v "${OUT_DIR_REAL}:${OUT_DIR_REAL}" \
    -v "${CACHE_DIR}/home:${CACHE_DIR}/home" \
    -v "${CACHE_DIR}/xdg-cache:${CACHE_DIR}/xdg-cache" \
    -w "${LEM_DIR_REAL}" \
    "$IMAGE_TAG" \
    bash -euo pipefail -c '
        qlot install
        make "$LEM_BUILD_TARGET"
        test -x "${LEM_SRC_DIR}/lem"

        mkdir -p "${LEM_STAGE_DIR}/lib"
        rm -f "${LEM_STAGE_DIR}/lem.real" "${LEM_STAGE_DIR}/lib"/*.so*
        install -m 755 "${LEM_SRC_DIR}/lem" "${LEM_STAGE_DIR}/lem.real"

        # Stage only optional addon shared libraries that atomic hosts like
        # Bazzite may omit from the base OS image (never glibc/Mesa/Wayland/SDL2).
        for pattern in \
            "/usr/lib64/libSDL2_ttf-2.0.so*" \
            "/usr/lib64/libSDL2_image-2.0.so*" \
            "/usr/lib64/libSDL2_gfx-1.0.so*" \
            "/usr/lib64/libvterm.so*" \
            "/usr/lib64/libtree-sitter.so*" \
            "/usr/lib64/libenchant-2.so*" \
            "/usr/lib64/libplutosvg.so*" \
            "/usr/lib64/libplutovg.so*"; do
            for f in $pattern; do
                if [ -e "$f" ]; then
                    cp -a "$f" "${LEM_STAGE_DIR}/lib/"
                fi
            done
        done
    '

cat > "${OUT_DIR_REAL}/lem" <<'WRAPPER'
#!/usr/bin/env bash
set -euo pipefail
SELF_DIR="$(cd "$(dirname "$(readlink -f "${BASH_SOURCE[0]}")")" && pwd)"
# Append bundled addon libs (e.g. libSDL2_ttf) as fallback so native host
# Wayland/Mesa/SDL2 libraries are always preferred when present.
if [[ -n "${LD_LIBRARY_PATH:-}" ]]; then
    export LD_LIBRARY_PATH="${LD_LIBRARY_PATH}:${SELF_DIR}/lib"
else
    export LD_LIBRARY_PATH="${SELF_DIR}/lib"
fi
if [[ -n "${WAYLAND_DISPLAY:-}" && -z "${SDL_VIDEODRIVER:-}" ]]; then
    export SDL_VIDEODRIVER="wayland,x11"
fi
# Pass `--` so SBCL's runtime forwards --version/--help/--eval to lem:main.
exec "${SELF_DIR}/lem.real" -- "$@"
WRAPPER
chmod 755 "${OUT_DIR_REAL}/lem"

# Verify the dumped executable starts Lem cleanly with zero missing shared libraries.
LEM_VER="$("${RUNTIME}" run --rm "${RUN_OPTS[@]}" \
    -v "${LEM_DIR_REAL}:${LEM_DIR_REAL}:ro" \
    -v "${OUT_DIR_REAL}:${OUT_DIR_REAL}:ro" \
    -v "${CACHE_DIR}/xdg-cache:${CACHE_DIR}/xdg-cache:ro" \
    "$IMAGE_TAG" \
    "${OUT_DIR_REAL}/lem" --version 2>&1)"
if printf '%s\n' "$LEM_VER" | grep -qi "debugger invoked\|error opening shared object" \
   || ! printf '%s\n' "$LEM_VER" | grep -Eiq '^lem[[:space:]]+[0-9]'; then
    echo "error: built Lem binary failed version smoke check:" >&2
    printf '%s\n' "$LEM_VER" >&2
    exit 1
fi

echo "==> Lem built cleanly: ${OUT_DIR_REAL}/lem (${LEM_VER})"
ls -lh "${OUT_DIR_REAL}/lem" "${OUT_DIR_REAL}/lem.real"
ls -1 "${OUT_DIR_REAL}/lib" 2>/dev/null | sed 's/^/    lib\//' || true

if [[ "$INSTALL_BIN" -eq 1 ]]; then
    mkdir -p "${HOME}/.local/bin"
    ln -sfn "${OUT_DIR_REAL}/lem" "${HOME}/.local/bin/lem"
    echo "==> Installed symlink: ~/.local/bin/lem -> ${OUT_DIR_REAL}/lem"
fi
