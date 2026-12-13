#!/usr/bin/env bash
# Build Generix's C shared libraries inside a matching Fedora container.
# Useful on atomic/immutable distros (e.g. Bazzite / Silverblue / Kinoite)
# where layering wlroots-devel conflicts with custom host Mesa packages.
set -euo pipefail

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

REBUILD_IMAGE=0
if [[ "${1:-}" == "--rebuild-image" ]]; then
    REBUILD_IMAGE=1
    shift
fi

TARGETS=("$@")
if [[ ${#TARGETS[@]} -eq 0 ]]; then
    TARGETS=(all)
fi

if command -v podman >/dev/null 2>&1; then
    RUNTIME=podman
    MOUNT_OPT=":Z"
elif command -v docker >/dev/null 2>&1; then
    RUNTIME=docker
    MOUNT_OPT=""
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

BASE_IMAGE="${BASE_IMAGE:-registry.fedoraproject.org/fedora:${FEDORA_VERSION}}"
IMAGE_TAG="${GENERIX_BUILD_IMAGE:-localhost/generix-build:fedora-${FEDORA_VERSION}-cxx}"

if [[ "$REBUILD_IMAGE" -eq 1 ]] || ! "$RUNTIME" image exists "$IMAGE_TAG" 2>/dev/null; then
    echo "==> Building cached container image ${IMAGE_TAG} (base: ${BASE_IMAGE})..."
    "$RUNTIME" build -t "$IMAGE_TAG" - <<EOF
FROM ${BASE_IMAGE}
RUN dnf install -y --setopt=install_weak_deps=False \
        gcc gcc-c++ make pkgconf-pkg-config \
        wayland-devel wayland-protocols-devel \
        wlroots-devel libxkbcommon-devel pixman-devel \
        libdrm-devel freetype-devel \
    && dnf clean all
EOF
fi

mounts=(-v "${REPO_DIR}:/src${MOUNT_OPT}")
make_vars=()
for candidate in "${SIDE2_DIR:-}" "${REPO_DIR}/../../side2" /home/swatson/Repos/side2; do
    if [[ -n "$candidate" && -f "$candidate/shared/protocol.cpp" ]]; then
        side2_root="$(cd -- "$candidate" && pwd -P)"
        mounts+=(-v "${side2_root}:/side2:ro")
        make_vars+=(SIDE2_DIR=/side2)
        break
    fi
done

echo "==> Building [${TARGETS[*]}] inside ${IMAGE_TAG}..."
exec "$RUNTIME" run --rm \
    "${mounts[@]}" \
    -w /src \
    "$IMAGE_TAG" \
    make "${make_vars[@]}" "${TARGETS[@]}"
