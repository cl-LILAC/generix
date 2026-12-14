# Fedora build environment for compiling the Common Lisp Lem editor
# (native Wayland/SDL2 + ncurses frontends) for Generix / LILAC without
# layering -devel packages onto atomic/immutable hosts such as Bazzite.
ARG FEDORA_VERSION=45
FROM registry.fedoraproject.org/fedora:${FEDORA_VERSION}

RUN dnf install -y --setopt=install_weak_deps=False \
        sbcl git make gcc gcc-c++ redhat-rpm-config curl ca-certificates which findutils \
        tar gzip bzip2 pkgconf-pkg-config \
        ncurses-devel openssl3-libs libffi-devel sqlite-devel enchant2-devel \
        libvterm-devel libtree-sitter-devel \
        SDL2-devel SDL2_image-devel SDL2_ttf-devel \
    && dnf clean all

# Install Qlot system-wide (/usr/local/lib/qlot + /usr/local/bin/qlot)
# so it works cleanly under rootless podman --userns=keep-id.
RUN curl -fsSL https://qlot.tech/installer | sh \
    && chmod -R a+rX /usr/local/lib/qlot /usr/local/bin/qlot

ENV PATH="/usr/local/bin:/usr/bin:/bin"
WORKDIR /lem
