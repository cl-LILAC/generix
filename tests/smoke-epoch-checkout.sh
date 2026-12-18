#!/usr/bin/env bash
# From the Generix checkout after building the native shims and host tools.
# Publishes only to a throwaway Herbarium instance listening on loopback.
set -euo pipefail
umask 077
cd "$(dirname "$0")/.."
export LILAC_OS_DIR="$(realpath "${LILAC_OS_DIR:-../lilac-os}")"
export CL_SIDE2_DIR="$(realpath "${CL_SIDE2_DIR:-../cl-side2}")"
server=$(realpath "${HERBARIUM_BIN:-../herbarium/build/herbariumd}")
for bin in "$server" "$LILAC_OS_DIR"/build/{lilac-ctl,lilac-build}; do test -x "$bin"; done
export PATH="$LILAC_OS_DIR/build:$PATH"
mkdir -p build
tmp=$(mktemp -d "$PWD/build/epoch-checkout-XXXXXXXX")
pid=
cleanup() {
    if [[ -n $pid ]]; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -rf -- "$tmp"
}
trap cleanup EXIT
unset LILAC_REGISTRY_SIGNING_KEY LILAC_REGISTRIES_CONFIG LILAC_DESKTOP_GENERATION
unset http_proxy https_proxy HTTP_PROXY HTTPS_PROXY ALL_PROXY all_proxy
export HOME="$tmp" XDG_CONFIG_HOME="$tmp/.config" XDG_DATA_HOME="$tmp/.local/share"
export XDG_RUNTIME_DIR="$tmp/run" XDG_CACHE_HOME="$tmp/.cache" TMPDIR="$tmp/tmp"
mkdir -p "$XDG_CONFIG_HOME/lilac" "$XDG_RUNTIME_DIR" "$XDG_CACHE_HOME" "$TMPDIR"
port=$(python3 -c 'import socket
with socket.socket() as s:
    s.bind(("127.0.0.1",0))
    print(s.getsockname()[1])')
"$server" init --root "$tmp/store" --bind 127.0.0.1 --port "$port" --registry epoch-checkout |
    awk '/Admin token:/ {print $3}' > "$tmp/token"
test -s "$tmp/token"
"$server" serve --config "$tmp/store/herbarium.sexp" >"$tmp/server.log" 2>&1 &
pid=$!
for attempt in {1..100}; do
    kill -0 "$pid"
    if curl -q -fs "http://127.0.0.1:$port/v1/health" >/dev/null; then break; fi
    sleep .1
done
kill -0 "$pid"
curl -q -fs "http://127.0.0.1:$port/v1/health" >/dev/null
cat >"$XDG_CONFIG_HOME/lilac/registries.sexp" <<EOF
(:version 1 :registries ((:name "epoch-checkout" :kind :herbarium :url "http://127.0.0.1:$port"
  :token-file "$tmp/token" :trusted-keys ("$(cat "$tmp/store/signing_ed25519.pub")")
  :enabled t :priority 1)))
EOF
sbcl --noinform --no-sysinit --no-userinit --non-interactive \
     --eval '(require :asdf)' --eval '(asdf:load-asd (truename "generix.asd"))' \
     --eval '(asdf:load-system "generix/epoch")' --eval '(in-package :generix.epoch)' \
     --eval '(let* ((reg (first (herb-registries))) (id "epoch-checkout-001")
                    (ch "local/epoch-test") (paths (list (namestring (truename ".")) (uiop:getenv "LILAC_OS_DIR"))))
               (assert (and (equal "epoch-checkout" (getf reg :name))
                            (uiop:string-prefix-p "http://127.0.0.1:" (getf reg :url))))
               (let ((result (send-desktop reg ch id nil paths)))
                 (assert (equal (getf result :digest) (getf (by-id id (getf result :rows)) :sha256)))
                 (assert (equal (getf result :digest) (getf (by-id id (herb-list reg ch nil)) :sha256)))
                 (format t "~&PASS built checkout and verified the signed receipt with and without lilac-ctl.~%")))'
