#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
HOST_SRC="$SCRIPT_DIR/host/generix-firefox-host.py"
EXT_DIR="$SCRIPT_DIR/extension"
CHROME_CSS_SRC="$SCRIPT_DIR/chrome/userChrome.css"
CHROME_MODELINE_CSS_SRC="$SCRIPT_DIR/chrome/userChrome-modeline.css"
CONTENT_CSS_SRC="$SCRIPT_DIR/chrome/userContent.css"
DIST_DIR="$SCRIPT_DIR/dist"

HOST_DEST="$HOME/.local/libexec/generix-firefox-host.py"
HOST_NAME="generix_browser_bridge"
EXT_ID="generix-bridge@lilac.local"

INSTALL_USERCHROME=0
TAB_MODE="hidden"
PACKAGE_XPI=0
SIGN_XPI=0
EXPLICIT_PROFILE=""

usage() {
  cat <<'EOF'
Usage: install.sh [OPTIONS]

Installs the Generix <-> Firefox Native Messaging host and manifests into both
~/.config/mozilla/native-messaging-hosts/ (Firefox 147+ XDG) and
~/.mozilla/native-messaging-hosts/ (legacy fallback).

Options:
  --userchrome          Install minimal single-bar Chroma Lithograph userChrome.css
                        + userContent.css and enable legacy stylesheets
  --tab-mode <mode>     With --userchrome, set Firefox's built-in tab strip CSS:
                        hidden (default; use Generix's native 20px modeline bar),
                        modeline (20px Vim-modeline CSS inside Firefox), or
                        full (keep Firefox's horizontal tab strip visible)
  --modeline-tabs       Shorthand for --tab-mode modeline
  --keep-tabs           Shorthand for --tab-mode full
  --profile <dir>       Explicit Firefox profile directory (used with --userchrome)
  --package-xpi         Build unsigned dist/generix-bridge.xpi
  --sign                Sign an unlisted self-distributed .xpi via web-ext
                        (requires AMO_JWT_ISSUER and AMO_JWT_SECRET env vars)
  -h, --help            Show this help message
EOF
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --userchrome) INSTALL_USERCHROME=1; shift ;;
    --tab-mode) TAB_MODE="${2:?missing tab mode (hidden|modeline|full)}"; shift 2 ;;
    --modeline-tabs) TAB_MODE="modeline"; shift ;;
    --keep-tabs) TAB_MODE="full"; shift ;;
    --profile) EXPLICIT_PROFILE="${2:?missing profile dir}"; shift 2 ;;
    --package-xpi) PACKAGE_XPI=1; shift ;;
    --sign) SIGN_XPI=1; shift ;;
    -h|--help) usage; exit 0 ;;
    *) echo "Unknown option: $1" >&2; usage >&2; exit 2 ;;
  esac
done

case "$TAB_MODE" in
  hidden|modeline|full) ;;
  *) echo "Invalid --tab-mode: $TAB_MODE (expected hidden, modeline, or full)" >&2; exit 2 ;;
esac

install_host() {
  mkdir -p "$(dirname "$HOST_DEST")"
  install -m 0755 "$HOST_SRC" "$HOST_DEST"

  local manifest
  manifest=$(cat <<EOF
{
  "name": "$HOST_NAME",
  "description": "Generix Desktop Bridge native messaging host for Firefox",
  "path": "$HOST_DEST",
  "type": "stdio",
  "allowed_extensions": [
    "$EXT_ID"
  ]
}
EOF
)

  for dir in \
    "${XDG_CONFIG_HOME:-$HOME/.config}/mozilla/native-messaging-hosts" \
    "$HOME/.mozilla/native-messaging-hosts"; do
    mkdir -p "$dir"
    printf '%s\n' "$manifest" > "$dir/$HOST_NAME.json"
    echo "Installed native host manifest: $dir/$HOST_NAME.json"
  done
  echo "Installed native host executable: $HOST_DEST"
}

detect_firefox_profile() {
  if [[ -n "$EXPLICIT_PROFILE" ]]; then
    echo "$EXPLICIT_PROFILE"
    return 0
  fi
  python3 - <<'PY'
import configparser, os, sys
candidates = [
    os.path.join(os.environ.get("XDG_CONFIG_HOME", os.path.expanduser("~/.config")), "mozilla", "firefox"),
    os.path.expanduser("~/.mozilla/firefox"),
]
for base in candidates:
    ini = os.path.join(base, "profiles.ini")
    if not os.path.isfile(ini):
        continue
    cp = configparser.RawConfigParser()
    cp.read(ini)
    # Prefer [Install*] Default first, then Default=1 profile, then default-release.
    for sec in cp.sections():
        if sec.startswith("Install") and cp.has_option(sec, "Default"):
            rel = cp.get(sec, "Default")
            path = rel if os.path.isabs(rel) else os.path.join(base, rel)
            if os.path.isdir(path):
                print(path)
                sys.exit(0)
    fallback = None
    for sec in cp.sections():
        if sec.startswith("Profile") and cp.has_option(sec, "Path"):
            rel = cp.get(sec, "Path")
            is_rel = cp.get(sec, "IsRelative", fallback="1") == "1"
            path = os.path.join(base, rel) if is_rel else rel
            if not os.path.isdir(path):
                continue
            if cp.get(sec, "Default", fallback="0") == "1" or "default-release" in rel:
                print(path)
                sys.exit(0)
            fallback = fallback or path
    if fallback:
        print(fallback)
        sys.exit(0)
sys.exit(1)
PY
}

install_userchrome() {
  local profile
  if ! profile="$(detect_firefox_profile)"; then
    echo "Could not detect a Firefox profile. Pass --profile <dir>." >&2
    exit 1
  fi
  mkdir -p "$profile/chrome"
  if [[ -f "$profile/chrome/userChrome.css" ]]; then
    local backup="$profile/chrome/userChrome.css.bak-$(date +%Y%m%d-%H%M%S)"
    cp "$profile/chrome/userChrome.css" "$backup"
    echo "Backed up existing userChrome.css -> $backup"
  fi
  if [[ "$TAB_MODE" == "modeline" && -f "$CHROME_MODELINE_CSS_SRC" ]]; then
    cp "$CHROME_MODELINE_CSS_SRC" "$profile/chrome/userChrome.css"
  else
    cp "$CHROME_CSS_SRC" "$profile/chrome/userChrome.css"
    if [[ "$TAB_MODE" == "full" ]]; then
      sed -i 's/^#TabsToolbar,$/\/* #TabsToolbar kept visible via --tab-mode full *\//' "$profile/chrome/userChrome.css"
      sed -i 's/^#TabsToolbar-customization-target,$/\/* #TabsToolbar-customization-target *\//' "$profile/chrome/userChrome.css"
    fi
  fi
  echo "Installed userChrome.css (tab-mode=$TAB_MODE) -> $profile/chrome/userChrome.css"
  if [[ -f "$CONTENT_CSS_SRC" ]]; then
    if [[ -f "$profile/chrome/userContent.css" ]]; then
      local cbackup="$profile/chrome/userContent.css.bak-$(date +%Y%m%d-%H%M%S)"
      cp "$profile/chrome/userContent.css" "$cbackup"
      echo "Backed up existing userContent.css -> $cbackup"
    fi
    cp "$CONTENT_CSS_SRC" "$profile/chrome/userContent.css"
    echo "Installed userContent.css -> $profile/chrome/userContent.css"
  fi

  local pref_line='user_pref("toolkit.legacyUserProfileCustomizations.stylesheets", true);'
  local user_js="$profile/user.js"
  if [[ ! -f "$user_js" ]] || ! grep -Fq "toolkit.legacyUserProfileCustomizations.stylesheets" "$user_js"; then
    printf '\n// Enabled by Generix Firefox Bridge\n%s\n' "$pref_line" >> "$user_js"
    echo "Enabled userChrome.css stylesheets in $user_js"
  fi
}

package_xpi() {
  mkdir -p "$DIST_DIR"
  local out="$DIST_DIR/generix-bridge.xpi"
  python3 - "$EXT_DIR" "$out" <<'PY'
import os, sys, zipfile
src, out = sys.argv[1], sys.argv[2]
with zipfile.ZipFile(out, "w", compression=zipfile.ZIP_DEFLATED) as zf:
    for root, _, files in os.walk(src):
        for name in sorted(files):
            full = os.path.join(root, name)
            rel = os.path.relpath(full, src)
            zf.write(full, rel)
print(f"Packaged unsigned XPI: {out}")
PY
}

sign_xpi() {
  if ! command -v web-ext >/dev/null 2>&1; then
    echo "web-ext is required for --sign (install via: npm i -g web-ext)" >&2
    exit 1
  fi
  local creds_file="${AMO_CREDS_FILE:-$HOME/.firefox-addon-creds}"
  if [[ ( -z "${AMO_JWT_ISSUER:-}" || -z "${AMO_JWT_SECRET:-}" ) && -f "$creds_file" ]]; then
    set -a
    # shellcheck source=/dev/null
    source "$creds_file"
    set +a
  fi
  local api_key="${AMO_JWT_ISSUER:-${WEB_EXT_API_KEY:-}}"
  local api_secret="${AMO_JWT_SECRET:-${WEB_EXT_API_SECRET:-}}"
  : "${api_key:?Set/export AMO_JWT_ISSUER (or put it in ~/.firefox-addon-creds) from https://addons.mozilla.org/developers/addon/api/key/}"
  : "${api_secret:?Set/export AMO_JWT_SECRET (or put it in ~/.firefox-addon-creds) from https://addons.mozilla.org/developers/addon/api/key/}"
  mkdir -p "$DIST_DIR"
  web-ext sign \
    --source-dir="$EXT_DIR" \
    --artifacts-dir="$DIST_DIR" \
    --channel=unlisted \
    --api-key="$api_key" \
    --api-secret="$api_secret"
  echo "Signed unlisted XPI written into $DIST_DIR/"
}

install_host
if [[ "$INSTALL_USERCHROME" -eq 1 ]]; then
  install_userchrome
fi
if [[ "$PACKAGE_XPI" -eq 1 ]]; then
  package_xpi
fi
if [[ "$SIGN_XPI" -eq 1 ]]; then
  sign_xpi
fi

cat <<EOF

Next steps:
  1. Quick live test on standard Firefox:
       Open about:debugging#/runtime/this-firefox -> "Load Temporary Add-on..."
       Select: $EXT_DIR/manifest.json
  2. Permanent install on standard Firefox:
       Export AMO_JWT_ISSUER & AMO_JWT_SECRET (free Mozilla AMO developer key)
       and run: $SCRIPT_DIR/install.sh --sign
       Then install the signed .xpi from $DIST_DIR/ in about:addons.
  3. Optional flat Chroma Lithograph chrome:
       $SCRIPT_DIR/install.sh --userchrome
EOF
