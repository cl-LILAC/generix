# Generix Passwords (`generix/passwords`)

Read-only Motif/CDE × Chroma Lithograph password vault browser and Command Palette quick-copy app wrapping the official Bitwarden CLI (`bw`) behind a pluggable CLOS `vault-protocol`.

## Security Posture
- **100% read-only:** Only invokes `bw status`, `bw unlock --raw --passwordenv`, `bw lock`, `bw sync`, `bw list folders`, `bw list items`, and `bw get password|totp|notes|username|uri`. Never invokes `bw serve`, `bw create`, `bw edit`, `bw delete`, or `bw export`.
- **No secrets in argv or parent env:** Master passphrases and `BW_SESSION` pass strictly via child-only `:extra-env` in `generix.async:run-bounded-command`, never via `--session` or shell commands.
- **Metadata-only presentations:** `vault-entry` and `vault-folder` objects hold only non-secret metadata (title, kind, username, host/URIs, folder, capability flags). `bw list items` output is projected to metadata immediately and its raw buffer is scrubbed. Secrets are fetched strictly on demand for Copy or brief Reveal.
- **Agent & Inspector hygiene:** `print-object`, `inspect-object`, and `generix.agentic:serialize-for-agent` never emit passwords, TOTP values, secure note bodies, or `BW_SESSION`.
- **Auto-clearing clipboard & auto-lock:** Copied secrets arm a 30 s countdown and clear the Wayland clipboard only if its FNV-1a fingerprint still matches. Revealed secrets auto-hide and scrub after 15 s. Vaults auto-lock on idle (10 min), Generix session lock (`Super+Ctrl+L`), or window close.

## One-Time Setup
Initial account login and 2FA stay in the official CLI:

```bash
# Optional for self-hosted Vaultwarden / EU cloud:
# bw config server https://vault.example.com
bw login
```

Then open **Applications → Passwords** (or run `open-passwords` from Meta-Run / Command Palette).

## Keyboard Shortcuts
- Locked: `Enter` unlock, `Esc` scrub passphrase field
- Unlocked: `j`/`k` or `Up`/`Down` navigate, `/` focus search, `c`/`Enter` copy password, `u` copy username, `t` copy TOTP, `r` toggle 15 s reveal, `s` sync, `l` lock, `i` inspect metadata, `Esc` hide reveal / exit search
- Meta-Run (`Super+Space`, when vault unlocked): match any vault entry by name, username, or host — `Enter` copies password (30 s auto-clear), `Shift+Enter` copies username, `Ctrl+Enter` copies TOTP code
