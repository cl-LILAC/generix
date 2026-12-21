# Agent Instructions (`cl-LILAC/generix`)

Generix is a Common Lisp (SBCL) + C11 `wlroots 0.20` desktop environment with zero external Quicklisp/Qlot dependencies.

## Engineering Rules

1. **Work in a dedicated git worktree** (e.g. `../generix-wt-<slug>` on a feature branch); never edit directly on `main` or touch sibling worktrees owned by other sessions.
2. **Zero external Lisp dependencies:** pure SBCL plus optional C11 shims in `c/`.
3. **Docstrings on every exported symbol:** keep `audit-exported-docstrings` green.
4. **0 B steady-state idle allocation gate:** idle `session-step` loops (4,096 steps) and steady-state `ui-render` loops must allocate 0 bytes. Cache formatted/wrapped strings on state change and use `with-widget-clip`.
5. **Use `generix.ui` / `generix.theme` abstractions:** paint bevels with `generix.theme:theme-paint-bevel` (early modules) or `generix.ui:paint-bevel`, use surface-aware theme tokens so all bundled light/dark themes stay legible, and keep bitmap pixel-font UI chrome crisp ASCII.
6. **Isolate test environments:** run SBCL tests with a temporary `HOME` and `XDG_CONFIG_HOME` so local user configs do not leak into reload tests.

## Generix Handbook (Required on Every Change)

Whenever you add, modify, refactor, or remove user-visible behavior, apps, commands, settings, keybindings, Lisp APIs, wire protocols, or host/OS tools:

1. Check drift in the sibling [`cl-LILAC/generix-handbook`](https://github.com/cl-LILAC/generix-handbook) checkout (`make drift`, `make drift-os`, `make drift-repo REPO=<repo>`, or `bin/lilac-handbook which ...`).
2. Update, add, refactor, or remove the affected chapters under `generix-handbook/pages/` (plus `covers`, typed refs, `command-lines.sexp`, and `INVESTIGATIONS.md` when applicable) following `generix-handbook/CONTRIBUTING.md`.
3. Verify with `make test lint` and `make check` (plus the relevant volume/integration tests). Only advance a chapter's `verified` commit after running its checks against that revision.

Stage the updated Handbook into Generix (`make -C ../generix stage-handbook HANDBOOK_DIR="$PWD" && make check-staged`) before building a desktop generation that should ship the new edition.

## Post-Merge Packaging & Releases

### Apps under `apps/<app>/` → Tier 2 Epoch Live Package
- **Pure Common Lisp app changes** (compatible with the current `:generix-api` base image):
  1. Acquire a per-channel Herbarium lease (`herbarium_lease_acquire` on `pkg/<id>` with `claim_id: "<id>-<ver>"`) so parallel agents cannot collide on the same package channel or SemVer.
  2. On first touch, bootstrap `apps/<app>/generix-pkg-<id>.asd` and exported `(<id>-package-version)` + `(<id>-package-self-check)` helpers (see `apps/calendar/` as template).
  3. Bump SemVer, update the app's Handbook chapter (`pages/apps/`), and run the app tests + `tests/test-packages.lisp` (including the 0 B idle gate).
  4. After merging cleanly to `main`, create an annotated release tag `pkg/<id>/v<ver>` on `main`, build and verify with `lilac-build pkg`, publish the signed Tier 2 live package to the configured Herbarium registry, and release your channel lease.
- **Removing or retiring an app:** remove code, `generix.asd` entries, command/launcher registrations, tests, and Handbook coverage; stage the removal in Herbarium's `:desktop` release train (`herbarium_train_stage` with `retires_apps`) for the next Tier 1 `gen-NNN` build, and check whether an existing Tier 2 package entry should be deprecated.
- **Core-coupled app changes** (requiring new `lisp/` or `c/` APIs): do **not** publish a standalone Tier 2 package against the old `:generix-api` — stage them in the Tier 1 release train instead.

### Core `lisp/` or `c/` Changes → Tier 1 Herbarium Release Train (`gen-NNN`)
- **Feature agents do NOT run `scripts/lilac-release` directly per PR.** After merging core changes to `main` and addressing Handbook drift, stage your merged commit into Herbarium's open release accumulator batch via **`herbarium_train_stage`** (`slot: "desktop"`, `repo`, `commit`, `summary`, `handbook_commit`, `requires_host_p`).
- **One serialized Release Builder claims and cuts the accumulated batch:** call **`herbarium_train_claim`** to lock the slot and mint the authoritative next `gen-NNN`, prepare the generation in `../lilac-os` via `scripts/lilac-release` (`init`, `build`, `audit`, `verify-workers`, VM rehearsal, `fixture`, `preflight`; pass `--no-host` if no host payload changed), call **`herbarium_train_ready`**, and **stop before publishing** to wait for explicit operator confirmation before running `scripts/lilac-release publish ... --confirm-publish` and `herbarium_train_complete`.
