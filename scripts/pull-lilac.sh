#!/usr/bin/env bash
# Pull all cl-LILAC repositories (generix, glish, lilac-init, lilac-os, plus
# any other sibling cl-LILAC checkouts under the lilac root directory).
#
# Skips linked git worktrees (*-wt-*) and never clobbers dirty or diverged
# trees when using the default --ff-only mode.
set -euo pipefail

SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
REPO_DIR="$(cd -- "$SCRIPT_DIR/.." && pwd -P)"

# Resolve the lilac umbrella parent directory even if invoked from a worktree.
if git -C "$REPO_DIR" rev-parse --git-common-dir >/dev/null 2>&1; then
    COMMON_GIT="$(cd -- "$REPO_DIR" && cd -- "$(git rev-parse --git-common-dir)" && pwd -P)"
    MAIN_REPO="$(dirname -- "$COMMON_GIT")"
else
    MAIN_REPO="$REPO_DIR"
fi
LILAC_ROOT="${LILAC_ROOT:-$(dirname -- "$MAIN_REPO")}"

CANONICAL_REPOS=(generix glish lilac-init lilac-os)
CLONE_BASE_URL="${LILAC_CLONE_BASE_URL:-https://github.com/cl-LILAC}"

MODE="ff-only"   # ff-only | rebase | fetch-only
CLONE_MISSING=0
ALLOW_DIRTY=0

usage() {
    cat <<'EOF'
Usage: scripts/pull-lilac.sh [options]

Pull all cl-LILAC git repositories under LILAC_ROOT (default: parent of generix).

Options:
  --ff-only      Fast-forward pull only (default; safe on diverged branches)
  --rebase       Pull with --rebase --autostash
  --fetch-only   Fetch remotes and report behind/ahead counts without pulling
  --dry-run      Alias for --fetch-only
  --clone        Clone any missing canonical cl-LILAC repos (generix, glish, lilac-init, lilac-os)
  --allow-dirty  Attempt pull even when a repo has unstaged/staged changes
  --root DIR     Override the lilac umbrella directory (or set LILAC_ROOT)
  -h, --help     Show this help message
EOF
}

while [[ $# -gt 0 ]]; do
    case "$1" in
        --ff-only)     MODE="ff-only" ;;
        --rebase)      MODE="rebase" ;;
        --fetch-only|--dry-run) MODE="fetch-only" ;;
        --clone)       CLONE_MISSING=1 ;;
        --allow-dirty) ALLOW_DIRTY=1 ;;
        --root)
            [[ $# -ge 2 ]] || { echo "error: --root requires a directory" >&2; exit 2; }
            LILAC_ROOT="$2"
            shift
            ;;
        -h|--help)     usage; exit 0 ;;
        *)
            echo "error: unknown option: $1" >&2
            usage >&2
            exit 2
            ;;
    esac
    shift
done

if [[ ! -d "$LILAC_ROOT" ]]; then
    echo "error: LILAC_ROOT does not exist: $LILAC_ROOT" >&2
    exit 1
fi

is_cl_lilac_repo() {
    local dir="$1"
    # Only primary checkouts (where .git is a directory), never linked worktrees (.git file).
    [[ -d "$dir/.git" ]] || return 1
    local url
    url="$(git -C "$dir" remote get-url origin 2>/dev/null || true)"
    [[ "${url,,}" == *"github.com/cl-lilac/"* || "${url,,}" == *"github.com:cl-lilac/"* ]]
}

# Optionally clone missing canonical cl-LILAC repos first.
if [[ "$CLONE_MISSING" -eq 1 ]]; then
    for name in "${CANONICAL_REPOS[@]}"; do
        target="$LILAC_ROOT/$name"
        if [[ ! -e "$target" ]]; then
            echo "==> Cloning missing cl-LILAC repo: $name -> $target"
            git clone "${CLONE_BASE_URL}/${name}.git" "$target"
        fi
    done
fi

# Collect canonical repos in stable order, plus any additional cl-LILAC sibling repos.
REPOS=()
declare -A SEEN=()
for name in "${CANONICAL_REPOS[@]}"; do
    cand="$LILAC_ROOT/$name"
    if is_cl_lilac_repo "$cand"; then
        REPOS+=("$cand")
        SEEN["$name"]=1
    fi
done

shopt -s nullglob
for cand in "$LILAC_ROOT"/*; do
    [[ -d "$cand" ]] || continue
    name="$(basename -- "$cand")"
    [[ -n "${SEEN[$name]:-}" ]] && continue
    if is_cl_lilac_repo "$cand"; then
        REPOS+=("$cand")
        SEEN["$name"]=1
    fi
done
shopt -u nullglob

if [[ ${#REPOS[@]} -eq 0 ]]; then
    echo "No cl-LILAC repositories found under $LILAC_ROOT (pass --clone to clone them)." >&2
    exit 1
fi

echo "LILAC root: $LILAC_ROOT  (mode: $MODE)"
echo

SUMMARY_LINES=()
FAILURES=0

for repo in "${REPOS[@]}"; do
    name="$(basename -- "$repo")"
    branch="$(git -C "$repo" branch --show-current 2>/dev/null || true)"
    [[ -n "$branch" ]] || branch="(detached)"
    before="$(git -C "$repo" rev-parse --short HEAD 2>/dev/null || echo "none")"

    echo "==> [$name] ($branch @ $before)"

    if ! git -C "$repo" fetch --prune origin; then
        SUMMARY_LINES+=("$(printf '%-14s %-12s %-18s %s' "$name" "$branch" "FETCH-FAILED" "$before")")
        FAILURES=$((FAILURES + 1))
        continue
    fi

    upstream="$(git -C "$repo" rev-parse --abbrev-ref --symbolic-full-name '@{u}' 2>/dev/null || true)"
    if [[ -z "$upstream" ]]; then
        if git -C "$repo" show-ref --verify --quiet "refs/remotes/origin/$branch"; then
            upstream="origin/$branch"
        else
            echo "    skipped: no upstream tracking branch for $branch"
            SUMMARY_LINES+=("$(printf '%-14s %-12s %-18s %s' "$name" "$branch" "NO-UPSTREAM" "$before")")
            continue
        fi
    fi

    read -r ahead behind <<<"$(git -C "$repo" rev-list --left-right --count "HEAD...$upstream")"

    if [[ "$MODE" == "fetch-only" ]]; then
        state="up-to-date"
        if [[ "$behind" -gt 0 && "$ahead" -gt 0 ]]; then
            state="diverged (+$ahead/-$behind)"
        elif [[ "$behind" -gt 0 ]]; then
            state="behind $behind"
        elif [[ "$ahead" -gt 0 ]]; then
            state="ahead $ahead"
        fi
        echo "    $state (vs $upstream)"
        SUMMARY_LINES+=("$(printf '%-14s %-12s %-18s %s' "$name" "$branch" "$state" "$before")")
        continue
    fi

    if [[ "$behind" -eq 0 ]]; then
        if [[ "$ahead" -gt 0 ]]; then
            echo "    already up to date (ahead of $upstream by $ahead commit(s))"
            SUMMARY_LINES+=("$(printf '%-14s %-12s %-18s %s' "$name" "$branch" "ahead +$ahead" "$before")")
        else
            echo "    already up to date"
            SUMMARY_LINES+=("$(printf '%-14s %-12s %-18s %s' "$name" "$branch" "up-to-date" "$before")")
        fi
        continue
    fi

    if [[ "$branch" == "(detached)" ]]; then
        echo "    skipped: detached HEAD ($behind commit(s) behind $upstream)"
        SUMMARY_LINES+=("$(printf '%-14s %-12s %-18s %s' "$name" "$branch" "SKIP-DETACHED" "$before")")
        FAILURES=$((FAILURES + 1))
        continue
    fi

    dirty="$(git -C "$repo" status --porcelain --untracked-files=no)"
    if [[ -n "$dirty" && "$ALLOW_DIRTY" -eq 0 && "$MODE" != "rebase" ]]; then
        echo "    skipped: working tree has tracked modifications ($behind commit(s) behind $upstream)"
        SUMMARY_LINES+=("$(printf '%-14s %-12s %-18s %s' "$name" "$branch" "SKIP-DIRTY" "$before (-$behind)")")
        FAILURES=$((FAILURES + 1))
        continue
    fi

    pull_args=()
    if [[ "$MODE" == "rebase" ]]; then
        pull_args=(--rebase --autostash)
    else
        pull_args=(--ff-only)
    fi

    if git -C "$repo" pull "${pull_args[@]}" origin "$branch"; then
        after="$(git -C "$repo" rev-parse --short HEAD)"
        SUMMARY_LINES+=("$(printf '%-14s %-12s %-18s %s -> %s (+%d)' "$name" "$branch" "UPDATED" "$before" "$after" "$behind")")
    else
        echo "    failed: pull ${pull_args[*]} could not complete cleanly"
        SUMMARY_LINES+=("$(printf '%-14s %-12s %-18s %s' "$name" "$branch" "PULL-FAILED" "$before (-$behind)")")
        FAILURES=$((FAILURES + 1))
    fi
done

echo
echo "Summary:"
printf '  %-14s %-12s %-18s %s\n' "REPO" "BRANCH" "STATUS" "REVISION"
printf '  %-14s %-12s %-18s %s\n' "----" "------" "------" "--------"
for line in "${SUMMARY_LINES[@]}"; do
    echo "  $line"
done

exit "$FAILURES"
