;;;; Package definition for generix/git-core (plumbing, diff parser, and typed presentations).

(defpackage #:generix.git
  (:nicknames #:gx-git)
  (:use #:cl #:generix.protocol)
  (:local-nicknames (#:async #:generix.async)
                    (#:syntax #:generix.syntax)
                    (#:agent #:generix.agentic)
                    (#:theme #:generix.theme))
  (:export
   ;; Configuration & limits
   #:*git-default-timeout*
   #:*git-diff-output-limit*
   ;; Typed domain classes & presentation types
   #:git-repo #:git-repo-root #:git-repo-common-dir #:git-repo-head-ref
   #:git-repo-head-sha #:git-repo-branch #:git-repo-upstream
   #:git-repo-ahead #:git-repo-behind #:git-repo-operation-in-progress
   #:git-worktree #:git-wt-repo #:git-wt-path #:git-wt-branch #:git-wt-head-sha
   #:git-wt-main-p #:git-wt-detached-p #:git-wt-ahead #:git-wt-behind
   #:git-wt-dirty-count #:git-wt-prunable-p #:git-wt-locked-p
   #:git-branch #:git-branch-repo #:git-branch-name #:git-branch-upstream
   #:git-branch-sha #:git-branch-subject #:git-branch-ahead #:git-branch-behind
   #:git-branch-current-p #:git-branch-remote-p #:git-branch-worktree-path
   #:git-commit #:git-commit-repo #:git-commit-sha #:git-commit-short-sha
   #:git-commit-parents #:git-commit-author #:git-commit-email
   #:git-commit-timestamp #:git-commit-subject #:git-commit-body #:git-commit-refs
   #:git-file-status #:git-file-repo #:git-file-path #:git-file-old-path
   #:git-file-index-code #:git-file-worktree-code #:git-file-staged-p
   #:git-file-unstaged-p #:git-file-untracked-p #:git-file-conflicted-p
   #:git-file-renamed-p
   #:git-stash #:git-stash-repo #:git-stash-index #:git-stash-ref
   #:git-stash-sha #:git-stash-message #:git-stash-timestamp
   #:git-reflog-entry #:git-reflog-sha #:git-reflog-short-sha
   #:git-reflog-selector #:git-reflog-subject #:git-reflog-timestamp
   ;; Diff data structures
   #:git-diff-line #:make-git-diff-line
   #:diff-line-kind #:diff-line-text #:diff-line-old-no #:diff-line-new-no
   #:diff-line-word-ranges #:diff-line-no-newline-p
   #:git-hunk #:git-hunk-file #:git-hunk-old-start #:git-hunk-old-count
   #:git-hunk-new-start #:git-hunk-new-count #:git-hunk-header
   #:git-hunk-context-symbol #:git-hunk-lines #:git-hunk-staged-p
   #:git-hunk-collapsed-p #:git-hunk-added-count #:git-hunk-deleted-count
   #:git-file-diff #:file-diff-old-path #:file-diff-new-path #:file-diff-status
   #:file-diff-binary-p #:file-diff-mode-change #:file-diff-header-lines
   #:file-diff-hunks #:file-diff-staged-p #:file-diff-truncated-p
   #:file-diff-language #:file-diff-added-count #:file-diff-deleted-count
   ;; Diff parsing, intraline word-diff, Lisp outlines & partial-patch synthesis
   #:parse-unified-diff
   #:compute-intraline-diff
   #:resolve-lisp-enclosing-symbol
   #:annotate-diff-with-lisp-outlines
   #:synthesize-hunk-patch
   ;; Bounded async Git CLI plumbing & queries
   #:git-valid-ref-p
   #:git-run
   #:git-run-async
   #:git-repo-root-for-path
   #:git-operation-in-progress
   #:git-status
   #:git-list-worktrees
   #:git-list-branches
   #:git-list-commits
   #:git-list-stashes
   #:git-list-reflog
   #:git-diff-file
   #:git-diff-commit
   #:git-diff-worktree
   #:git-apply-patch))
