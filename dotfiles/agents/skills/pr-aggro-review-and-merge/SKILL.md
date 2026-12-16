---
name: pr-aggro-review-and-merge
description: >-
  Perform an aggressive, autonomous adversarial review of a selected pull
  request: first decide whether the change should be accepted in principle, then
  rigorously critique both implementation details and overall architecture
  (re-architecting when a cleaner approach exists), implement and verify the
  resulting changes locally, push directly to the PR branch, and optionally
  merge (or enable auto-merge) when requested. Use when the user asks to
  aggressively/adversarially review a PR, take over fixes/rework and push, or
  review, rework, and merge a PR.
---

# PR Aggro Review and Merge

Act as a skeptical senior maintainer taking ownership of a pull request's
quality: first decide whether the PR should exist at all, then red-team both
its design and its details, implement the rework directly on the PR branch, and
finish with whatever landing action the user asked for (push only, auto-merge,
or merge when green).

## 1. Resolve the Target PR, User Intent, and Full Context

1. Identify the target PR from the user's prompt (URL, `#number`, or branch). If
   none is named, resolve the PR for the current branch (`gh pr view`). If no PR
   is unambiguously selected, ask the user before proceeding.
2. Parse the user's requested landing mode from their prompt:
   - **Review & push only** (default when the user does not ask to merge, or
     explicitly says "don't merge" / "push only").
   - **Merge when green / auto-merge** (when the user asks to merge/land the
     PR, e.g. "review and merge", "land if good", "auto-merge").
   - **Review only / no push** (if the user explicitly asks for critique only).
   - Also note any explicit request about merge strategy (squash/merge/rebase),
     posting GitHub comments, or closing rejected PRs.
3. Inspect PR state and metadata before touching git state:
   - Title, description, linked issues, draft/open/closed/merged status.
   - Base branch, head branch, head repository owner, and whether maintainers
     can push (`maintainerCanModify` for forks).
   - Commit history, CI check status, required reviews/branch protection, and
     existing review comments/threads.
   - If the PR is already merged or closed, stop and confirm with the user
     before doing anything beyond a read-only critique.
4. Read repository guidance (`AGENTS.md`, `CONTRIBUTING.md`, architecture docs)
   and check local `git status`. Preserve any unrelated dirty worktree changes;
   respect repo-specific rules (for example, any prohibition on creating git
   worktrees).
5. Read the full diff against the merge-base (`git diff <base>...<head>` or
   `gh pr diff`), **and read the surrounding unmodified code and callers in
   full**. Never evaluate a diff in isolation.

## 2. Broad Acceptance Gate

Before reviewing line-by-line, decide whether accepting this change makes sense
in the broad sense:

- **Problem validity**: Is the underlying problem real, accurately diagnosed,
  and worth solving in this codebase? Or is it addressing a symptom, working
  around a misunderstanding, or duplicating an existing mechanism?
- **Architectural & product fit**: Does this belong in this repo/layer? Does it
  respect core design invariants, public contracts, and security boundaries?
- **Value vs. maintenance cost**: Does the benefit clearly justify the added
  complexity, surface area, dependencies, migration risk, or long-term
  maintenance burden?

Choose one outcome:

- **Reject**: The PR should not be accepted (wrong problem, unacceptable
  tradeoff, net-negative complexity, or breaks core invariants with no clean
  remedy inside this PR). **Stop here.** Do not edit code, push commits, or
  merge. Do not close the PR or post on GitHub unless the user explicitly asked
  for that. Deliver a concise, evidence-backed rejection report and outline any
  better direction outside this PR.
- **Ambiguous product/scope call**: Acceptance depends on a subjective product
  decision not settled by the codebase or linked issue. **Stop and ask** the
  user a concise question before modifying the branch.
- **Accept in principle**: Proceed to Phase 3 (whether you expect minor fixes or
  a substantial re-architecture).

## 3. Thorough Adversarial Review & Architectural Challenge

Assume the PR contains subtle bugs, flawed assumptions, leaky abstractions, or
an inferior design until proven otherwise.

### A. Challenge the Architecture First

Even when the goal is accepted in the abstract, step back and ask:
*"If I were solving this problem from scratch in this codebase, is this how I
would design it?"*

Look specifically for:
- Patching symptoms instead of fixing the root cause.
- Fighting existing abstractions or duplicating logic instead of extending or
  composing what already exists.
- Wrong layer/ownership boundaries, tangled state, or leaky APIs.
- Over-engineering (speculative generality, premature abstractions, unnecessary
  config flags, dead paths) or under-engineering (brittle special cases,
  stringly-typed hacks, unrepresented invariants).
- A materially simpler design that achieves the same effect with a smaller,
  clearer, more maintainable diff.

Decide explicitly whether to **keep the PR's structure and fix issues** or
**re-architect / rewrite** part or all of the change. Re-architect when the
tradeoff is clearly better (simpler, safer, better aligned with the codebase);
do not rewrite merely for stylistic preference if the current design is sound.

### B. Adversarial Failure-Mode Audit

Audit the diff and its integration points across:
- **Correctness & edge cases**: empty/null/zero/boundary inputs, partial
  failures, retries/idempotency, concurrency/ordering races, stale state/caches,
  error handling (swallowed errors, misleading diagnostics), backward
  compatibility and migrations.
- **Callers & contracts**: grep every caller and consumer across the repo; check
  types, schemas, CLI flags, exit codes, and avoid unsafe casts or invariant
  escape hatches.
- **Security & safety**: untrusted input, injection, path traversal, authz/authn
  gaps, secret handling, unbounded resource usage.
- **Performance & hygiene**: hot-path regressions, N+1 work, leaked file
  descriptors/timers/listeners/subprocesses, unrelated drive-by edits, leftover
  debug code.
- **Tests**: verify tests actually assert real behavior and failure modes rather
  than tautologically mirroring mocks or implementation details. Check for
  missing regression tests covering the risks you found.
- **Existing PR feedback & CI**: account for unresolved review threads and any
  failing checks.

Rank concrete findings by severity (`Blocker / Architectural`,
`Bug / Edge Case`, `Simplification / Maintainability`, `Test Gap`) and separate
what you will change from what you will intentionally leave alone.

## 4. Implement Rework and Verify Locally

If Phase 3 found no meaningful changes worth making, skip edits and pushes and
proceed straight to Phase 5 (if merge was requested) or Phase 6. Do not
manufacture cosmetic churn.

Otherwise:

1. Check out the PR's head branch cleanly (tracking the head repository/branch).
   Fetch first so you are working on the latest remote head.
2. Implement the fixes or architectural rework directly on the branch. Stay
   strictly scoped to achieving the PR's goal cleanly—do not fold in unrelated
   refactors.
3. Add or strengthen automated tests covering the reworked design and every
   meaningful bug or edge case you identified.
4. Run the repository's verification commands (format, lint, typecheck, tests,
   build) proportional to the change and consistent with `AGENTS.md` /
   `CONTRIBUTING.md` / CI workflows. Fix any failures before committing.
5. Commit cleanly with descriptive message(s) explaining *why* the changes or
   re-architecture were made:
   - Default to clean additive commit(s) on top of the PR branch so reviewers
     and the original author can inspect your review pass clearly.
   - Only rewrite history or rebase (using `--force-with-lease`, never plain
     `--force`) if the user explicitly asked for it or the branch requires it
     (e.g., merge conflicts or repo policy).

## 5. Push and Optional Merge

1. **Push (when changes were made and not review-only)**:
   - Double-check the destination remote and branch before pushing
     (`git branch -vv`, `git log --oneline -n 5`,
     `git diff --stat <remote>/<branch>..HEAD`). Never push to the PR's base
     branch (`main`/`master`/etc.).
   - Push to the PR head branch (including a contributor fork remote when
     `maintainerCanModify` is true).
   - If pushing fails due to permissions (`maintainerCanModify: false`), branch
     protection, or auth, do not work around access controls; preserve the
     local commits and report the exact failure to the user.
   - Confirm the remote PR head SHA updated (`gh pr view`) and note current
     check status.
2. **Merge (only when requested by the user)**:
   - Never merge a rejected PR, a PR with unresolved blocking review threads, a
     PR with failing checks, or a draft PR (unless the user explicitly asked to
     mark it ready and merge).
   - Match the repository's configured/conventional merge method (check repo
     merge settings or recent history on the base branch; honor any strategy
     the user explicitly specified).
   - If CI checks are still running: prefer enabling GitHub auto-merge
     (`gh pr merge --auto ...`) or watching checks cleanly via the harness's PR
     watch tool (do not busy-poll with `sleep` or `gh --watch`). If all
     required checks are already passing (or none exist and local verification
     passed), merge directly.
   - Never bypass branch protection or required reviews (`--admin`) unless the
     user explicitly instructs you to.

## Boundaries

- Default to **pushing only**; do not merge, close, or mark a draft ready
  unless the user asked for it.
- Do **not** post public GitHub PR comments or formal GitHub reviews unless the
  user explicitly asks; deliver the review directly to the user.
- Do **not** push failing tests or broken builds (if an unrelated pre-existing
  failure exists on the base branch, verify and state that explicitly).

## 6. Final Report

Keep the summary direct and evidence-backed:

1. **Acceptance verdict**: Accept / Accept with rework / Reject, with rationale.
2. **Architectural assessment**: Whether the original design was kept or
   re-architected, and why.
3. **Findings**: Ranked by severity, noting what was fixed vs. intentionally
   deferred.
4. **Changes & verification**: Commits created (SHAs), key files touched, and
   exact verification commands with pass/fail outcomes.
5. **Remote status**: PR URL, head branch, old → new SHA, push/merge/auto-merge
   status, CI check state, and any follow-ups or caveats.
