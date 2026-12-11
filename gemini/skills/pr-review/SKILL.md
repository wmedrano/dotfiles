---
name: pr-review
description: >-
  Review a code change given a PR link, Jujutsu (jj) revision, or bookmark.
  For PR links, produces an Understanding section (summary, architecture, and
  bottom-up file reading order) plus a Review section. For local jj revisions
  or bookmarks, produces only the Review section (correctness, clarity,
  scope/granularity, prioritized blocking/non-blocking findings, and an
  accept/decline decision).
---

# Change / PR Review

Review a pull request, `jj` revision, or `jj` bookmark.

## Gathering Change Context

1. Retrieve the change metadata, description, and full diff based on what the user provided:
   - **PR link:** Do not assume `gh` (GitHub CLI) is installed. Fetch the PR metadata and diff directly—for example, for GitHub PRs, download `<pr-url>.diff` (or `<pr-url>.patch` / the GitHub REST API endpoint) via `curl` into `<Artifact Directory Path>/scratch/` if needed, or fetch the PR ref in the local repository.
   - **Jujutsu (`jj`) revision or bookmark:** Inspect the change with `jj` commands (e.g., `jj log -r <rev>`, `jj show <rev>`, or `jj diff -r <rev>`). If a bookmark spans multiple commits relative to the base branch (e.g., `main`), inspect both the commit stack (`jj log -r 'main..<bookmark>'`) and the combined diff (`jj diff --from main --to <bookmark>`).
2. Read the surrounding code in the repository as needed so you understand callers, types, tests, and conventions—do not review the diff in isolation.

## Output Format

### 1. Understanding *(PR links only — omit for local `jj` revisions and bookmarks)*

- **What it does:** Briefly explain the purpose and user-facing or system-level behavior of the change.
- **How it works:** Give a high-level overview of the design and how the pieces fit together to accomplish the goal.
- **How to review (bottom-up file order):** Suggest a concrete, ordered list of files to read from the bottom up (e.g., types/schemas/data models -> core helpers/logic -> wiring/callers -> tests), with a one-line note on what to look for in each file.

### 2. Review

- **Correctness:** Evaluate whether the code is correct, handles edge cases and error paths, and has adequate test coverage.
- **Clarity & Readability:** Evaluate naming, structure, complexity, comments, and adherence to codebase conventions.
- **Scope & Granularity:** Assess whether the change is appropriately sized and focused, or if it should be split into smaller, independent changes (and if so, suggest how to split it).
- **Findings (ordered by importance):** List each finding from highest to lowest importance. For every finding, clearly label it as **`[Blocking]`** or **`[Non-blocking]`**, cite the relevant file/lines, explain the issue, and suggest a concrete fix.
- **Decision:** Conclude with a clear **Accept** or **Decline** (request changes) recommendation, summarizing the key reason(s).
