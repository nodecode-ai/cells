# nodecode-prs

Automated GitHub pull-request triage, ranking, and review minutes after each push.

## Get it

Ships with Nodecode. Configure repositories under the `prs` config section and check `(help :prs)` or `/prs`.

## What it does

- Watches configured repositories and opens a dedicated session per pull request on new head commits.
- Ranks PRs across four tiers and posts citation-checked, comment-only reviews without pushing code.
- Enforces per-PR turn budgets and at-most-once admission per commit.
