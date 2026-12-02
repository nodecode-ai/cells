# nodecode-cron

Run scheduled prompts and recurring checks inside durable Nodecode sessions.

## Get it

Ships with Nodecode. Manage schedules with `/cron` or from Lisp via `(help :cron)`.

## What it does

- Supports one-shot timers (`"in 45m"`, `"at 17:30"`), recurring intervals (`"every 2h"`), wall-clock rules (`"weekdays at 9:30"`), and 5-field cron expressions.
- Supports zero-cost shell pre-checks (`:check`) so a model turn fires only when a condition exits 0.
- Delivers each fire's answer back to the session that scheduled it and auto-pauses after repeated failures.
