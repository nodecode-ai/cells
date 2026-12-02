# nodecode-channel-kit

Shared chat-room plumbing for Nodecode channel adapters (Discord, Telegram, Slack, Matrix, WhatsApp, Email, iMessage, X).

## Get it

Ships with Nodecode whenever a bundled chat room cell is installed.

## What it does

- Manages room admission policies, operator identity tagging, session routing, and thread boards.
- Handles live in-place status cards, chunked message delivery, outbound retry budgets, and file attachments.
- Exposes advisable hooks (`nck:decide-inbound`, `nck:execute-plan`, `nck:deliver-answer`) so rooms can be customized live.
