# nodecode-web

Use Nodecode in a browser tab served directly from the running gateway at `/web/`.

## Get it

Ships with Nodecode. Run `nodecode web` to open the browser surface.

## What it does

- Serves the single-page web UI from `page/` on the gateway's own loopback port.
- Streams live sessions, turns, and task state over the gateway sync protocol.
- No build step required; all sessions and state stay on your machine.
