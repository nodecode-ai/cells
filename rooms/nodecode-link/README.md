# nodecode-link

Reach your local Nodecode web page from anywhere through a single outbound relay tunnel.

## Get it

Ships with Nodecode. Run `/link on` to open the tunnel and `/link off` to close it.

## What it does

- Opens one outbound WebSocket from your machine to the relay (`uplink.nodecode.ai` by default) with no inbound port opened.
- Replays browser requests on loopback using your local gateway token, keeping sessions and data on your machine.
- Pairs each new browser once via a 6-digit verification code confirmed at the host.
