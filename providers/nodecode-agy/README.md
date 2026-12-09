# nodecode-agy

Google Antigravity's CLI (`agy`) as a full Nodecode model lane over the [Agent Client Protocol](https://agentclientprotocol.com) (ACP).

Pick `agy/<model>` in `/models` (for example `agy/gemini-4-neon`, `agy/claude-opus-5-5`, or `agy/gemini-4-carbon`) and Nodecode keeps its own organism loop: your Lisp image, `eval`, memory, cells, and guards stay in charge, while `agy acp` provides the model turn on the Google account `agy` is already signed in to. Nothing here reads, copies, or stores a Google credential.

> **Difference from `nc://acp` (`acp/antigravity`):** `acp/antigravity` hands the entire coding loop to Antigravity's own agent (its own tools and permission prompts). `nodecode-agy` runs Antigravity's models **inside** Nodecode's organism, exposing Nodecode's `eval` and cell tools to `agy` over a loopback MCP server and blocking `agy`'s own file/shell built-ins via a workspace `PreToolUse` hook.

## Install

```sh
nodecode add nc://agy
```

Or copy this folder into `~/.nodecode/cells/nodecode-agy/` and restart Nodecode.

## Prerequisites

1. Install the Google Antigravity CLI (`agy`) and sign in once in your terminal (`agy`, or `agy acp --login`).
2. Python 3 on `PATH` (`python3` on Linux/macOS, `python` or `python3` on Windows) for the workspace `PreToolUse` hook that keeps `agy`'s built-in file/shell tools switched off.

## Use it

- **Shell / Desktop / Web:** Open `/models` and choose **Antigravity (agy)**, then pick a model and thinking effort (`low`, `medium`, `high`, `xhigh`).
- **Chat rooms (Discord, Matrix, etc.):** `/models agy gemini-4-neon` switches the channel or thread to `agy`; `/think` or the effort card picks the thinking level; `/models default` switches back.
- **`/agy`:** Shows lane status and opens quick actions to **Reset conversation** (`/agy reset`, starts this session's `agy` conversation fresh) or **Restart agy** (`/agy restart`, restarts `agy acp` while keeping saved sessions to resume).

The model list starts with Antigravity's known roster and updates automatically in `~/.nodecode/agy/roster.json` from whatever models and thinking levels your account's `session/new` advertises. Rounds run on the CLI's own Google plan, so they add zero balance cost to Nodecode.

## How a round works

- One `agy acp` process serves parallel sessions; it starts lazily on the first `agy/` round and restarts automatically if it exits. Each Nodecode session pairs with one `agy` session (kept in `agy/sessions.json`), so restarts resume cleanly via `session/resume`.
- Nodecode's system prompt is appended to `agy`'s via `_meta.antigravity.systemPrompt.append`, preceded by a short lane preface.
- Side calls (`complete`: session titles, recaps, helper forms) run on an ephemeral `agy` session of their own so they never collide with an in-flight turn.
- Nodecode's tools reach `agy` over a local loopback MCP server (`127.0.0.1`, random port, per-session bearer path token). When `agy` calls a Nodecode tool (`mcp_nodecode_<tool>`), the MCP `tools/call` stays held while Nodecode runs the tool under its own guard; the next round delivers the result back into the same `agy` turn.
- `agy` 1.5.27 loads a client's MCP tools lazily by default, behind its own `call_mcp_tool`, which the hook denies. The lane opts Nodecode's tools back into eager loading: every `tools/list` entry carries `_meta["antigravity/alwaysLoad"]`, and `session/new` and `session/resume` name the server in `_meta.antigravity.eagerMcpServers`.
- Because `agy` times out MCP calls at 180 s, a tool call held past `handoff_seconds` (default 170) is answered with a handoff note to end the turn, and its result rides as the next prompt.
- Because `agy` passes images in MCP results only as file paths instead of pixels, tool results carrying images (such as `(look path)` or incoming attachments) trigger a handoff note and deliver the image pixels in the next prompt.
- A workspace `PreToolUse` hook (`agy/workspace/.agents/hooks.json` + `gate.py` + `allowed.json`) allows only `mcp_nodecode_*` tools and the names listed in `allow_builtin`, denying all other `agy` built-ins. Permission requests from `agy` are also denied.
- A session moving onto `agy/` from another provider starts its fresh `agy` session with a transcript trimmed from the start to stay under 180 KB (leaving room for the newest message).

## Settings (`agy` section)

Optional. All keys have working defaults:

| Key | Default | What it does |
| --- | --- | --- |
| `command` | `"agy"` | The Antigravity CLI: a name on `PATH` or an explicit path |
| `arguments` | `["--disable-telemetry"]` | Flags passed after `agy acp` |
| `allow_builtin` | `["search_web", "update_steps"]` | `agy` built-in tools allowed to run; every other built-in is denied |
| `idle_seconds` | `900` | Seconds a round waits for `agy`'s next event before cancelling the turn (min 30) |
| `handoff_seconds` | `170` | Seconds an MCP tool call is held open before handing off to the next prompt (10 to 175) |

## Files kept in your Nodecode home

All state lives under `~/.nodecode/agy/`:

- `workspace/.agents/` - `hooks.json`, `gate.py`, `allowed.json`, and `gate.log` (tool name and verdict only, auto-rotated at 1 MB)
- `sessions.json` - Nodecode session id to `agy` session id pairs (pruned after 30 days unused)
- `roster.json` - latest models and thinking levels advertised by `agy`
- `lane.log` and `agy-stderr.log` - protocol diagnostics (methods, ids, sizes, and reasons; never prompt or tool bodies)
