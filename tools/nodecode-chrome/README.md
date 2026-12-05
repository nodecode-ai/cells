# nodecode-chrome

Lets the model drive the user's real, signed-in Chrome. `browser-extension/` is
pi-chrome's MV3 extension, vendored as the Nodecode Chrome Connector with the
changes its NOTICE lists (MIT). The host side is Lisp: an HTTP long-poll bridge
on `127.0.0.1:17318`, the port the extension's manifest hard-codes, and the
formatters that fit a page snapshot into a tool result.

There is no `chrome` tool. The model calls functions in the `chrome:` package
through `eval`, such as `(chrome:snapshot)`, `(chrome:click "el-12" :snapshot t)`
and `(chrome:navigate url)`, or `(chrome:send "page.scroll" :delta-y 800)` for
any extension action, and reads the full list from `(help :chrome)`. Without a
target, actions run in the session's own automation tab, never the user's
active one. `(chrome:screenshot)` saves a file and returns its path.

A command is queued and then taken by one poll. The timeout says which
happened. A command still queued when it expires never ran, so retry is safe;
one a poll took has a fresh window to return its result. A poll older than the
newest one answers "none" without taking a command, so a service worker Chrome
has replaced cannot steal one. A result the extension cannot post is retried,
then kept in `chrome.storage.session` and posted on the next poll; a 404 means
the bridge settled it or no longer knows it, and is not retried. The long poll
is 20s, ten under Chrome's MV3 idle kill.

## Setup

The cell copies the extension to `~/.nodecode/chrome-extension/`, and
**Install the extension** in `/chrome` names that folder to load at `chrome://extensions`. Loading
the cell and the extension is the consent: every session may drive Chrome.

`/chrome` holds the operator's controls: **Status**, **Doctor**, **Install the
extension**, and for a session **Leave Chrome's focus alone** or **Bring Chrome
forward**, which decides whether its actions leave Chrome's focus alone.

One process on the machine serves the port. Any other process of the same
home that runs the cell, such as a headless `nodecode rpc`, a bench or a second
gateway, sends its commands through that one, and takes the port over once
that one exits. A process of another home has no Chrome while the port is
served, because the owner refuses its secret. `(chrome:status)` and any command
say so.

```jsonc
"chrome": {"enabled": true, "background": true,
           "screenshot_dir": "~/.nodecode/chrome-screenshots"}
```

## Threat model

The bridge listens on loopback only and refuses browser origins other than
the extension. A request that moves a command (`GET /next`, `POST /result`,
`POST /command`) must also carry the bridge secret as
`Authorization: Bearer <secret>`. The cell writes the secret, 0600, as
`bridge-secret.txt` into `~/.nodecode/chrome-extension/`, and the extension
reads it from there. So another user on the machine, or a process that cannot
read your home, can neither take a command, nor forge its result, nor drive
Chrome. The bridge also refuses any extension Origin but the one Chrome gives
the extension loaded from that folder. A process running as you can read the
secret, as it can read the rest of your home, so the bridge still does not
defend you against your own account.

An extension loaded before the secret existed hears the newer version on its
next poll and reloads itself. **Status** in `/chrome` names one that still polls
without the secret; reload it at `chrome://extensions`.

Tests: `just chrome-check` in nodecode.
