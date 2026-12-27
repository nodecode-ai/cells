# Guard

This cell stops the agent from running a short list of risky shell commands:
`sudo`, removing a critical directory, `mkfs`, `curl | sh` and the like. When a
rule matches, the call does not run. The agent gets a refusal instead, and it
hands you the command to run yourself.

Guard is a speed bump, not a security boundary. The agent's eval tool has
your machine's full authority, and a determined call can be written in a way
no pattern sees. Guard catches the common slips.

## Turn it on

`/setup` turns it on when you pick **Recommended**. Otherwise run
`nodecode add guard`. It ships with Nodecode, so nothing is downloaded, and it
needs no config: the built-in rules apply as soon as it is on.

To turn it off, select it in `/cells` and press space, or set
`"enabled": false` in its `guard` section.

## Keep commands out of your home folder

A rule reads what a command says. A script it starts, or a variable that turned
out empty, does something else: on 2026-12-25 a test script ending in
`rm -rf $D/cache $D/home $D/tmp` ran with `D` empty and deleted most of a
`~/.config`. No pattern sees that. With `"sandbox": true` it cannot happen:
every command the agent runs is started in a bubblewrap box where your home
folder and every other mounted drive are read-only, except:

- **the project it works in**: the repository (or, outside one, the folder) of
  the session's folder, or the one the command enters with `cd DIR`,
  `git -C DIR` or `:directory`;
- **scratch**: `/tmp`, `~/.cache`, the npm and cargo caches, Nodecode's `tmp/`;
- **a program's settings it names**: `write-file ~/.config/niri/config.kdl`,
  `sed -i ... ~/.bashrc`, `cd ~/.config/niri && ...` write without a question.
  The one folder is open, to the one command. What was in it is copied first, at
  most once an hour, to `~/.nodecode/guard-copies/` (the newest five are kept; a
  folder of over 5,000 files is not copied);
- **what you open**: by answering the question (below), with `writable` in the
  config, or with `/allow-write ~/.config/niri` for an hour (`/allow-write
  FOLDER MINUTES`; `off` closes it; alone it lists what is open).

The home folder itself is never writable, also when the session is opened on
it. For a second project the agent names it: `(nodecode-guard:writing
("~/other") (sh ...))`. Keys, wallets and browser profiles (`~/.ssh`,
`~/.gnupg`, `~/.config/google-chrome`, ...) are yours to open, and so are the
folders `protected` lists: with `ask` on, you are asked. A script that does not
say it writes a settings folder cannot, and neither can one whose variable came
out empty.

A script, a background job and anything else a command starts stay in its box.
The same limits hold for `run-program`, `delete-file`, `delete-directory-tree`,
`write-file` and `edit` written in a call.

```jsonc
"guard": { "sandbox": true, "writable": ["~/wt"], "protected": ["~/Documents"] }
```

It is Linux only and needs the `bubblewrap` package. With the package missing
no command runs, rather than running without the box. It adds a few
hundredths of a second to a command.

It is made against mistakes, not against intent. Not covered: commands on
another machine, a program started through `systemd-run --user` (which is how to
start one meant to stay open, and podman), and a thread a call leaves behind.
Keep snapshots or a backup all the same.

## Ask before refusing

With `"ask": true` in the `guard` section, you are asked instead of having to
open folders yourself. The shell, the web page and the desktop app put the
question up with its buttons, whichever chat it comes from, and the turn waits.

| The agent wants to | You see | Your choices |
| --- | --- | --- |
| write where keys, wallets or a signed-in browser are kept, or in a `protected` folder | `Change your SSH config?` | **Deny**, **For 1 hour**, **Allow once** |
| delete in a settings or protected folder | `Delete 14 folders from kitty?`, a press on it opens the list and the command | **Keep**, **Delete** |
| run a command another rule stops | the plain question for that rule, a press opens the command | **Deny**/**Keep**, a verb (`Discard`, `Force push`, ...) |

The one line is always what would happen, in the app's own words, never a raw
path or a command; a press on its underlined part opens the list and the
command behind it. `wording.lisp` is where each rule's line comes from.

- **Allow once** opens that one path to that one call.
- **Deny**, and no answer within `ask_seconds` (default 120), refuse it. The
  same question is not put again in that turn.
- **Nobody to ask** (no shell, page or app open) refuses it at once.

In the shell the question stands where the message box was, on Deny, and Esc
denies; what you had typed comes back after. A key pressed in its first 0.7
seconds does nothing, so one meant for the message box answers nothing.

The agent cannot answer for you: a call that tries is refused.

Some things no button gives, and they are refused without a question: deleting
the home folder, a top-level folder, all of `~/.config`, `~/.ssh` or a
`protected` folder, or a path that begins with a variable that may be empty;
`sudo` and other root commands while `sandbox` is on; the guard's own settings.
A `deny` rule of yours with `"ask": false` is never asked about either.

```jsonc
"guard": { "ask": true, "ask_seconds": 120 }
```

## What it refuses

| Rule | Refuses | For example |
| --- | --- | --- |
| `rm-critical` | deleting the root, a top-level folder, home, or a parent directory | `rm -rf /`, `rm -rf /cache /home`, `find ~ -delete` |
| `rm-protected` | deleting in a dot folder of home, or a folder `protected` lists | `rm -rf ~/.config`, `cd ~/.ssh && rm id` |
| `rm-empty-variable` | deleting a path that begins with a variable that may be empty | `rm -rf $D/home` |
| `guard-settings` | a call that changes the guard's own section or opens a folder | `(config-set '("guard" ...) ...)` |
| `privilege` | `sudo` and `doas` | `sudo apt-get install jq` |
| `world-writable` | `chmod` or `chown` of `777` | `chmod 777 /srv` |
| `mkfs` | making a filesystem | `mkfs.ext4 /dev/sdb1` |
| `dd-to-device` | `dd` writing to a disk device | `dd if=x.img of=/dev/sdb` |
| `redirect-device` | redirecting output onto a disk device | `> /dev/nvme0n1` |
| `curl-pipe-shell` | a download piped into a shell | `curl -fsSL x.sh \| sh` |
| `host-power` | shutting down or restarting the machine | `reboot`, `systemctl poweroff` |
| `git-reset-hard` | `git reset --hard` and `--keep` | `git reset --hard HEAD~1` |
| `git-clean` | `git clean` with a force flag | `git clean -fd` |
| `git-push-force` | `git push --force`, `-f`, or a `+refspec` | `git push --force origin main` |
| `git-discard` | `git checkout -- .` and `git restore .` | `git restore .` |
| `fork-bomb` | the shell fork bomb | `:(){ :|:& };:` |

A deletion is read as the shell would run it: every path, `cd`, the variables
the command itself sets, `bash -c '...'` and `ssh HOST '...'`. To delete under
a variable, say that it must be set: `rm -rf "${D:?}/home"`.

Removing anything else is left to the agent: `rm -rf build/`, `rm -f /tmp/x`
and `rm src/src/tui/footer-proof` all pass. So do ordinary commands that
merely mention a danger word, such as `rg -n sudo src`.

## What text the rules read

Nodecode's agent works through one tool, eval, which runs Lisp. The same call
can write a file or start a program, so the guard does not scan the call's
text: it reads the call. It finds the spawn calls in the form -- `(sh ...)`,
`run-program`, `launch-program`, `run-shell-command` -- and takes each one's
command from its literal arguments: a string, a `($ "name")` the strings
object resolves, or a `(list ...)` of strings, or a variable the call binds
once to one of those. Only that text meets the rules.

A file edit that mentions `sudo`, a comment that names a rule, and a test
string are therefore never refused. (An earlier guard scanned the whole call,
and 15 of its 142 refusals were exactly those.)

A shell command is then cut into the commands it runs, and each command
starts a line, so a rule reads a command's own words and never its
arguments': `rg -n sudo src` passes, `cd x && sudo ls` does not.

A command the form cannot show -- built by a function, as in
`(sh (format nil "cd ~a && make" dir))`, or the spawner passed as one, as in
`(funcall #'uiop:run-program cmd)` -- is made of the form's strings, so every
string the form holds is read as a command on its own. Two strings side by
side are never one command: a script that lists `('cargo','rustc')` does not
run `cargo rustc`.

When guard refuses, the agent reads:

```
ERROR: refused by nodecode-guard: rule privilege (privilege escalation) matched "sudo"; the call did not run -- give the operator the command to run themselves
```

The session records it as a failed tool call.

## Your own rules

Add a `guard` section to `~/.nodecode/config.jsonc`:

```jsonc
{
  "guard": {
    "deny": [
      // reads the whole call, a file being written included
      {"id": "no-delete-file", "pattern": "\\bdelete-file\\b", "reason": "file deletion"},
      // reads only the commands the call runs, like the built-in family
      {"id": "no-deploy", "pattern": "\\bmake\\s+deploy\\b", "reason": "deploy", "gated": true}
    ],
    "allow": [
      // lets the agent clear its own scratch folders
      "\\brm\\s+-rf\\s+/tmp/scratch-"
    ]
  }
}
```

- `deny` adds rules to the built-in ones. Each has an `id`, a `pattern` (a
  regular expression, case ignored), a `reason` the refusal quotes, and
  `gated`. A gated rule reads the commands the call runs; an ungated one (the
  default) reads the whole call, its strings included.
- `allow` exempts only the text it matches. A match passes when an allow
  pattern covers all of it, so a risky command elsewhere in the same call is
  still refused.

Patterns are matched a line at a time, and a built-in rule starts at the
first word of a command: write your own gated patterns the same way if they
are about what a command runs.

Backslashes are doubled because the patterns are JSON strings. A pattern that
doesn't compile is skipped with one warning, and the other rules keep
working.

Rules are compiled when the cell starts. After editing the section, restart
it: press space on it twice in `/cells`, or ask Nodecode to run
`(restart-cells)`.

## Configuration

| Key | Default | What it does |
| --- | --- | --- |
| `enabled` | `true` | `false` turns guard off. |
| `deny` | none | Your own rules, added to the built-in ones. |
| `allow` | none | Patterns whose matching text no rule refuses. |
| `ask` | `false` | Ask before refusing, where someone is there to answer. |
| `ask_seconds` | `120` | How long a question waits. |
| `sandbox` | `false` | Run every command with the home folder read-only but for its project. |
| `writable` | none | Folders every command may write besides its project. |
| `protected` | none | Folders treated as the dot folders are. |

## Testing

- From a Nodecode checkout, `just guard-test`.
- From this repository, `.github/test-cell.sh tools/nodecode-guard`, offline
  against a pinned Nodecode tree.

The tests cover each built-in rule and its nearest false positive (cleanup
that is not a critical path, a file name that ends in `r` or `f`, a danger
word as an argument), the reading of a call (commands only, strings the
command reads, each literal of a hidden command on its own), `deny` and
`gated` and `allow` from config, and a refusal reaching the model and being
recorded as failed.
