# nodecode-cline

A Nodecode cell for Cline's API (`api.cline.bot`). It does two things
Nodecode can't do on its own:

- It sends the `X-CLIENT-TYPE` header on the Cline lane's requests. Cline
  serves its free models only to a request that names its client. This
  cell names Nodecode, never Cline.
- It adds the models Cline serves by plan (the Pass and the free ones) to
  the lane's model list. Cline's `/models` listing leaves them out, so the
  cell reads them from Cline's public feed.

Your Cline key lives in Nodecode's shared `auth.json`, where `/connect`
writes it. This cell stores nothing.

## Install

Copy this folder into `~/.nodecode/cells/nodecode-cline/` and restart
Nodecode, or run `(restart-cells)`.

## Configure

Optional. Having the section enables the cell, and `"enabled": false`
turns it off:

```jsonc
{
  "cline": {
    "provider": "cline-pass",       // the lane a Cline key serves
    "client_type": "nodecode",      // what X-CLIENT-TYPE names
    "feed": "https://api.cline.bot/api/v1/ai/cline/recommended-models",
    "buckets": ["clinePass", "free"]
  }
}
```

See [`config.example.jsonc`](config.example.jsonc).

## Test

From this repository's root:

```sh
.github/test-cell.sh providers/nodecode-cline
```

MIT licensed.
