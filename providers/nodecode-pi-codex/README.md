# nodecode-pi-codex

Optional credential source for the existing `nodecode-openai-codex` Cell.
Enable both Cells and select **one** Pi account by its exact key in
`~/.nodecode/config.jsonc`, for example:

```json
{
  "pi-codex": { "account": "openai-codex-2" }
}
```

Use `openai-codex` for the unnumbered entry or `openai-codex-N` for a
positive decimal suffix without leading zeros. Without a selection the
Cell adds no models. Choose a `pi-codex/` model to use that login; normal
`openai-codex/` models keep their own credentials.

The Cell reads `~/.pi/agent/auth.json` on demand. It requires a Pi OAuth
entry with `access`, `accountId` and a future `expires` in milliseconds.
It accepts only the ChatGPT Codex responses endpoint. Missing or expired
login? Renew it in Pi. There is no automatic account switch, token refresh,
helper execution or write to either application's configuration or login store.

Run `(asdf:test-system "nodecode-pi-codex")` in a fresh Lisp process with
an isolated home and both provider systems and Nodecode on the ASDF path.
The tests use synthetic credentials and start and stop both Cells.
