# nodecode-tinypng

A Nodecode cell that makes image files smaller with [TinyPNG](https://tinypng.com): the agent compresses, resizes and converts PNG, JPEG, WebP, AVIF, JPEG XL and HEIC files while it works on your project.

Written for Nodecode from [Tinify's public API reference](https://tinypng.com/developers/reference); no Tinify code is in here. MIT licensed.

## Get it

Tell the agent "add the tinypng cell", or run `nodecode add nc://tinypng`.

## Set it up

Get a free API key at [tinypng.com/developers](https://tinypng.com/developers) and put it in the environment variable `TINIFY_API_KEY`. `/tinypng` checks the key and shows how many compressions it has made this month.

## Use it

Ask in words:

- "Compress every image in public/img."
- "Make hero.png 1600 pixels wide and save it as WebP."
- "Turn these photos into 400x400 thumbnails."

```
hero.png: 1.8 MB -> 94.2 KB (-95%), 1600x900, saved as hero.webp
compressions this month: 14
```

## What it does with your files

- **The original stays.** `hero.png` becomes `hero.min.png` beside it, or `hero.webp` when converted. Only when you ask to overwrite does the result take the original's place, and the detail lost does not come back.
- **A result that is not smaller is not written**, unless you asked for another size or type.
- **Only images are sent.** A file goes to tinify.com only when its own first bytes are those of an image TinyPNG takes, whatever it is called. SVG and GIF are not taken.
- **Metadata is dropped** unless you ask to keep the copyright, the creation date or the location.

Images are uploaded to tinify.com, which keeps each result for 8 hours.

## The tool

`tinypng_compress`:

| Argument | What it does |
| --- | --- |
| `paths` | The image files, absolute or relative to the session's folder. |
| `overwrite` | Write over the original, or over a result that is there already. |
| `convert` | `png`, `jpeg`, `webp`, `avif` or `jxl`. |
| `resize` | `scale` (a `width` or a `height`), `fit`, `cover` or `thumb` (both). Never enlarges. |
| `background` | `white`, `black` or `#rrggbb` behind transparency, needed for a transparent image to become a JPEG. |
| `preserve` | `copyright`, `creation`, `location`. |

Each image counts as one compression of the key's month, and as one more when it is resized or converted. The first 500 a month are free.

## Settings

The `tinypng` section of `~/.nodecode/config.jsonc` (see [`config.example.jsonc`](config.example.jsonc)):

| Setting | Default | Meaning |
| --- | --- | --- |
| `api_key_env` | `TINIFY_API_KEY` | The environment variable holding the key. |
| `api_key` | none | A key written in the config instead; the environment variable wins. |
| `timeout` | `120` | One upload's or download's ceiling, in seconds. |
| `max_images` | `20` | The most images one call sends. |
| `max_mb` | `50` | The largest file sent, in MB. |
| `base_url` | `https://api.tinify.com` | Where the API answers: `https://`, or `http://` on this machine. |

The key rides the `Authorization` header only, goes to `base_url`'s host and no other, and is scrubbed from every answer.

## Tests

`test/cell-test.lisp` runs offline against a stubbed API:

```
.github/test-cell.sh tools/nodecode-tinypng
```
