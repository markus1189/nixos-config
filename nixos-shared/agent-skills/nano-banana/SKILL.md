---
name: nano-banana
description: "Generates images from text prompts, and edits or combines existing images (input files via -i), using Google's Nano Banana models (Nano Banana 3, plus Nano Banana 2 / Pro) via OpenRouter. Use when the user asks to generate, create, or make an image/picture from a text description, to edit or restyle a photo or image (\"edit this photo\"), to combine or blend several images, or mentions Nano Banana."
---

# nano-banana

Generates or edits an image from a text prompt (and optional input images) and saves it. Streams reasoning and progress to stderr so the user gets feedback during the ~10-60s generation.

## Usage

Invoke the wrapper script with the user's prompt:

```bash
./scripts/nano-banana.sh "<prompt>"
```

The script handles the API key (`pass api/openrouter/image-editing`), SSE streaming, and saving. It writes to `stuff-today --default` (else `$TMPDIR`) unless `-o` is given; never the cwd. After it returns, the last stdout line is `Saved: <path> (model: <id>)` — read the path with the Read tool to display the image to the user.

## Model selection

- **Default (`3`)** — Nano Banana 3 (`google/gemini-nano-banana-3`, Dec 2026). Use for everything: newest and cheapest. Measured cost per image 2026-12: 1K $0.035 (flash $0.067, pro $0.137), 4K $0.115 (flash $0.151), 8K $0.34.
- **`-m flash`** — Nano Banana 2 (Gemini 3.1 Flash Image). Fallback when `3` errors.
- **`-m pro`** — Nano Banana Pro (Gemini 3 Pro Image). Only when the user asks for it by name.

## Output controls

- `-a, --aspect` — `1:1`, `2:3`, `3:2`, `3:4`, `4:3`, `4:5`, `5:4`, `9:16`, `16:9`, `21:9`. `3` and flash add `1:4`, `4:1`, `1:8`, `8:1`.
- `-s, --size` — `1K` (default), `2K`, `4K` (not pro: OpenRouter refuses it). `3` adds `8K` (measured 9344×7008 at 4:3); flash adds `0.5K`, but that fails through OpenRouter as of 2026-12 (its provider wants `512`, which OpenRouter refuses).
- `-i, --image FILE` — input image for editing/blending; repeatable. Pro accepts up to 5 (identity preservation across subjects). An edit redraws the whole image (no mask): parts the prompt didn't mention can change too, so name what must stay. `3` answers JPEG even for `-o x.png` (the script warns and keeps the bytes): pin `.jpg`.

- `--svg` — asks for SVG and saves the `<svg>` element from the reply text as `.svg`. Verified 2026-12 on `3`: hand-written flat vector code (polygons, named `<g>` groups, comments) that renders cleanly; no embedded raster.
- Transparent background: say so in the prompt (`on a transparent background`); `3` then answers a PNG with real alpha. No flag needed.

The script validates aspect/size against the chosen model and rejects unsupported combos before hitting the API.

## Common invocations

```bash
./scripts/nano-banana.sh "a red panda eating ramen"
./scripts/nano-banana.sh -a 16:9 -s 2K "wide cinematic mountain vista"
./scripts/nano-banana.sh -s 4K -o product.jpg "studio shot of a wireless mouse"
./scripts/nano-banana.sh -i photo.jpg "make it look like a watercolor painting"
./scripts/nano-banana.sh -i a.jpg -i b.jpg -i c.jpg "blend these three subjects into a group portrait"
./scripts/nano-banana.sh --svg -o logo.svg "flat minimalist fox logo"
./scripts/nano-banana.sh --no-stream "..."   # quieter, no SSE
```

## Crafting prompts

For non-trivial generations (text in images, multi-image composition, photorealism, brand work), read [references/prompting.md](references/prompting.md) before writing the prompt.

## Failure modes

- `pass api/openrouter/image-editing returned empty` — entry missing in the user's password store.
- `API error: ...` — surfaced from OpenRouter (rate limit, model unavailable, content policy). Report it verbatim.
- `"code": 402` in the error or response body — the OpenRouter balance is too low, and nothing was generated. The user has to top up; don't retry. OpenRouter can refuse while the balance still covers the per-image cost, so run one image before a batch.
- `No image returned` without an error body — model produced text only (e.g. refused). Show the response if helpful.

**Script Execution:** Invoke scripts by absolute path, resolving `./scripts/` against this SKILL.md's directory. All scripts use Nix shebangs so no manual dependency installation is required.
