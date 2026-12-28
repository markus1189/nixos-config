# Model Inventory & Update Pointers

**Purpose:** Every AI model used across this repo, with the *exact file/line* to touch when a model
releases/updates. Glance at the consumer list under each model; update all matching pointers.

**Key stores:** Two gateways — **Requesty EU** (`router.eu.requesty.ai`) for agents+vision, **OpenRouter**
for image/transcribe/emacs. Model slugs appear in **multiple independent files** — updating one is not enough.

---

## 1. Master catalogs (add/remove models here first)

| File | What it holds |
|------|---------------|
| `nixos-shared/home-manager/pi-agent/models.json` | **The canonical model catalog** — pi agent's full provider+model list. Deployed to `~/.pi/agent/models.json` with prices merged in. |
| `nixos-shared/requesty-prices/prices.json` | Requesty prices for pi and opencode, written by `update.py` from `/v1/models`; a model either uses without an entry fails eval. |
| `nixos-shared/requesty-prices/limits.json` | Requesty context/output limits for pi and opencode, same `update.py` run. |
| `nixos-shared/home-manager/pi-agent/extensions/model-shortcuts.ts` | F1–F9 keybindings → provider/modelId pairs (Requesty + fallback openrouter). |
| `laptop/home.nix` (~line 103) | **opencode** provider `requesty-cc` (`@ai-sdk/openai-compatible`, Requesty EU): a hand-picked subset of `models.json`. Vet new entries with `pi-agent/ADD_MODEL.md` (access list, tools, CAKE test). |
| `nixos-shared/home-manager/zsh/default.nix` (~line 45) | `oc` / `pi` / `pi-glados` aliases — inject `REQUESTY_API_KEY_CC` from `pass api/requesty/agent`. No model slugs. |
| `nixos-shared/packages/emacs/emacs-config.el` (~line 1550) | **gptel** model list (OpenRouter). |
| `nixos-shared/packages/scripts/gemini-vision.sh:20` | `MODEL` const for the vision script. |
| `nixos-shared/agent-skills/transcribe-audio/scripts/transcribe.sh:28` | `REQUESTY_MODEL` / `OPENROUTER_MODEL` consts for transcription. |
| `nixos-shared/agent-skills/nano-banana/scripts/nano-banana.sh`, `case "$MODEL"` | image model mapping (`3`/`flash`/`pro`). New Google image ids may not contain `image` (`gemini-nano-banana-3`): search OpenRouter by name `banana`. |
| `nixos-shared/claude/claude-code-statusline.sh:19,61` | parses bedrock model names + gateway URL. |

> **Useful commands to find every mention of a model before/after editing:**
> - `nixos-shared/requesty-prices/update.py --new` lists access-list slugs not configured yet, newest first
> - `rg -n "claude-sonnet|gemini-2.5|gpt-5.6" --ignore-case` (whole repo)
> - Slugs appear in `.nix`, `.json`, `.sh`, `.ts`, `.el`, `.md` — search all globs.

---

## 2. Model Family → Every Location

### Anthropic Claude (Requesty EU via Vertex / Bedrock / OAuth)

| Model slug used | Consumers (files) |
|-----------------|-------------------|
| `bedrock/claude-opus-5-5@eu-central-1` | `pi-agent/models.json` (requesty-anthropic), `model-shortcuts.ts` (F2), `laptop/home.nix` (opencode) — `vertex/claude-opus-5-5@eu` exists but is not on the access list (checked 2026-11) |
| `vertex/claude-sonnet-5-5@eu` | `pi-agent/models.json`, `model-shortcuts.ts` (F3), `laptop/home.nix` (opencode) — `bedrock/claude-sonnet-5-5@eu-*` exists but is not on the access list (checked 2026-11) |
| `vertex/claude-haiku-5-5@eu` | `pi-agent/models.json`, `laptop/home.nix` (opencode) — adaptive thinking verified 2026-10 |

**gptel/Emacs (OpenRouter slug style, separate):**
- `anthropic/claude-sonnet-5`, `anthropic/claude-opus-5.5`, `anthropic/claude-opus-5` + `openai/gpt-5.2`, `openai/gpt-5.1`, `openai/gpt-5-mini` → `emacs-config.el:1555-1561`.
- OpenRouter uses a dot (`claude-opus-5.5`), Requesty a dash (`claude-opus-5-5`).

### Google Gemini (Requesty EU Vertex + OpenRouter)

| Model | Consumers |
|-------|-----------|
| `vertex/gemini-3.8-flash@eu` | `pi-agent/models.json` (requesty-google), `laptop/home.nix` (opencode, vision), `gemini-vision.sh:20` (Requesty /chat) — vision + tools verified 2026-09 |
| `vertex/gemini-3.5-flash-lite@eu` | `pi-agent/models.json` (requesty-google), `laptop/home.nix` (opencode, vision) — vision + opencode tool run verified 2026-10 |
| `vertex/gemini-4-argon@eu` | `pi-agent/models.json` (requesty-google), `laptop/home.nix` (opencode, vision) — CAKE, streaming tools + `reasoning_effort`, pi and opencode two-tool runs verified 2026-10. Some prompts (e.g. "read /etc/hostname") come back HTTP 200 with empty `choices` and 0 tokens, no error. Google retired Argon on AI Studio 2026-12-15 (routes to Carbon); Vertex still lists it |
| `vertex/gemini-4-carbon@eu` | `pi-agent/models.json` (requesty-google), `laptop/home.nix` (opencode, vision) — CAKE, streaming tools + `reasoning_effort`, pi and opencode two-tool runs verified 2026-11. Audio: `transcribe.sh` fallback; Requesty drops `input_audio` parts silently (the model then invents text), a `file` part with an `audio/mpeg` data URI works, verified 2026-12 |
| `vertex/gemini-4-hydrogen@eu` | `pi-agent/models.json` (requesty-google), `laptop/home.nix` (opencode, vision) — same checks as Carbon, verified 2026-11 |
| `vertex/gemini-4-neon@eu` | `pi-agent/models.json` (requesty-google), `laptop/home.nix` (opencode, vision) — priciest Gemini 4 tier ($3.3/$16.5); router says `supports_tool_calls: null`, but CAKE, streaming tools + `reasoning_effort`, pi and opencode two-tool runs verified 2026-11 |
| `google/gemini-3.5-flash`, `google/gemini-3.1-flash-lite` | `emacs-config.el` (gptel, OpenRouter) |
| `google/gemini-nano-banana-3` | `nano-banana.sh` (default, OpenRouter) — 1K–8K, 8:1 verified 2026-12; 0.5K rejected by API |
| `google/gemini-3.1-flash-image` | `nano-banana.sh` (flash, OpenRouter) |
| `google/gemini-3-pro-image` | `nano-banana.sh` (pro, OpenRouter) — refuses 4K, measured 2026-12 |
| `google/gemini-4-carbon` | `transcribe.sh` primary (OpenRouter, `provider.zdr` → Vertex) — replaced Argon; all 4 speakers named in 3/3 runs (one via Requesty) vs `google/gemini-helium` 1/3, ~$0.80/h audio, verified 2026-12 |

### OpenAI GPT (Requesty EU via Azure)

| Model | Consumers |
|-------|-----------|
| `azure/gpt-6.3-astra@swedencentral` | `pi-agent/models.json` (requesty-openai), `laptop/home.nix` (opencode) — replaced 6.2 Astra ($8.8/$44, cheaper); CAKE, streaming tools + `reasoning_effort` low–max, pi and opencode two-tool runs verified 2026-12 |
| `azure/gpt-6.2-sol@swedencentral` | `pi-agent/models.json`, `laptop/home.nix` (opencode) — replaced 6.1 Sol; CAKE, streaming tools + `reasoning_effort`, pi and opencode two-tool runs verified 2026-11 |
| `azure/gpt-6.1-terra@swedencentral` | `pi-agent/models.json`, `laptop/home.nix` (opencode) — vision, streaming tools + `reasoning_effort` verified 2026-11 |
| `azure/gpt-6-luna@swedencentral` | `pi-agent/models.json`, `laptop/home.nix` (opencode) — no GPT-6.1/6.2 Luna on Requesty yet (checked 2026-11-18) |

**gptel/Emacs (OpenRouter):** `openai/gpt-5.2`, `gpt-5.1`, `gpt-5-mini` — `emacs-config.el:1555-1557`.

### Chinese open-weight (GLM / Kimi / DeepSeek / MiniMax / Qwen) via Requesty EU

| Model | Consumers |
|-------|-----------|
| `melious/deepseek-v4.1-flash-1214` (vision) | `pi-agent/models.json` (requesty-completions), `laptop/home.nix` (opencode); F1 default in `model-shortcuts.ts` — replaced sference 1017 (no sference 1214 route); cheapest of melious/lyceum/tensorx, 384k output; CAKE, tools + replayed reasoning on all three, 8 concurrent calls without 429, verified 2026-12 |
| `sference/glm-5.3` | `pi-agent/models.json`, `laptop/home.nix` (opencode, text-only); F4 primary |
| `sference/glm-5.3-flash` (vision) | `pi-agent/models.json`, `laptop/home.nix` (opencode); F4 cycle |
| `melious/kimi-k3.1-pro` (vision) | `pi-agent/models.json`, `laptop/home.nix` (opencode) — replaced the tensorx route ($1.95/$9.9 vs $3/$15; no sference route); CAKE, streaming tools + replayed reasoning, 8 concurrent calls without 429, pi and opencode two-tool runs verified 2026-12 |
| `tensorx/minimax-m3` (vision) | `pi-agent/models.json`, `laptop/home.nix` (opencode) |
| `tensorx/minimax-m3.1-flash` (vision) | `pi-agent/models.json`, `laptop/home.nix` (opencode) — a cheaper M3-family sibling, not M3's successor; `reasoning_effort` accepted but barely moves reasoning tokens (2026-11) |
| `tensorx/qwen3.8` (text-only), `tensorx/qwen3.8-flash-next` (vision) | `pi-agent/models.json`, `laptop/home.nix` (opencode) |
| `mistral/glm-5-4` (vision) | `pi-agent/models.json`, `laptop/home.nix` (opencode) — unlike `mistral/glm-5-2`/`5-3` this route accepts replayed `reasoning_content`; provider takes `reasoning_effort` low/high/max only (router claims medium too, 400s), so pi maps medium→high; CAKE, pi and opencode two-tool runs verified 2026-12 |
| `tensorx/qwen4-35b-a3b` (vision) | `pi-agent/models.json`, `laptop/home.nix` (opencode) — CAKE, pi and opencode two-tool runs verified 2026-12 |
| `tensorx/glm-5.3` (text-only) | `pi-agent/models.json` — alternate route, pi only |
| `tensorx/glm-5.3-flash` | `pi-agent/models.json` (**text-only**) — tools + reasoning work, but images are silently dropped (verified 2026-09; Requesty's capability flags claim no tools/reasoning, which is wrong) |

Every opencode entry above passed a two-tool-call `opencode2 run` (read + shell, reasoning replayed) and, where marked vision, the CAKE test (2026-10; K3.1 Pro and M3.1 Flash 2026-11, also in pi).

**gptel/Emacs (OpenRouter):** `deepseek/deepseek-v4-pro`, `deepseek/deepseek-v4-flash`, `mistralai/codestral-2508`, `meta-llama/llama-3.3-70b-instruct` — `emacs-config.el:1563-1568`.

### Mistral via Requesty EU

| Model | Consumers |
|-------|-----------|
| `mistral/mistral-large-4` | `pi-agent/models.json` (requesty-completions, vision) — vision, tools, streaming tool calls + `reasoning_effort` verified 2026-10; router reports `max_output_tokens: 0`, capped at 128000 |
| `mistral/mistral-5-flash`, `mistral/mistral-5-nano` (vision) | `pi-agent/models.json` (requesty-completions), `laptop/home.nix` (opencode) — unlike Large 4 these routes accept a replayed `reasoning_content`, so no `requiresThinkingAsText`; CAKE, streaming tools, `reasoning_effort` low–max, pi and opencode two-tool runs verified 2026-12. No Mistral 5 Large yet, so Large 4 stays |

Mistral wants reasoning replayed as a `ThinkChunk` in `content` ([docs](https://docs.mistral.ai/studio/conversations/reasoning.md), "Multi-turn"), but Requesty rejects that (400 `unknown unmarshal error`) and passes its own `reasoning_content` through untranslated (422 `extra_forbidden`). Applies to Large 4 only; the Mistral 5 routes accept it (2026-12). Back then: `mistral/mistral-medium-3-5` and `mistral/glm-5-2` 422 too, while azure, vertex and sference accept a replayed `reasoning_content` (checked 2026-10). Requesty documents neither field ([schema](https://docs.requesty.ai/api-reference/endpoint/chat-completions-create.md): `content` is a string), so this is a gap, not a broken contract. pi therefore replays thinking as plain text (`compat.requiresThinkingAsText`), which keeps the trace but is off-spec. opencode has no such switch and 422s after the first tool call, so the model is not in its provider block. pi's native `mistral-conversations` API is no way out: it ignores Requesty's `reasoning_content` and would silently drop all reasoning.

---

## 3. Quick "what to update when X releases"

> **Rule of thumb:** a model lives in **1–4 places**. Catalog + keybindings + (maybe) opencode or gptel.
> `models.json` is always the anchor.
>
> **Policy:** keep only the newest generation of every family (Claude, GPT, Gemini, open-weight), in both pi and opencode.
> opencode mirrors pi's newest-generation entries (one route per model).
> Prices in `models.json` come from the keyed `/v1/models` (see `ADD_MODEL.md`).

- **Claude sonnet/opus/haiku bump** → `models.json` (requesty-anthropic) + `model-shortcuts.ts` (if pinned) + `laptop/home.nix` (opencode) + `emacs-config.el` (gptel, OpenRouter slug). Watch the **rd git** `@eu`/`@europe-west1` region slug and the thinking/adaptive caveats in `laptop/home.nix` comments.
- **New Gemini tier** → `models.json` (requesty-google); if it becomes the vision/transcribe/banana workhorse, also `gemini-vision.sh`, `transcribe.sh`, `nano-banana.sh`.
- **New GPT-x** → `models.json` (requesty-openai, astra/sol/terra/luna tiers) + optionally `laptop/home.nix`.
- **New GLM/Kimi/DeepSeek/MiniMax** → `models.json` (requesty-completions) + `model-shortcuts.ts` if shortcut-bound.
- **Any OpenRouter model** (gptel/Emacs, transcribe, banana) → `emacs-config.el`, `transcribe.sh`, `nano-banana.sh` — these are *independent* of the Requesty EU catalog.

---

## 4. Auth / key pointers

| Key secret | Used by |
|-----------|---------|
| `pass api/requesty/playground` | `gemini-vision.sh`, `transcribe.sh` (fallback) |
| `pass api/requesty/agent` | `zsh/default.nix` (`oc`/`pi` aliases → `REQUESTY_API_KEY_CC`) |
| `REQUESTY_API_KEY_CC` (env) | `pi-agent/models.json`, `laptop/home.nix` (opencode) |
| `pass api/openrouter/transcribe` | `transcribe.sh` |
| `pass api/openrouter/image-editing` | `nano-banana.sh` |

---

## 5. Model-shortcut key map (pi agent) — from `model-shortcuts.ts`

| Key | Requesty primary | OpenRouter fallback |
|-----|------------------|---------------------|
| F1 | `melious/deepseek-v4.1-flash-1214` | — |
| F2 | `bedrock/claude-opus-5-5@eu-central-1` | `anthropic/claude-opus-5.5` |
| F3 | `vertex/claude-sonnet-5-5@eu` | `anthropic/claude-sonnet-5.5` |
| F4 | `sference/glm-5.3` → `sference/glm-5.3-flash` | — |
| F5–F9 | (empty) | (empty) |