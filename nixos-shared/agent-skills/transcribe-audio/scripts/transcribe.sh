#!/usr/bin/env nix
#! nix shell nixpkgs#bash nixpkgs#curl nixpkgs#jq nixpkgs#coreutils nixpkgs#ffmpeg nixpkgs#perl --command bash
# shellcheck shell=bash
set -euo pipefail

# Transcribe audio files using Gemini 4 Carbon via OpenRouter, falling back to Requesty EU
# Usage: transcribe.sh [-o OUTPUT.md] [--via requesty|openrouter] [--model SLUG] <audio-file> [prompt]
#
# Long recordings (> CHUNK_THRESHOLD_SEC) are automatically split into chunks,
# transcribed in parallel, and reassembled. For chunked recordings the script
# emits a transcript ONLY (no summary) ending in a marker comment — the invoking
# agent is expected to read it and write one merged summary itself.

readonly SCRIPT_NAME="$(basename "$0")"

# --- Tunables -----------------------------------------------------------------
readonly CHUNK_THRESHOLD_SEC=$((45 * 60)) # recordings longer than this get chunked
readonly CHUNK_LEN_SEC=$((45 * 60))       # target length per chunk (~45 min)
readonly CUT_WINDOW_SEC=60                 # move each cut to the nearest pause within this
readonly MAX_PARALLEL=2                    # concurrent chunk transcriptions
readonly MAX_ATTEMPTS=3                     # curl attempts per request
readonly RETRY_BASE_SLEEP=4                 # backoff base: 4s, 8s, 16s
readonly CURL_MAX_TIME=600                  # per-request timeout (s)
# OpenRouter refuses a request (402) whose max_tokens the balance can't cover, so
# ask for what the clip can need. Transcripts came to at most 8 tokens per
# second of audio (26 recordings up to 2026-12, argon and 3.6-flash).
readonly OUT_TOKENS_PER_SEC=12
readonly OUT_TOKENS_BASE=4000               # summary and reasoning
readonly OUT_TOKENS_MAX=60000               # retry after a cut-off, and unknown length
readonly CHUNK_MARKER='<!-- chunked transcript: no summary included; the agent should read this and append a single merged "## Summary" -->'

# Cheaper models lose the speakers: 3.6/3.8-flash collapsed the turns into a few
# long unlabelled blocks in 3 of 5 runs on a 23-min meeting; helium (a third of
# the cost) left "Speaker N" labels in 2 of 3 runs on a 4-person meeting where
# carbon named everyone in 3 of 3 (2026-12). Requesty EU has no helium.
readonly REQUESTY_MODEL="vertex/gemini-4-carbon@eu"
readonly OPENROUTER_MODEL="google/gemini-4-carbon"
# Requesty drops an input_audio part without an error and the model then
# invents a transcript (a 4 s clip came back as 4 min about Madrid and Tokyo).
# Expected prompt tokens: the prompt text (default prompt: 4.0 chars per token,
# /4.5 is the floor) plus the audio (~26 tokens/s measured on espeak
# speech, 2026-12); a response under that floor never saw the audio.
readonly MIN_AUDIO_TOKENS_PER_SEC=15

# Default prompt: transcript + summary, used for short (single-shot) files.
readonly DEFAULT_PROMPT='You are an expert audio transcriber. Transcribe the provided audio accurately and provide a useful summary.

## Transcript

Provide a verbatim transcript:
- For multi-speaker content: label EVERY turn on its own line as "**Speaker N:**" (or the real first name of that speaker if they introduce themselves or are addressed by name — reuse that label consistently for the same voice from then on), immediately followed by a [MM:SS] timestamp, then the text of that turn. Example: "**Speaker 2:** [03:12] Text...". Do not fall back to unlabeled prose for busy/overlapping multi-speaker audio — every turn gets its own labeled line even if short.
- For single-speaker content (voice notes, lectures), skip speaker labels but still include [MM:SS] timestamps at natural breaks (every 1-2 minutes or at topic changes)
- Never include reasoning/meta/XML-like tags in the output (e.g. <thought>, <m>, <laughter>). For laughter or other notable non-verbal sounds, note it briefly inline in plain brackets like [laughs], nothing else

## Summary

After the transcript, provide a structured summary:

### Key Points
- Main topics, ideas, or information covered

### Action Items (if any)
- [ ] Specific actions mentioned or implied

### Questions/Follow-ups (if any)
- Unresolved questions or items needing attention

Adapt the summary structure to the content type (meeting, interview, voice note, lecture, podcast, etc.)'

# Transcript-only prompt: used per chunk on the long path. No summary — the
# agent assembles one unified summary across all parts afterwards.
readonly CHUNK_PROMPT='You are an expert audio transcriber. Transcribe the provided audio accurately.

## Transcript

Provide a verbatim transcript:
- For multi-speaker content: label EVERY turn on its own line as "**Speaker N:**" (or the real first name of that speaker if they introduce themselves or are addressed by name — reuse that label consistently for the same voice from then on), immediately followed by a [MM:SS] timestamp (relative to the start of THIS clip), then the text of that turn. Example: "**Speaker 2:** [03:12] Text...". Do not fall back to unlabeled prose for busy/overlapping multi-speaker audio — every turn gets its own labeled line even if short.
- For single-speaker content (voice notes, lectures), skip speaker labels but still include [MM:SS] timestamps at natural breaks (every 1-2 minutes or at topic changes)
- Never include reasoning/meta/XML-like tags in the output (e.g. <thought>, <m>, <laughter>). For laughter or other notable non-verbal sounds, note it briefly inline in plain brackets like [laughs], nothing else

Do NOT produce a summary — transcript only. This audio is one slice of a longer
recording and may begin or end mid-sentence.'

usage() {
  cat >&2 <<EOF
Usage: $SCRIPT_NAME [-o OUTPUT.md] [-c CONTEXT] <audio-file> [prompt]

Arguments:
  audio-file    Audio or video file to transcribe: anything ffmpeg reads
                that has an audio stream (mp3, m4a, wav, mp4, mkv, mov, ...)
  prompt        Optional system prompt (default: generic transcribe + summary)

Options:
  -o OUTPUT.md  Write transcript atomically to OUTPUT.md (only on full success;
                a failed run never creates or clobbers it). Without -o the
                transcript goes to stdout.
  -c CONTEXT    Participant names, roles and terms, appended to whichever
                prompt is used, on every chunk.
  --via BACKEND openrouter or requesty only, no fallback. Default:
                OpenRouter, then Requesty EU for any request OpenRouter fails.
  --model SLUG  Another model, to compare. Slugs differ per backend, so there
                is no fallback: OpenRouter unless --via says requesty.

Examples:
  $SCRIPT_NAME meeting.mp3
  $SCRIPT_NAME meeting.mp3 -o meeting.md
  $SCRIPT_NAME call.mp3 -c "Speakers: Markus (codecentric), Uwe. Terms: REWE, BT, OC" -o call.md
  $SCRIPT_NAME interview.wav "Transcribe this interview verbatim"
  $SCRIPT_NAME podcast.mp3 "Transcribe and extract key insights" -o podcast.md

Input size is not limited: the upload is the 16 kHz mono mp3 made from it.
EOF
  exit 1
}

error_exit() {
  echo "Error: $1" >&2
  exit "${2:-1}"
}

# --- Argument parsing ---------------------------------------------------------
# Accept -o/--output anywhere; keep positional FILE [PROMPT] backward-compatible.
OUTPUT_PATH=""
CONTEXT=""
VIA=""
MODEL_OVERRIDE=""
POSITIONAL=()
while [[ $# -gt 0 ]]; do
  case "$1" in
    -h|--help) usage ;;
    -o|--output)
      [[ $# -ge 2 ]] || error_exit "-o requires an argument"
      OUTPUT_PATH="$2"; shift 2 ;;
    -o*) OUTPUT_PATH="${1#-o}"; shift ;;
    -c|--context)
      [[ $# -ge 2 ]] || error_exit "-c requires an argument"
      CONTEXT="$2"; shift 2 ;;
    --via)
      [[ $# -ge 2 ]] || error_exit "--via requires an argument"
      [[ "$2" == requesty || "$2" == openrouter ]] || error_exit "--via must be requesty or openrouter"
      VIA="$2"; shift 2 ;;
    --model)
      [[ $# -ge 2 && -n "$2" ]] || error_exit "--model requires an argument"
      MODEL_OVERRIDE="$2"; shift 2 ;;
    --) shift; while [[ $# -gt 0 ]]; do POSITIONAL+=("$1"); shift; done ;;
    -*) error_exit "Unknown option: $1" ;;
    *) POSITIONAL+=("$1"); shift ;;
  esac
done
set -- "${POSITIONAL[@]+"${POSITIONAL[@]}"}"
[[ -z "$MODEL_OVERRIDE" ]] || VIA="${VIA:-openrouter}"

[[ $# -ge 1 ]] || usage

FILE="$1"
SYSTEM_PROMPT="${2:-$DEFAULT_PROMPT}"

# Validate file exists and is readable
[[ -f "$FILE" ]] || error_exit "File not found: $FILE"
[[ -r "$FILE" ]] || error_exit "File not readable: $FILE"

# A video without sound (screen recording) otherwise fails late with ffmpeg's
# generic "downsample failed".
[[ -n "$(ffprobe -v error -select_streams a -show_entries stream=index -of csv=p=0 "$FILE" 2>/dev/null)" ]] \
  || error_exit "No audio stream in $FILE (or ffprobe cannot read it)"

# Validate -o destination directory is writable up front (before any API cost)
if [[ -n "$OUTPUT_PATH" ]]; then
  OUT_DIR="$(dirname "$OUTPUT_PATH")"
  [[ -d "$OUT_DIR" ]] || error_exit "Output directory does not exist: $OUT_DIR"
  [[ -w "$OUT_DIR" ]] || error_exit "Output directory not writable: $OUT_DIR"
fi

# Create temp directory with cleanup trap
WORK_DIR="$(mktemp -d -t transcribe.XXXXXX)" || error_exit "Failed to create temp directory"
trap 'rm -rf "$WORK_DIR"' EXIT

# Per-request usage accumulator (one compact JSON object per successful call).
# transcribe_one appends here; totals are summed after all requests finish.
readonly USAGE_FILE="$WORK_DIR/usage.jsonl"

if [[ -n "$VIA" ]]; then BACKENDS=("$VIA"); else BACKENDS=(openrouter requesty); fi

# Keys are read up front (not per chunk) so parallel chunks don't race pass/gpg.
# A backend whose key is missing is dropped; fail only if none is left.
declare -A API_KEY=()
declare -A KEY_PATH=([requesty]=api/requesty/playground [openrouter]=api/openrouter/transcribe)
for b in "${BACKENDS[@]}"; do
  if k="$(pass "${KEY_PATH[$b]}" 2>"$WORK_DIR/pass.err")" && [[ -n "$k" ]]; then
    API_KEY[$b]="$k"
  else
    echo "No key for $b (pass ${KEY_PATH[$b]}; gpg key locked? run \`pass ${KEY_PATH[$b]}\` once at the desktop, or /phone-tunnel when away): $(cat "$WORK_DIR/pass.err")" >&2
  fi
done
(( ${#API_KEY[@]} > 0 )) || error_exit "No API key available for: ${BACKENDS[*]}"

readonly BASENAME="$(basename "$FILE")"

# --- Helpers ------------------------------------------------------------------

# auth_curl <backend> [curl args...]: curl with the Authorization header fed as
# a config on stdin, so the API key never shows up in argv (ps)
auth_curl() {
  local backend="$1"; shift
  printf 'header = "Authorization: Bearer %s"\n' "${API_KEY[$backend]}" | curl -K - "$@"
}

endpoint() {
  case "$1" in
    # The org enforces EU data residency: router.requesty.ai answers 403.
    requesty) echo https://router.eu.requesty.ai/v1/chat/completions ;;
    openrouter) echo https://openrouter.ai/api/v1/chat/completions ;;
  esac
}

# curl_with_retry <backend> <payload_file> <response_out>
# Echoes the final HTTP code on success (caller inspects it). Returns non-zero
# only on exhausted retries / non-retryable transport errors.
curl_with_retry() {
  local backend="$1" payload="$2" resp="$3"
  local attempt=1 http_code curl_rc
  local errlog="$WORK_DIR/curl_err.$$.$RANDOM.log"

  while (( attempt <= MAX_ATTEMPTS )); do
    set +e
    http_code="$(auth_curl "$backend" -sS -w '%{http_code}' --max-time "$CURL_MAX_TIME" \
      -o "$resp" \
      "$(endpoint "$backend")" \
      -H "Content-Type: application/json" \
      -d @"$payload" 2>"$errlog")"
    curl_rc=$?
    set -e

    if (( curl_rc == 0 )) && [[ "$http_code" =~ ^[0-9]+$ ]]; then
      case "$http_code" in
        429|500|502|503|504)
          echo "Attempt $attempt/$MAX_ATTEMPTS: retryable HTTP $http_code" >&2 ;;
        *)
          printf '%s' "$http_code"; return 0 ;; # 200 or terminal 4xx -> hand back
      esac
    else
      # curl transport error: 28=timeout, 6/7=DNS/connect, 35/52/55/56=TLS/recv, 18=partial
      case "$curl_rc" in
        28|6|7|35|52|55|56|18)
          echo "Attempt $attempt/$MAX_ATTEMPTS: retryable curl error rc=$curl_rc" >&2
          [[ -s "$errlog" ]] && cat "$errlog" >&2 ;;
        *)
          echo "Non-retryable curl error rc=$curl_rc" >&2
          [[ -s "$errlog" ]] && cat "$errlog" >&2
          return 1 ;;
      esac
    fi

    if (( attempt < MAX_ATTEMPTS )); then
      local sleep_s=$(( RETRY_BASE_SLEEP * (1 << (attempt - 1)) ))
      echo "Backing off ${sleep_s}s..." >&2
      sleep "$sleep_s"
    fi
    ((attempt++))
  done

  echo "Exhausted $MAX_ATTEMPTS attempts" >&2
  return 1
}

# transcribe_one <audio_file> <system_prompt> <slug>
# Prints the transcript text to stdout, trying each backend in turn. Returns
# non-zero when all fail.
# <slug> namespaces temp files so parallel calls never collide.
# If <audio_file> is not already a 16k mono mp3, it is downsampled first.
transcribe_one() {
  local audio="$1" prompt="$2" slug="$3"
  [[ -n "$CONTEXT" ]] && prompt+=$'\n\nContext from the user. Use these names as speaker labels and these spellings wherever the audio supports them:\n'"$CONTEXT"
  local mp3="$audio"
  local b64="$WORK_DIR/${slug}.b64"
  local payload="$WORK_DIR/${slug}.payload.json"
  local resp="$WORK_DIR/${slug}.response.json"

  if [[ "$audio" != *.16kmono.mp3 ]]; then
    mp3="$WORK_DIR/${slug}.16kmono.mp3"
    if ! ffmpeg -y -i "$audio" -vn -ac 1 -ar 16000 -b:a 32k "$mp3" >/dev/null 2>&1; then
      echo "ffmpeg downsample failed ($slug)" >&2; return 1
    fi
  fi

  if ! base64 -w0 "$mp3" > "$b64"; then
    echo "base64 encode failed ($slug)" >&2; return 1
  fi

  local secs min_tokens max_tokens backend
  secs="$(ffprobe -v error -show_entries format=duration \
    -of default=noprint_wrappers=1:nokey=1 "$mp3" 2>/dev/null | cut -d. -f1)"
  [[ "$secs" =~ ^[0-9]+$ ]] || secs=0
  min_tokens=$(( ${#prompt} * 2 / 9 + secs * MIN_AUDIO_TOKENS_PER_SEC ))
  max_tokens=$(( OUT_TOKENS_BASE + secs * OUT_TOKENS_PER_SEC ))
  (( secs > 0 && max_tokens < OUT_TOKENS_MAX )) || max_tokens=$OUT_TOKENS_MAX

  for backend in "${BACKENDS[@]}"; do
    [[ -n "${API_KEY[$backend]:-}" ]] || continue
    if request_one "$backend" "$prompt" "$b64" "$audio" "$slug.$backend" "$min_tokens" "$max_tokens"; then
      return 0
    fi
    echo "Backend $backend failed ($slug)" >&2
  done
  return 1
}

# request_one <backend> <system_prompt> <b64_file> <audio_name> <slug> <min_prompt_tokens> <max_tokens>
request_one() {
  local backend="$1" prompt="$2" b64="$3" audio="$4" slug="$5" min_tokens="$6" max_tokens="$7"
  local payload="$WORK_DIR/${slug}.payload.json"
  local resp="$WORK_DIR/${slug}.response.json"
  local model
  if [[ "$backend" == requesty ]]; then model="$REQUESTY_MODEL"; else model="$OPENROUTER_MODEL"; fi
  model="${MODEL_OVERRIDE:-$model}"

  if ! jq -n \
    --arg backend "$backend" \
    --arg model "$model" \
    --arg system "$prompt" \
    --argjson max_tokens "$max_tokens" \
    --arg fmt "mp3" \
    --rawfile audio "$b64" \
    --arg fname "$(basename "$audio")" \
    '{
      model: $model,
      messages: [
        {role: "system", content: $system},
        {role: "user", content: [
          (if $backend == "requesty"
           then {type: "file", file: {filename: $fname, file_data: ("data:audio/mpeg;base64," + $audio)}}
           else {type: "input_audio", input_audio: {data: $audio, format: $fmt}} end),
          {type: "text", text: ("Please process this audio file: " + $fname)}
        ]}
      ],
      max_tokens: $max_tokens
    } + (if $backend == "requesty"
         then {reasoning_effort: "low"}
         else {reasoning: {effort: "low"}, provider: {zdr: true}, usage: {include: true}} end)
    ' > "$payload"; then
    echo "jq payload build failed ($slug)" >&2; return 1
  fi
  # NOTE: gemini-3.x-flash forces reasoning ("cannot be disabled"). Left at
  # default effort it burns the whole output budget thinking and returns empty
  # content, so we pin effort=low — it (and 4-carbon) emits the transcript with
  # ~0 reasoning.
  # zdr: only Gemini's Vertex endpoints are zero-data-retention; unpinned,
  # OpenRouter also routes to AI Studio (1 of 6 runs did). Requesty has no
  # per-request equivalent; the @eu Vertex slug pins the endpoint instead.

  # Request loop. curl_with_retry already handles transport/5xx retries; this
  # outer loop additionally retries a 200-with-empty-content response, which
  # gemini-3.x-flash occasionally returns (it burns the budget on reasoning).
  # An empty 200 is transient, so retrying usually recovers it.
  local attempt=1 http_code err_msg text
  while (( attempt <= MAX_ATTEMPTS )); do
    http_code="$(curl_with_retry "$backend" "$payload" "$resp")" || return 1

    if [[ "$http_code" -ne 200 ]]; then
      echo "API returned HTTP $http_code ($slug):" >&2
      jq . "$resp" >&2 2>/dev/null || cat "$resp" >&2
      return 1 # terminal (e.g. 4xx) — curl_with_retry already exhausted 5xx
    fi

    err_msg="$(jq -r '.error.message // empty' "$resp")"
    [[ -n "$err_msg" ]] && { echo "API error ($slug): $err_msg" >&2; return 1; }

    if [[ "$(jq -r '.choices[0].finish_reason // empty' "$resp")" == length ]]; then
      echo "Output cut off at $max_tokens tokens ($slug)" >&2
      (( max_tokens < OUT_TOKENS_MAX )) || return 1
      max_tokens=$OUT_TOKENS_MAX
      jq --argjson m "$max_tokens" '.max_tokens = $m' "$payload" > "$payload.full" \
        && mv "$payload.full" "$payload" || return 1
      continue
    fi

    text="$(jq -r '.choices[0].message.content // empty' "$resp")"
    if [[ -n "$text" ]]; then
      # Checked only on non-empty content: Requesty's empty-choices 200s also
      # report 0 tokens and belong to the retry below.
      local got_tokens
      got_tokens="$(jq -r '.usage.prompt_tokens // 0' "$resp")"
      if (( got_tokens < min_tokens )); then
        echo "Only $got_tokens prompt tokens, expected >= $min_tokens: audio was dropped ($slug)" >&2
        return 1
      fi
      # Record usage/cost for this call (usage.include=true yields .usage.cost in
      # credits = USD). Single small line append is atomic enough for the parallel
      # chunk path. Best-effort: never fail the transcription over accounting.
      jq -c --arg m "$model" '(.usage // {}) + {model: $m}' "$resp" >> "$USAGE_FILE" 2>/dev/null || true
      printf '%s' "$text"; return 0
    fi

    echo "Empty transcript on 200 ($slug), attempt $attempt/$MAX_ATTEMPTS" >&2
    if (( attempt < MAX_ATTEMPTS )); then
      sleep $(( RETRY_BASE_SLEEP * (1 << (attempt - 1)) ))
    fi
    ((attempt++))
  done

  echo "Empty transcript from API after $MAX_ATTEMPTS attempts ($slug). Last response:" >&2
  jq . "$resp" >&2 2>/dev/null || cat "$resp" >&2
  return 1
}

fmt_hms() { printf '%d:%02d:%02d' $(( $1 / 3600 )) $(( $1 % 3600 / 60 )) $(( $1 % 60 )); }

# The model timestamps each chunk from 0; shift [MM:SS] / [H:MM:SS] by the
# chunk's offset so every part reads in recording time.
to_absolute() {
  perl -pe 'BEGIN { $o = shift } s{\[(?:(\d+):)?(\d+):(\d\d)\]}{
    my $t = $o + ($1 // 0) * 3600 + $2 * 60 + $3;
    sprintf "[%d:%02d:%02d]", $t / 3600, $t % 3600 / 60, $t % 60 }ge' "$1"
}

# --- Probe duration -----------------------------------------------------------
echo "--- Transcribing: $BASENAME ---" >&2
DURATION_SEC="$(ffprobe -v error -show_entries format=duration \
  -of default=noprint_wrappers=1:nokey=1 "$FILE" 2>/dev/null | cut -d. -f1)"
[[ "$DURATION_SEC" =~ ^[0-9]+$ ]] || DURATION_SEC=0 # probe failed -> simple path

# --- Transcribe ---------------------------------------------------------------
if (( DURATION_SEC <= CHUNK_THRESHOLD_SEC )); then
  # Simple path: single request, model returns transcript + summary (or whatever
  # the custom prompt asks for). Identical behavior to the original script.
  echo "Single-pass transcription (duration ${DURATION_SEC}s)..." >&2
  TRANSCRIPT="$(transcribe_one "$FILE" "$SYSTEM_PROMPT" "main")" \
    || error_exit "Transcription failed"
else
  # Long path: downsample once, segment, transcribe chunks in parallel.
  echo "Long recording (${DURATION_SEC}s) — chunking into ~$((CHUNK_LEN_SEC / 60))min pieces..." >&2

  FULL_MP3="$WORK_DIR/full.16kmono.mp3"
  ffmpeg -y -i "$FILE" -vn -ac 1 -ar 16000 -b:a 32k "$FULL_MP3" >/dev/null 2>&1 \
    || error_exit "Failed to downsample audio (ffmpeg)"

  # Cut in a pause, not mid-word: chunks have no overlap, so a word straddling a
  # fixed cut is lost or guessed. A cut at a pause's midpoint loses nothing; no
  # pause within the window -> fixed cut.
  CUTS="$(ffmpeg -i "$FULL_MP3" -af silencedetect=noise=-30dB:d=0.4 -f null - 2>&1 \
    | perl -ne '
        BEGIN { ($len, $win, $dur) = @ARGV; @ARGV = () }
        $s = $1 if /silence_start: ([\d.]+)/;
        push @mid, ($s + $1) / 2 if defined $s && /silence_end: ([\d.]+)/;
        END {
          for ($t = $len; $t < $dur - 60; $t += $len) {
            ($best) = sort { abs($a - $t) <=> abs($b - $t) } grep { abs($_ - $t) <= $win } @mid;
            $cut = $best // $t;
            # The loop guard tests the nominal cut; a pause can pull the real
            # one past it and leave a tail under 60s.
            last if $dur - $cut < 60;
            push @c, sprintf "%.2f", $cut;
          }
          print join ",", @c;
        }' "$CHUNK_LEN_SEC" "$CUT_WINDOW_SEC" "$DURATION_SEC")"
  IFS=, read -r -a OFFSETS <<< "0${CUTS:+,$CUTS}"
  echo "Cuts at: ${CUTS:-none (a last chunk under 60s is folded into the previous one)}" >&2

  # -c copy is safe: source is the CBR mp3 we just produced; cuts land on frame
  # boundaries (26 ms). Chunk filenames carry the .16kmono.mp3 suffix so
  # transcribe_one skips re-downsampling them.
  if [[ -n "$CUTS" ]]; then
    ffmpeg -y -i "$FULL_MP3" -f segment -segment_times "$CUTS" \
      -c copy "$WORK_DIR/chunk_%03d.16kmono.mp3" >/dev/null 2>&1 \
      || error_exit "Failed to segment audio (ffmpeg)"
  else
    mv "$FULL_MP3" "$WORK_DIR/chunk_000.16kmono.mp3"
  fi

  mapfile -t CHUNKS < <(printf '%s\n' "$WORK_DIR"/chunk_*.16kmono.mp3 | sort)
  NUM_CHUNKS=${#CHUNKS[@]}
  (( NUM_CHUNKS > 0 )) || error_exit "Segmentation produced no chunks"
  echo "Transcribing $NUM_CHUNKS chunks (parallelism $MAX_PARALLEL)..." >&2

  # When the default prompt is in use, chunks get the transcript-only prompt and
  # the agent writes the merged summary. A custom prompt is passed through as-is.
  CHUNK_SYS="$SYSTEM_PROMPT"
  IS_DEFAULT=0
  if [[ "$SYSTEM_PROMPT" == "$DEFAULT_PROMPT" ]]; then
    CHUNK_SYS="$CHUNK_PROMPT"; IS_DEFAULT=1
  fi

  declare -a PART_FILES=()
  running=0
  for i in "${!CHUNKS[@]}"; do
    idx="$(printf '%03d' "$i")"
    out="$WORK_DIR/part_${idx}.txt"
    PART_FILES+=("$out")
    part_num=$(( i + 1 ))
    offset="${OFFSETS[$i]%.*}"
    {
      if body="$(transcribe_one "${CHUNKS[$i]}" "$CHUNK_SYS" "chunk${idx}")"; then
        { printf '## Part %d — starts at %s\n\n' "$part_num" "$(fmt_hms "$offset")"
          printf '%s\n' "$body" | to_absolute "$offset"; } > "$out"
      else
        printf '__CHUNK_FAILED__%d\n' "$part_num" > "$out"
      fi
    } &
    if (( ++running >= MAX_PARALLEL )); then wait -n; ((running--)); fi
  done
  wait

  # Fail closed: if any chunk failed after retries, produce no output.
  for f in "${PART_FILES[@]}"; do
    if [[ "$(head -c 16 "$f" 2>/dev/null)" == "__CHUNK_FAILED__"* ]]; then
      error_exit "One or more chunks failed to transcribe; aborting (no output written)"
    fi
  done

  TRANSCRIPT="$(cat "${PART_FILES[@]}")"
  if (( IS_DEFAULT )); then
    TRANSCRIPT="${TRANSCRIPT}"$'\n\n'"${CHUNK_MARKER}"
  fi
fi

# --- Usage / cost -------------------------------------------------------------
# Sum usage across all requests (one line per chunk on the long path). cost is
# USD on both backends (OpenRouter credits are 1:1). Reported to stderr always, and stamped
# into the output as an invisible HTML comment so it travels with the transcript.
# Caveat: only successful 200s are counted; cost of retried empty-content 200s
# (rare) is not included, so this is a slight under-count in that case.
USAGE_FOOTER=""
if [[ -s "$USAGE_FILE" ]]; then
  read -r U_PROMPT U_COMPLETION U_COST MODEL < <(
    jq -rs '(reduce .[] as $u ([0,0,0];
      [ .[0] + ($u.prompt_tokens // 0),
        .[1] + ($u.completion_tokens // 0),
        .[2] + ($u.cost // 0) ])) as $t
      | "\($t[0]) \($t[1]) \($t[2]) \(map(.model) | unique | join(","))"' "$USAGE_FILE"
  )
  printf -- '--- Usage: %s prompt + %s completion tokens, cost $%.4f (%s) ---\n' \
    "$U_PROMPT" "$U_COMPLETION" "$U_COST" "$MODEL" >&2
  USAGE_FOOTER="$(printf '<!-- transcribe usage: model=%s prompt_tokens=%s completion_tokens=%s cost_usd=%.6f -->' \
    "$MODEL" "$U_PROMPT" "$U_COMPLETION" "$U_COST")"
fi
if [[ -n "$USAGE_FOOTER" ]]; then
  TRANSCRIPT="${TRANSCRIPT}"$'\n\n'"${USAGE_FOOTER}"
fi

# --- Emit ---------------------------------------------------------------------
if [[ -n "$OUTPUT_PATH" ]]; then
  # Atomic: stage in the destination dir so mv is a same-fs rename, and only
  # replace the destination on full success. A failure above already exited
  # without touching OUTPUT_PATH.
  stage="$(mktemp "$OUT_DIR/.transcribe.XXXXXX")" || error_exit "Failed to stage output near destination"
  chmod 644 "$stage" 2>/dev/null || true # mktemp makes 0600; match normal .md perms
  printf '%s\n' "$TRANSCRIPT" > "$stage" || { rm -f "$stage"; error_exit "Failed to write staged output"; }
  mv -f "$stage" "$OUTPUT_PATH" || { rm -f "$stage"; error_exit "Failed to move output into place"; }
  echo "Wrote $OUTPUT_PATH" >&2
else
  printf '%s\n' "$TRANSCRIPT"
fi

echo "" >&2
echo "--- Done: $BASENAME ---" >&2
