#!/usr/bin/env bats
# nano-banana.sh with curl and pass stubbed on PATH: no network, no keys.
# The stub saves the request body it was sent and answers with
# $FAKE_RESPONSE, so tests assert on what would reach OpenRouter.

bats_require_minimum_version 1.5.0

setup() {
    bats_load_library bats-support
    bats_load_library bats-assert

    SCRIPT="$BATS_TEST_DIRNAME/../nano-banana/scripts/nano-banana.sh"
    FIX="$BATS_TEST_DIRNAME/fixtures/nano-banana"

    STUBS="$BATS_TEST_TMPDIR/stubs"
    mkdir -p "$STUBS"
    export FAKE_BODY="$BATS_TEST_TMPDIR/body.json"
    export FAKE_ARGV="$BATS_TEST_TMPDIR/argv"
    export FAKE_RESPONSE="$BATS_TEST_TMPDIR/response"
    export TMPDIR="$BATS_TEST_TMPDIR"

    # Shebang from the real bash: no /usr/bin/env in the build sandbox.
    cat > "$STUBS/curl" <<EOF
#!$(command -v bash)
printf '%s\n' "\$@" > "\$FAKE_ARGV"
while [ \$# -gt 0 ]; do
    case "\$1" in
        -d) cp "\${2#@}" "\$FAKE_BODY"; shift 2 ;;
        *) shift ;;
    esac
done
cat "\$FAKE_RESPONSE"
EOF
    printf '#!%s\necho testkey\n' "$(command -v bash)" > "$STUBS/pass"
    chmod +x "$STUBS/curl" "$STUBS/pass"
    export PATH="$STUBS:$PATH"

    respond_image image/png
}

banana() {
    bash "$SCRIPT" "$@"
}

# respond_image MIME [sse]: a response carrying a data URL of the PNG fixture
# (the bytes stay PNG whatever MIME is claimed; the script trusts the prefix).
respond_image() {
    local url
    url="data:$1;base64,$(base64 -w0 "$FIX/input.png")"
    if [ "${2:-}" = sse ]; then
        {
            echo ': OPENROUTER PROCESSING'
            echo
            jq -cn '{choices:[{delta:{content:"here you go"}}]}' | sed 's/^/data: /'
            jq -cn --arg u "$url" '{choices:[{delta:{images:[{image_url:{url:$u}}]}}]}' | sed 's/^/data: /'
            echo 'data: [DONE]'
        } > "$FAKE_RESPONSE"
    else
        jq -n --arg u "$url" '{choices:[{message:{images:[{image_url:{url:$u}}]}}]}' > "$FAKE_RESPONSE"
    fi
}

body() { jq -r "$1" "$FAKE_BODY"; }

# --- model aliases ------------------------------------------------------------

@test "default model is Nano Banana 3" {
    run banana --no-stream "a cube"
    assert_success
    [ "$(body .model)" = google/gemini-nano-banana-3 ]
}

@test "flash and pro map to the non-preview ids" {
    banana --no-stream -m flash "a cube"
    [ "$(body .model)" = google/gemini-3.1-flash-image ]
    banana --no-stream -m pro "a cube"
    [ "$(body .model)" = google/gemini-3-pro-image ]
}

@test "a full model id passes through unchanged" {
    banana --no-stream -m google/gemini-nano-banana-2.1 "a cube"
    [ "$(body .model)" = google/gemini-nano-banana-2.1 ]
}

# --- validation: rejected before any request -----------------------------------

@test "8K is accepted for 3 and refused for pro without a request" {
    banana --no-stream -s 8K "a cube"
    [ "$(body .image_config.image_size)" = 8K ]
    rm "$FAKE_BODY"
    run banana --no-stream -m pro -s 8K "a cube"
    assert_failure
    assert_output --partial "8K is Nano Banana 3-only"
    [ ! -e "$FAKE_BODY" ]
}

@test "4K is refused for pro and accepted for 3" {
    run banana --no-stream -m pro -s 4K "a cube"
    assert_failure
    assert_output --partial "4K is not offered"
    [ ! -e "$FAKE_BODY" ]
    banana --no-stream -s 4K "a cube"
    [ "$(body .image_config.image_size)" = 4K ]
}

@test "0.5K is refused for 3 and accepted for flash" {
    run banana --no-stream -s 0.5K "a cube"
    assert_failure
    assert_output --partial "0.5K is flash-only"
    [ ! -e "$FAKE_BODY" ]
    banana --no-stream -m flash -s 0.5K "a cube"
    [ "$(body .image_config.image_size)" = 0.5K ]
}

@test "extreme aspect ratios work for 3 and flash, not pro" {
    banana --no-stream -a 8:1 "a cube"
    [ "$(body .image_config.aspect_ratio)" = 8:1 ]
    banana --no-stream -m flash -a 1:8 "a cube"
    [ "$(body .image_config.aspect_ratio)" = 1:8 ]
    rm "$FAKE_BODY"
    run banana --no-stream -m pro -a 4:1 "a cube"
    assert_failure
    assert_output --partial "needs flash or 3"
    [ ! -e "$FAKE_BODY" ]
}

@test "unknown aspect and size are refused" {
    run banana -a 7:3 "a cube"
    assert_failure
    assert_output --partial "Unknown --aspect"
    run banana -s 3K "a cube"
    assert_failure
    assert_output --partial "Unknown --size"
    [ ! -e "$FAKE_BODY" ]
}

@test "pro refuses more than 5 input images" {
    run banana -m pro -i "$FIX/input.png" -i "$FIX/input.png" -i "$FIX/input.png" \
        -i "$FIX/input.png" -i "$FIX/input.png" -i "$FIX/input.png" "a cube"
    assert_failure
    assert_output --partial "at most 5"
}

@test "an unreadable input image is refused" {
    run banana -i "$BATS_TEST_TMPDIR/missing.png" "a cube"
    assert_failure
    assert_output --partial "not readable"
}

@test "an unquoted multi-word prompt is refused" {
    run banana a red cube
    assert_failure
    assert_output --partial "Expected one prompt argument, got 3"
}

# --- request body -----------------------------------------------------------------

@test "image_config is omitted when no aspect or size is given" {
    banana --no-stream "a cube"
    [ "$(body 'has("image_config")')" = false ]
    [ "$(body .stream)" = false ]
    [ "$(body '.messages[0].content[0].text')" = "a cube" ]
}

@test "input images travel as data URLs with their MIME type" {
    banana --no-stream -i "$FIX/input.png" "edit"
    run body '.messages[0].content[1].image_url.url'
    assert_output --regexp '^data:image/png;base64,iVBOR'
}

@test "the API key stays out of curl's argv" {
    banana --no-stream "a cube"
    run grep -c testkey "$FAKE_ARGV"
    assert_output 0
}

# --- saving -------------------------------------------------------------------------

@test "a PNG answer is decoded to the output path" {
    run banana --no-stream -o "$BATS_TEST_TMPDIR/out.png" "a cube"
    assert_success
    assert_output --partial "Saved: $BATS_TEST_TMPDIR/out.png"
    cmp "$FIX/input.png" "$BATS_TEST_TMPDIR/out.png"
}

@test "a JPEG answer gets a .jpg default name" {
    respond_image image/jpeg
    run banana --no-stream "a cube"
    assert_success
    assert_output --regexp "Saved: $BATS_TEST_TMPDIR/nano-banana-[0-9-]+\.jpg"
}

@test "a pinned path with the wrong extension warns and keeps the bytes" {
    respond_image image/jpeg
    run banana --no-stream -o "$BATS_TEST_TMPDIR/x.png" "a cube"
    assert_success
    assert_output --partial "warning: response is image/jpeg"
    [ -s "$BATS_TEST_TMPDIR/x.png" ]
}

# --- errors and streaming -----------------------------------------------------------

@test "a non-stream API error fails with the error shown" {
    echo '{"error":{"message":"insufficient credits","code":402}}' > "$FAKE_RESPONSE"
    run banana --no-stream "a cube"
    assert_failure
    assert_output --partial "insufficient credits"
}

@test "streaming saves the image from SSE deltas" {
    respond_image image/png sse
    run banana -o "$BATS_TEST_TMPDIR/s.png" "a cube"
    assert_success
    assert_output --partial "image received"
    cmp "$FIX/input.png" "$BATS_TEST_TMPDIR/s.png"
    [ "$(body .stream)" = true ]
}

@test "streaming surfaces an in-stream error" {
    printf 'data: {"error":{"message":"provider exploded"}}\n' > "$FAKE_RESPONSE"
    run banana "a cube"
    assert_failure
    assert_output --partial "API error: provider exploded"
}

@test "streaming prints a non-SSE HTTP error body" {
    printf '{"error":{"message":"bad key","code":401}}' > "$FAKE_RESPONSE"
    run banana "a cube"
    assert_failure
    assert_output --partial "No image returned. Response body:"
    assert_output --partial "bad key"
}

# --- svg -----------------------------------------------------------------------------

svg_reply='Here you go:\n\n```xml\n<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 10 10">\n  <circle cx="5" cy="5" r="4"/>\n</svg>\n```\nEnjoy.'

@test "--svg asks for SVG and saves only the <svg> element, non-stream" {
    jq -n --arg t "$(printf "$svg_reply")" '{choices:[{message:{content:$t}}]}' > "$FAKE_RESPONSE"
    run banana --no-stream --svg "an apple"
    assert_success
    assert_output --regexp "Saved: $BATS_TEST_TMPDIR/nano-banana-[0-9-]+\.svg"
    run body '.messages[0].content[0].text'
    assert_output --partial "standalone SVG"
    f=$(ls "$BATS_TEST_TMPDIR"/nano-banana-*.svg)
    run cat "$f"
    assert_line --index 0 '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 10 10">'
    assert_line --index 2 '</svg>'
    refute_output --partial 'Enjoy'
}

@test "--svg keeps newlines split across streamed deltas" {
    {
        for chunk in 'Sure:\n<svg viewBox="0 0 1 1">\n' '  <rect/>\n' '</svg>\nbye'; do
            jq -cn --arg c "$(printf "$chunk"; printf x)" '{choices:[{delta:{content:($c|rtrimstr("x"))}}]}' | sed 's/^/data: /'
        done
        echo 'data: [DONE]'
    } > "$FAKE_RESPONSE"
    run banana --svg -o "$BATS_TEST_TMPDIR/a.svg" "an apple"
    assert_success
    run cat "$BATS_TEST_TMPDIR/a.svg"
    assert_output $'<svg viewBox="0 0 1 1">\n  <rect/>\n</svg>'
}

@test "--svg fails when the reply has no SVG" {
    jq -n '{choices:[{message:{content:"I cannot draw that."}}]}' > "$FAKE_RESPONSE"
    run banana --no-stream --svg -o "$BATS_TEST_TMPDIR/b.svg" "an apple"
    assert_failure
    assert_output --partial "No SVG in the reply"
    [ ! -e "$BATS_TEST_TMPDIR/b.svg" ]
}
