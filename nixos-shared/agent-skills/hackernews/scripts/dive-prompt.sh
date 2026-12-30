#!/usr/bin/env nix
#! nix shell nixpkgs#bash nixpkgs#curl nixpkgs#jq nixpkgs#coreutils nixpkgs#gawk --command bash
# shellcheck shell=bash
set -euo pipefail
readonly SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
readonly SKILL_DIR="${SCRIPT_DIR%/scripts}"
readonly API_BASE="https://hacker-news.firebaseio.com/v0"

show_help() {
    cat <<EOF
Usage: ${0##*/} --check N [--dir DIR] ID...
       ${0##*/} --chase N --slug SLUG [--lead K] [--dir DIR] ID [< LEAD]
       ${0##*/} --collect FILE [--dir DIR] ID|chase-SLUG...

Fill deepdive-prompt.md for each story and print one prompt path per ID; give
each path to a subagent as "Read <path> and follow it." The subagent writes
its dive to DIR/ID.out.md.

With --chase, fill chase-prompt.md for one lead instead: ID is the story whose
dive holds the lead, given by --lead K or verbatim on stdin. Prints
DIR/chase-SLUG.prompt.md; the subagent writes DIR/chase-SLUG.out.md.

  --check N       which check of the day the dives belong to
  --chase N       which check of the day the chase belongs to
  --slug SLUG     the chase's name: lowercase letters, digits, hyphens
  --lead K        chase the K-th entry of the Leads in DIR/ID.out.md
  --collect FILE  append DIR/ID.out.md, or DIR/chase-SLUG.out.md for a
                  chase-SLUG argument, to FILE in argument order; fails
                  without appending anything if one is missing or empty or
                  holds a reference-style link definition, or if FILE does
                  not exist or has no '## Check N' heading; then prints each
                  section's heading, Card, Leads, Cited Papers and Corrections, and
                  from Discussion each theme's first comment and every ⭐ one
  --dir DIR       default: \${TMPDIR:-/tmp}/hn-dives/$(date +%F)
EOF
}

die() { echo "Error: $*" >&2; exit 1; }

CHECK="" CHASE="" SLUG="" LEAD_NO="" COLLECT="" DIR="${TMPDIR:-/tmp}/hn-dives/$(date +%F)"
IDS=()
while [[ $# -gt 0 ]]; do
    case $1 in
        -h|--help) show_help; exit 0 ;;
        --check) CHECK="${2:-}"; shift 2 || die "--check requires a number" ;;
        --chase) CHASE="${2:-}"; shift 2 || die "--chase requires a number" ;;
        --slug) SLUG="${2:-}"; shift 2 || die "--slug requires a name" ;;
        --lead) LEAD_NO="${2:-}"; shift 2 || die "--lead requires a number" ;;
        --collect) COLLECT="${2:-}"; shift 2 || die "--collect requires a file" ;;
        --dir) DIR="${2:-}"; shift 2 || die "--dir requires a directory" ;;
        -*) die "unknown option: $1" ;;
        *) [[ "$1" =~ ^([0-9]+|chase-[a-z0-9][a-z0-9-]*)$ ]] || die "not a story id or chase-SLUG: $1"
           IDS+=("$1"); shift ;;
    esac
done
((${#IDS[@]})) || die "no story ids given"

if [[ -n "$COLLECT" ]]; then
    missing=() refdefs=()
    for id in "${IDS[@]}"; do
        f="$DIR/$id.out.md"
        [[ -s "$f" ]] || { missing+=("$f"); continue; }
        # All sections share one markdown document, where reference labels are
        # global: a chase's [repo] once resolved to another chase's repo link.
        if hits=$(grep -nE '^ {0,3}\[[^]]+\]:' "$f"); then
            refdefs+=("$f: ${hits//$'\n'/; }")
        fi
    done
    ((${#missing[@]} == 0)) || die "missing or empty, nothing appended: ${missing[*]}"
    ((${#refdefs[@]} == 0)) || die "reference-style link definitions (make them inline), nothing appended: ${refdefs[*]}"
    # Dives belong under a briefing; appending to a fresh file once produced a
    # daily file with neither title nor Check section.
    [[ -f "$COLLECT" ]] || die "$COLLECT does not exist: write the title and '## Check N' briefing first"
    grep -qE '^## Check [0-9]+' "$COLLECT" || die "$COLLECT has no '## Check N' heading: write the briefing first"
    for id in "${IDS[@]}"; do
        { echo; cat "$DIR/$id.out.md"; } >> "$COLLECT"
    done
    echo "appended ${#IDS[@]} sections to $COLLECT"
    # The 🔗 and 💬 blocks and chase verdicts are built from these; cutting them out of the daily file
    # by hand took four passes and once took a comment id from the wrong bullet.
    for id in "${IDS[@]}"; do
        echo
        awk 'NR == 1 { print; next }
             /^##/ && !/^####/ {
                 keep = /^### (Card|Leads|Cited Papers|Corrections)/
                 talk = /^### Discussion/; theme = 0
             }
             # The theme map above the first #### repeats the headings.
             talk && /^#### / { if (!theme) print "### Discussion"; print; theme = first = 1; keep = 0; star = -1; next }
             talk && !theme { next }
             # Replies nested under a ⭐ comment come along: they hold the rest of its point.
             talk && /^ *- / {
                 match($0, /^ */); if (RLENGTH <= star) star = -1
                 if (/⭐/ && star < 0) star = RLENGTH
                 keep = star >= 0 || (first && /^- /); if (/^- /) first = 0
             }
             talk && /^$/ { keep = 0; star = -1 }
             keep' "$DIR/$id.out.md"
    done
    exit 0
fi

for id in "${IDS[@]}"; do
    [[ "$id" =~ ^[0-9]+$ ]] || die "chase-SLUG names are for --collect only: $id"
done
mkdir -p "$DIR"
profile=$(awk 'NR == 1 {next} !s && /^$/ {next} {s=1; print}' "$SKILL_DIR/references/interests.md")
[[ -n "$profile" ]] || die "reader profile came out empty"

if [[ -n "$CHASE" ]]; then
    [[ -z "$CHECK" ]] || die "--check and --chase exclude each other"
    [[ "$CHASE" =~ ^[0-9]+$ ]] || die "--chase N requires a number"
    [[ "$SLUG" =~ ^[a-z0-9][a-z0-9-]*$ ]] || die "--slug SLUG is required: lowercase letters, digits, hyphens"
    ((${#IDS[@]} == 1)) || die "--chase takes exactly one story id"
    id=${IDS[0]}
    if [[ -n "$LEAD_NO" ]]; then
        [[ "$LEAD_NO" =~ ^[1-9][0-9]*$ ]] || die "--lead K requires a positive number"
        dive="$DIR/$id.out.md"
        [[ -s "$dive" ]] || die "missing or empty: $dive"
        lead=$(awk -v k="$LEAD_NO" '
            /^##/ { inleads = ($0 == "### Leads"); next }
            inleads && /^- / { n++ }
            inleads && n == k && NF' "$dive")
        [[ -n "$lead" ]] || die "no lead $LEAD_NO in $dive"
    else
        [[ ! -t 0 ]] || die "--chase needs --lead K or the lead entry on stdin"
        lead=$(cat)
        [[ -n "${lead//[[:space:]]/}" ]] || die "empty lead on stdin"
    fi
    item=$(curl --fail -s --max-time 10 "$API_BASE/item/$id.json") || die "cannot fetch item $id"
    title=$(jq -r '.title // empty' <<< "$item")
    [[ -n "$title" ]] || die "item $id has no title (dead, deleted or a comment?)"

    out="$DIR/chase-$SLUG.out.md"
    rm -f "$out"  # a stale chase from an earlier run must not be collected
    template=$(awk 'f; /^---$/ && !f {f=1}' "$SKILL_DIR/chase-prompt.md")
    filled=$(jq -Rrs --arg id "$id" --arg title "$title" --arg check "$CHASE" --arg slug "$SLUG" \
        --arg cli "$SCRIPT_DIR/hn-cli.sh" --arg profile "$profile" --arg out "$out" '
        gsub("\\{\\{STORY_ID\\}\\}"; $id) | gsub("\\{\\{STORY_TITLE\\}\\}"; $title)
        | gsub("\\{\\{CHECK_N\\}\\}"; $check) | gsub("\\{\\{SLUG\\}\\}"; $slug)
        | gsub("\\{\\{HN_CLI\\}\\}"; $cli) | gsub("\\{\\{READER_PROFILE\\}\\}"; $profile)
        | gsub("\\{\\{OUT_FILE\\}\\}"; $out)
    ' <<< "$template")
    # Checked before the lead goes in, which may itself contain braces.
    if grep -v '{{LEAD}}' <<< "$filled" | grep -q '{{'; then
        die "unfilled placeholder in chase-prompt.md"
    fi
    jq -Rrs --arg lead "$lead" 'gsub("\\{\\{LEAD\\}\\}"; $lead)' <<< "$filled" > "$DIR/chase-$SLUG.prompt.md"
    echo "$DIR/chase-$SLUG.prompt.md"
    exit 0
fi

[[ "$CHECK" =~ ^[0-9]+$ ]] || die "--check N is required"

# The template is everything below the first '---'; above it are notes for us.
template=$(awk 'f; /^---$/ && !f {f=1}' "$SKILL_DIR/deepdive-prompt.md")
tags=$(awk '/^### / {f = ($0 == "### Tag vocabulary"); next} f && /^- /' "$SKILL_DIR/references/deep-dives.md")
[[ -n "$tags" ]] || die "tag vocabulary came out empty"

for id in "${IDS[@]}"; do
    item=$(curl --fail -s --max-time 10 "$API_BASE/item/$id.json") || die "cannot fetch item $id"
    title=$(jq -r '.title // empty' <<< "$item")
    url=$(jq -r '.url // empty' <<< "$item")
    [[ -n "$title" ]] || die "item $id has no title (dead, deleted or a comment?)"

    out="$DIR/$id.out.md"
    rm -f "$out"  # a stale dive from an earlier run must not be collected
    prompt=$template
    if [[ -z "$url" ]]; then
        # No article: drop task 1, renumber the later tasks, drop the domain link.
        prompt=$(awk '
            /^## / {tasks = ($0 == "## Tasks")}
            tasks && /^1\. Fetch the article/ {skip = 1; next}
            skip && /^   / {next}
            {skip = 0}
            tasks && match($0, /^([2-9])\. /, m) {$0 = (m[1] - 1) substr($0, 2)}
            {gsub(/ · \[bare\.domain\]\(\{\{ARTICLE_URL\}\}\)/, ""); print}
        ' <<< "$prompt")
    fi
    jq -Rrs --arg id "$id" --arg url "$url" --arg title "$title" --arg check "$CHECK" \
        --arg cli "$SCRIPT_DIR/hn-cli.sh" --arg profile "$profile" --arg tags "$tags" \
        --arg out "$out" '
        gsub("\\{\\{STORY_ID\\}\\}"; $id) | gsub("\\{\\{ARTICLE_URL\\}\\}"; $url)
        | gsub("\\{\\{STORY_TITLE\\}\\}"; $title) | gsub("\\{\\{CHECK_N\\}\\}"; $check)
        | gsub("\\{\\{HN_CLI\\}\\}"; $cli) | gsub("\\{\\{READER_PROFILE\\}\\}"; $profile)
        | gsub("\\{\\{TAG_VOCAB\\}\\}"; $tags) | gsub("\\{\\{OUT_FILE\\}\\}"; $out)
    ' <<< "$prompt" > "$DIR/$id.prompt.md"
    if grep -q '{{' "$DIR/$id.prompt.md"; then
        die "unfilled placeholder in $DIR/$id.prompt.md"
    fi
    echo "$DIR/$id.prompt.md"
done
