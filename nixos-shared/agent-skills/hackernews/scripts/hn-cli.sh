#!/usr/bin/env nix
#! nix shell nixpkgs#bash nixpkgs#curl nixpkgs#jq nixpkgs#coreutils nixpkgs#gawk nixpkgs#parallel --command bash
# shellcheck shell=bash
set -uo pipefail

# Hacker News Top Stories & Comments Viewer

readonly API_BASE="https://hacker-news.firebaseio.com/v0"
readonly ALGOLIA_API="https://hn.algolia.com/api/v1"

# Colors: only on a terminal, and never when NO_COLOR is set (no-color.org)
if [[ -t 1 && -z "${NO_COLOR:-}" ]]; then
  readonly RESET=$'\033[0m'
  readonly BOLD=$'\033[1m'
  readonly DIM=$'\033[2m'
  readonly ORANGE=$'\033[38;5;208m'
  readonly GRAY=$'\033[38;5;245m'
  readonly WHITE=$'\033[38;5;255m'
  readonly CYAN=$'\033[38;5;81m'
else
  readonly RESET='' BOLD='' DIM='' ORANGE='' GRAY='' WHITE='' CYAN=''
fi
readonly FLAME='🔥'

# Hot thresholds (matching Materialistic app)
readonly HOT_THRESHOLD=100
readonly HOT_FACTOR=3
readonly SCORE_HOT_THRESHOLD=$((HOT_THRESHOLD * HOT_FACTOR))  # 300
readonly COMMENT_HOT_THRESHOLD=$HOT_THRESHOLD                  # 100

# --delta: a seen story counts as moved past either gain
readonly MOVER_POINTS=50
readonly MOVER_COMMENTS=30

# Terminal width for text wrapping
readonly TERM_WIDTH="${COLUMNS:-80}"

# Tree drawing characters
readonly TREE_PIPE="│"
readonly TREE_BRANCH="├─"
readonly TREE_LAST="└─"
readonly TREE_SPACE="  "

# Default values
DEFAULT_STORY_COUNT=20
DEFAULT_COMMENT_DEPTH=1
DEFAULT_MAX_COMMENTS=20
DEFAULT_THREAD_DEPTH=25
DEFAULT_THREAD_COMMENTS=300

# Global counter for comments fetched
COMMENTS_FETCHED=0

show_help() {
    cat <<EOF
Usage: ${0##*/} [OPTIONS] [COUNT]
       ${0##*/} --comments ID [OPTIONS]
       ${0##*/} --thread ID [OPTIONS]
       ${0##*/} --search QUERY [OPTIONS]
       ${0##*/} --delta FILE [COUNT]

Fetch and display Hacker News stories or comments.

Modes:
  (default)         List top stories
  -c, --comments ID View comments for a story by ID (per-comment fetch, pretty tree)
  -t, --thread ID   Dump the full comment tree in ONE request via Algolia (plain text);
                    a comment ID dumps its subthread, headed by the story it belongs to
  -s, --search QUERY  Search stories or comments via Algolia
  --delta FILE      Top COUNT stories against a daily file (hn-daily.md): markdown
                    tables of New (no item?id= link in FILE) and Movers (+>${MOVER_POINTS} points
                    or +>${MOVER_COMMENTS} comments since the last numbers FILE holds for them)

Story Options:
  COUNT             Number of stories to display (default: ${DEFAULT_STORY_COUNT}, max: 500)
  --hot             Only show 'hot' stories (${FLAME} score >= ${SCORE_HOT_THRESHOLD} or comments >= ${COMMENT_HOT_THRESHOLD})

Search Options:
  -s, --search QUERY  Search for QUERY; exact words, every word required. "" matches
                      everything, allowed with --since or --until (a missed day)
  --in WHAT           'stories' (default) or 'comments' (hit, its story, link)
  --sort MODE         Sort search results: 'date' (default) or 'popular'
  --since WHEN        Only items created at/after WHEN ('date -d' syntax: "1 year ago")
  --until WHEN        Only items created before WHEN
  --min-points N      Stories with at least N points
  --title-only        Match the story title only, not URL or text
  --fuzzy             Allow typos (Algolia default; "arc42" then also hits "abc42")
  --compact           One line per hit: id, points/comments or story, date, 160-char excerpt
  COUNT               Number of results to display (default: ${DEFAULT_STORY_COUNT}, max: 100)

Comment Options:
  -d, --depth N     Maximum comment depth to display (default: ${DEFAULT_COMMENT_DEPTH})
  -n, --max-comments N  Maximum total comments to fetch (default: ${DEFAULT_MAX_COMMENTS})

Thread Options:
  -d, --depth N     Maximum comment depth (default: ${DEFAULT_THREAD_DEPTH})
  -n, --max-comments N  Maximum comments to print (default: ${DEFAULT_THREAD_COMMENTS}); filled with
                    every top-level comment (HN rank order) first, then replies level by level
  --since WHEN      Only comments posted at/after WHEN, plus their ancestors as one-line
                    context. WHEN is anything 'date -d' parses, local time unless zoned:
                    "2026-10-08 07:40", "8 hours ago", @1791396092

General Options:
  -h, --help        Show this help message

Examples:
  ${0##*/}                    # Show top 20 stories
  ${0##*/} 50                 # Show top 50 stories
  ${0##*/} --hot              # Show 20 hot stories
  ${0##*/} --hot 5           # Show 5 hot stories
  ${0##*/} -c 46691835        # View comments for story ID 46691835
  ${0##*/} --comments 46691835 --depth 3   # Limit to 3 levels deep
  ${0##*/} -c 46691835 -n 100              # Fetch up to 100 comments
  ${0##*/} -t 46691835                     # Full thread, one request, up to ${DEFAULT_THREAD_COMMENTS} comments
  ${0##*/} --thread 46691835 -n 800        # Monster threads
  ${0##*/} -t 46691835 --since "8 hours ago"  # Only what is new, with context
  ${0##*/} --delta hn-daily.md 50        # What's new or moving since the last check
  ${0##*/} -s "rust programming"           # Search for Rust stories (recent first)
  ${0##*/} --search "AI" --sort popular    # Search for AI stories (by popularity)
  ${0##*/} -s "nix" 50                     # Search Nix stories, show 50 results
  ${0##*/} -s arc42 --in comments          # Comments mentioning arc42
  ${0##*/} -s architecture --title-only --since "1 year ago" --min-points 50
  ${0##*/} -s "" --since "yesterday 00:00" --until "today 00:00" --sort popular 50
EOF
}

# Format relative time like the app does
relative_time() {
    local timestamp=$1
    local now
    now=$(date +%s)
    local diff=$((now - timestamp))

    if ((diff < 60)); then
        echo "${diff}s"
    elif ((diff < 3600)); then
        echo "$((diff / 60))m"
    elif ((diff < 86400)); then
        echo "$((diff / 3600))h"
    elif ((diff < 604800)); then
        echo "$((diff / 86400))d"
    elif ((diff < 2592000)); then
        echo "$((diff / 604800))w"
    elif ((diff < 31536000)); then
        echo "$((diff / 2592000))mo"
    else
        echo "$((diff / 31536000))y"
    fi
}

# Extract domain from URL
get_domain() {
    local url=$1
    if [[ -z "$url" || "$url" == "null" ]]; then
        echo ""
        return
    fi
    echo "$url" | sed -E 's|^https?://([^/]+).*|\1|' | sed 's/^www\.//'
}

# Word-wrap text with prefix for each line
# Args: text, prefix, width
wrap_text() {
    local text="$1"
    local prefix="$2"
    local width=$3
    local available=$((width - ${#prefix}))

    # Replace links with their href (anchor text is truncated by HN), then
    # strip HTML tags and decode common entities
    text=$(echo "$text" | sed -E 's|<a href="([^"]+)"[^>]*>[^<]*</a>|\1|g' | sed -E 's/<[^>]+>//g' | \
        sed 's/&gt;/>/g; s/&lt;/</g; s/&amp;/\&/g; s/&quot;/"/g; s/&#x27;/'\''/g; s/&#39;/'\''/g; s/&nbsp;/ /g')

    # Handle empty text
    if [[ -z "$text" ]]; then
        return
    fi

    # Wrap using fold and add prefix
    echo "$text" | fold -s -w "$available" | while IFS= read -r line; do
        echo "${prefix}${line}"
    done
}

# Fetch and display a single comment recursively
# Args: comment_id, depth, max_depth, prefix, is_last, max_comments
fetch_comment() {
    local id=$1
    local depth=$2
    local max_depth=$3
    local prefix=$4
    local is_last=$5
    local max_comments=$6

    # Stop if we've reached max depth
    if ((depth > max_depth)); then
        return
    fi

    # Stop if we've fetched enough comments
    if ((COMMENTS_FETCHED >= max_comments)); then
        if ((COMMENTS_FETCHED == max_comments)); then
            echo -e "\n${DIM}... stopped after ${max_comments} comments (use -n/--max-comments to fetch more)${RESET}"
            ((COMMENTS_FETCHED++))  # Increment to avoid printing message again
        fi
        return
    fi

    local json
    if ! json=$(curl --fail -s --max-time 10 "${API_BASE}/item/${id}.json" 2>/dev/null); then
        return
    fi

    if [[ -z "$json" || "$json" == "null" ]]; then
        return
    fi

    # Parse comment fields
    local parsed
    parsed=$(echo "$json" | jq -r '[
        .by // "",
        .time // 0,
        .text // "",
        .deleted // false,
        .dead // false,
        ((.kids // []) | map(tostring) | join(","))
    ] | @tsv')

    # Use awk to parse TSV correctly (handles empty fields)
    local by time_stamp text deleted dead kids_str
    by=$(echo "$parsed" | awk -F'\t' '{print $1}')
    time_stamp=$(echo "$parsed" | awk -F'\t' '{print $2}')
    text=$(echo "$parsed" | awk -F'\t' '{print $3}')
    deleted=$(echo "$parsed" | awk -F'\t' '{print $4}')
    dead=$(echo "$parsed" | awk -F'\t' '{print $5}')
    kids_str=$(echo "$parsed" | awk -F'\t' '{print $6}')

    # Skip deleted/dead comments
    if [[ "$deleted" == "true" || "$dead" == "true" ]]; then
        return
    fi

    # Skip comments with no author (shouldn't happen but safety first)
    if [[ -z "$by" ]]; then
        return
    fi

    local time_ago
    time_ago=$(relative_time "$time_stamp")

    # Determine tree branch character
    local branch
    if [[ "$is_last" == "true" ]]; then
        branch="${TREE_LAST}"
    else
        branch="${TREE_BRANCH}"
    fi

    # Print comment header
    echo -e "${prefix}${branch} ${CYAN}${by}${RESET} ${DIM}·${RESET} ${GRAY}${time_ago}${RESET}"

    # Increment global counter
    ((COMMENTS_FETCHED++))

    # Calculate new prefix for content and children
    local content_prefix child_prefix
    if [[ "$is_last" == "true" ]]; then
        content_prefix="${prefix}${TREE_SPACE} "
        child_prefix="${prefix}${TREE_SPACE} "
    else
        content_prefix="${prefix}${TREE_PIPE}  "
        child_prefix="${prefix}${TREE_PIPE}  "
    fi

    # Print wrapped comment text
    if [[ -n "$text" ]]; then
        wrap_text "$text" "${content_prefix}" "$TERM_WIDTH"
        echo "${content_prefix}"
    fi

    # Recursively fetch child comments
    if [[ -n "$kids_str" ]]; then
        IFS=',' read -ra kids <<< "$kids_str"
        local num_kids=${#kids[@]}
        local i=0
        for kid_id in "${kids[@]}"; do
            ((i++))
            local kid_is_last="false"
            if ((i == num_kids)); then
                kid_is_last="true"
            fi
            fetch_comment "$kid_id" $((depth + 1)) "$max_depth" "$child_prefix" "$kid_is_last" "$max_comments"
        done
    fi
}

# Fetch and display comments for a story
show_comments() {
    local story_id=$1
    local max_depth=$2
    local max_comments=$3

    echo -e "${DIM}Fetching story ${story_id}...${RESET}"

    # Fetch the story first
    local json
    if ! json=$(curl --fail -s --max-time 10 "${API_BASE}/item/${story_id}.json"); then
        echo -e "${ORANGE}Error: Failed to fetch story ${story_id}. Check the ID or try again.${RESET}" >&2
        exit 1
    fi

    if [[ -z "$json" || "$json" == "null" ]]; then
        echo -e "${ORANGE}Error: Story ${story_id} not found.${RESET}" >&2
        exit 1
    fi

    # Parse story fields
    local parsed
    parsed=$(echo "$json" | jq -r '[
        .title // "untitled",
        .score // 0,
        .by // "unknown",
        .time // 0,
        .descendants // 0,
        .url // "",
        .type // "story",
        .text // "",
        ((.kids // []) | map(tostring) | join(","))
    ] | @tsv')

    # Use awk to parse TSV correctly (handles empty fields)
    local title score by time_stamp descendants url item_type text kids_str
    title=$(echo "$parsed" | awk -F'\t' '{print $1}')
    score=$(echo "$parsed" | awk -F'\t' '{print $2}')
    by=$(echo "$parsed" | awk -F'\t' '{print $3}')
    time_stamp=$(echo "$parsed" | awk -F'\t' '{print $4}')
    descendants=$(echo "$parsed" | awk -F'\t' '{print $5}')
    url=$(echo "$parsed" | awk -F'\t' '{print $6}')
    item_type=$(echo "$parsed" | awk -F'\t' '{print $7}')
    text=$(echo "$parsed" | awk -F'\t' '{print $8}')
    kids_str=$(echo "$parsed" | awk -F'\t' '{print $9}')

    # Verify it's a story-type item
    if [[ "$item_type" == "comment" ]]; then
        echo -e "${ORANGE}Error: ID ${story_id} is a comment, not a story.${RESET}" >&2
        echo -e "${DIM}Hint: Use the parent story ID to view all comments.${RESET}" >&2
        exit 1
    fi

    local time_ago domain
    time_ago=$(relative_time "$time_stamp")
    domain=$(get_domain "$url")

    # Display story header
    echo ""
    echo -e "${BOLD}${title}${RESET}"
    if [[ -n "$domain" && "$domain" != "null" ]]; then
        echo -e "${DIM}${url}${RESET}"
    fi
    echo -e "${GRAY}${score} points${RESET} ${DIM}·${RESET} ${GRAY}${by}${RESET} ${DIM}·${RESET} ${GRAY}${time_ago}${RESET} ${DIM}·${RESET} ${GRAY}${descendants} comments${RESET}"

    # If it's an Ask HN or similar with text, show it
    if [[ -n "$text" ]]; then
        echo ""
        wrap_text "$text" "" "$TERM_WIDTH"
    fi

    echo ""
    echo -e "${DIM}────────────────────────────────────────${RESET}"
    echo ""

    # Fetch and display comments
    if [[ -z "$kids_str" ]]; then
        echo -e "${GRAY}No comments yet.${RESET}"
        return
    fi

    echo -e "${DIM}Loading comments (depth: ${max_depth}, max: ${max_comments})...${RESET}"
    echo ""

    # Reset global counter
    COMMENTS_FETCHED=0

    IFS=',' read -ra kids <<< "$kids_str"
    local num_kids=${#kids[@]}
    local i=0
    for kid_id in "${kids[@]}"; do
        ((i++))
        local is_last="false"
        if ((i == num_kids)); then
            is_last="true"
        fi
        fetch_comment "$kid_id" 1 "$max_depth" "" "$is_last" "$max_comments"
    done
}

# HN item HTML → plain text. Links become their href: HN truncates anchor text.
readonly JQ_DEFS='
    def clean:
        gsub("<a href=\"(?<u>[^\"]+)\"[^>]*>[^<]*</a>"; "\(.u)")
        | gsub("<p>"; "\n")
        | gsub("<[^>]*>"; "")
        | gsub("&gt;"; ">") | gsub("&lt;"; "<") | gsub("&quot;"; "\"")
        | gsub("&#x27;"; "\u0027") | gsub("&#39;"; "\u0027")
        | gsub("&#x2F;"; "/") | gsub("&nbsp;"; " ") | gsub("&amp;"; "&");
    def stamp: if . == null then "?" else strftime("%Y-%m-%d %H:%MZ") end;
'

# Fetch the FULL comment tree in one request via Algolia and print it as an
# indented plain-text thread. No colors — this output is meant for agents.
# Args: story_id, max_depth, max_comments, since (epoch; 0 = everything)
# With since > 0, old comments are kept only as one-line context for the
# ancestors of newer ones: a reply without its parent is unreadable.
#
# Algolia lists children oldest first, so a plain cut at -n keeps the first
# minutes of a big thread (on a 1164-comment thread: 2 of HN's top-10
# top-level comments). So top-level comments are sorted by HN rank (Firebase
# `kids`, one extra request) and the -n budget is filled breadth-first: all
# top-level comments, then their replies, then replies to those. Replies stay
# oldest first; ranking them would cost one request per parent.
show_thread() {
    local story_id=$1
    local max_depth=$2
    local max_comments=$3
    local since=${4:-0}

    local json
    if ! json=$(curl --fail -s --max-time 30 "${ALGOLIA_API}/items/${story_id}"); then
        echo "Error: Failed to fetch item ${story_id} from Algolia." >&2
        exit 1
    fi

    if [[ -z "$json" || "$json" == "null" ]]; then
        echo "Error: Item ${story_id} not found." >&2
        exit 1
    fi

    local rank
    rank=$(curl --fail -s --max-time 10 "${API_BASE}/item/${story_id}.json" | jq -c '.kids // []' 2>/dev/null) || true
    [[ -n "$rank" ]] || rank=null

    # A comment id dumps that subthread; its header names the story it sits in
    local story=null
    if [[ "$(echo "$json" | jq -r '.type')" == "comment" ]]; then
        story=$(curl --fail -s --max-time 10 "${API_BASE}/item/$(echo "$json" | jq -r '.story_id').json" \
            | jq -c '{id, title, score, by, descendants}' 2>/dev/null) || true
        [[ -n "$story" ]] || story="$(echo "$json" | jq -c '{id: .story_id}')"
    fi

    echo "$json" | jq -r --argjson maxd "$max_depth" --argjson maxn "$max_comments" \
        --argjson since "$since" --argjson rank "$rank" --argjson story "$story" "$JQ_DEFS"'
        def isnew: (.created_at_i // 0) >= $since;
        def hasnew: isnew or any(.children[]?; hasnew);
        def printable: .author != null and .text != null;
        def indent(n): if n == 0 then "" else "  " * n end;
        def idset: map({(tostring): true}) | add // {};

        . as $root
        | (if $rank == null then {}
           else $rank | to_entries | map({(.value | tostring): .key}) | add // {} end) as $pos
        | ($root.children // [] | map(select(hasnew))
           | sort_by($pos[.id | tostring] // 1e9)) as $top
        | [ limit($maxd + 1; $top | recurse(map(.children[]? | select(hasnew)); length > 0)) ] as $layers
        | [ $layers[][] | select(printable) ] as $candidates
        | ([ $candidates[0:$maxn][] | .id ] | idset) as $keep
        # deleted comments print nothing but must stay walkable: their replies hang below them
        | ($keep + ([ $layers[][] | select(printable | not) | .id ] | idset)) as $walkable
        | def rows(d):
            select($walkable[.id | tostring])
            | (if $keep[.id | tostring]
               then {d: d, author, id, text, t: .created_at_i, old: (isnew | not)}
               else empty end),
              (if d < $maxd then (.children[]? | rows(d + 1)) else empty end);
          [ $top[] | rows(0) ] as $rows
        | [$root.children[]? | .. | objects | select(.type == "comment" and .author != null)] as $all
        | (if $story == null then "# \($root.title // "untitled") [\($root.id)]"
           else "# \($story.title // "?") [\($story.id)] › comment by \($root.author // "[deleted]") [\($root.id)]"
           end) as $title
        | (if $story == null
           then "\($root.points // 0) points · \($root.author // "?") · \($root.created_at // "" | .[0:10]) · \($all | length) comments in tree"
           else "story: \($story.score // "?") points · \($story.by // "?") · \($story.descendants // "?") comments"
                + " · subthread: \($root.created_at_i | stamp) · \($all | length) replies"
           end) as $stats
        | $title,
          $stats
            + (if $since > 0 then " · \([$all[] | select(isnew)] | length) new since \($since | stamp) (older ancestors shown as context)" else "" end)
            + " · showing \($rows | length) of \($candidates | length), depth <= \($maxd)"
            + (if $rank == null then " · oldest first (HN rank unavailable)"
               else " · top-level by HN rank, filled breadth-first" end),
          (if ($root.url // "") != "" then $root.url else empty end),
          (if ($root.text // "") != "" then "", ($root.text | clean) else empty end),
          "",
          ( $rows[]
            | indent(.d) as $i
            | if .old then
                "\($i)▸ \(.author) [\(.id)] · \(.t | stamp) · (context)",
                ($i + "  " + (.text | clean | gsub("\n+"; " ") | if length > 120 then .[0:120] + " …" else . end)),
                ""
              else
                "\($i)▸ \(.author) [\(.id)] · \(.t | stamp)",
                ($i + "  " + (.text | clean | split("\n") | map(select(length > 0)) | join("\n\($i)  "))),
                ""
              end
          ),
          (if ($candidates | length) > $maxn then "[truncated: \($candidates | length - $maxn) deeper comments left out — re-run with -n N for more]" else empty end)
    '
}

# Fetch and format a single story for list display
# shellcheck disable=SC2329
fetch_and_format_story() {
    local rank=$1
    local id=$2

    local json
    if ! json=$(curl --fail -s --max-time 10 "${API_BASE}/item/${id}.json"); then
        echo "Warning: Failed to fetch story ${id}" >&2
        return
    fi

    if [[ -z "$json" || "$json" == "null" ]]; then
        return
    fi

    # Parse all fields in a single jq call
    local parsed
    parsed=$(echo "$json" | jq -r '[
        .title // "untitled",
        .score // 0,
        .by // "unknown",
        .time // 0,
        .descendants // 0,
        .url // "",
        .type // "story",
        .id // 0
    ] | @tsv')

    local title score by time_stamp descendants url item_type story_id
    title=$(printf '%s' "$parsed" | awk -F'\t' '{print $1}')
    score=$(printf '%s' "$parsed" | awk -F'\t' '{print $2}')
    by=$(printf '%s' "$parsed" | awk -F'\t' '{print $3}')
    time_stamp=$(printf '%s' "$parsed" | awk -F'\t' '{print $4}')
    descendants=$(printf '%s' "$parsed" | awk -F'\t' '{print $5}')
    url=$(printf '%s' "$parsed" | awk -F'\t' '{print $6}')
    item_type=$(printf '%s' "$parsed" | awk -F'\t' '{print $7}')
    story_id=$(printf '%s' "$parsed" | awk -F'\t' '{print $8}')

    # Skip stories with invalid/empty IDs
    if [[ -z "$story_id" || "$story_id" == "0" || "$story_id" == "null" ]]; then
        return
    fi

    local domain
    domain=$(get_domain "$url")

    local time_ago
    time_ago=$(relative_time "$time_stamp")

    # Determine if story is hot
    local is_hot=false
    if ((score >= SCORE_HOT_THRESHOLD)) || ((descendants >= COMMENT_HOT_THRESHOLD)); then
        is_hot=true
    fi

    # If hot filter is enabled and story is not hot, skip it
    if [[ "$HOT_FILTER" == "true" && "$is_hot" == "false" ]]; then
        return
    fi

    # Determine if score is hot
    local score_display
    if ((score >= SCORE_HOT_THRESHOLD)); then
        score_display="${ORANGE}${FLAME} ${score} points${RESET}"
    else
        score_display="${GRAY}${score} points${RESET}"
    fi

    # Determine if comments are hot
    local comment_display
    if ((descendants >= COMMENT_HOT_THRESHOLD)); then
        comment_display="${ORANGE}${FLAME} ${descendants}${RESET}"
    else
        comment_display="${GRAY}${descendants}${RESET}"
    fi

    # Format rank with padding
    local rank_display
    rank_display=$(printf "%3d" "$rank")

    # Domain display
    local domain_display=""
    if [[ -n "$domain" && "$domain" != "null" ]]; then
        domain_display="${DIM}(${domain})${RESET}"
    elif [[ "$item_type" == "job" ]]; then
        domain_display="${DIM}(job)${RESET}"
    else
        domain_display="${DIM}(self)${RESET}"
    fi

    # URL for display
    local display_url
    if [[ -n "$url" && "$url" != "null" ]]; then
        display_url="$url"
    else
        display_url="https://news.ycombinator.com/item?id=${story_id}"
    fi

    # HN comments URL
    local hn_url="https://news.ycombinator.com/item?id=${story_id}"

    # Output as: RANK<TAB>LINE1<UNIT_SEP>LINE2<UNIT_SEP>LINE3<UNIT_SEP>LINE4
    local line1 line2 line3 line4
    line1="${WHITE}${rank_display}${RESET} ${BOLD}${title}${RESET} ${domain_display} ${DIM}[${story_id}]${RESET}"
    line2="    ${score_display} · ${GRAY}${by}${RESET} · ${GRAY}${time_ago}${RESET} · ${comment_display} comments"
    line3="    ${DIM}${display_url}${RESET}"
    line4="    ${DIM}${hn_url}${RESET}"

    printf "%03d\t%s\x1f%s\x1f%s\x1f%s\n" "$rank" "$line1" "$line2" "$line3" "$line4"
}

# Search stories or comments via Algolia
# Args: query, limit, sort_mode (date|popular), scope (stories|comments),
#       since (epoch; 0 = any time), min_points (0 = any), title_only, fuzzy, compact (true|false),
#       until (epoch; 0 = no end)
#
# Exact by default: Algolia's typo tolerance turned "arc42" into hits for the
# user "abc42" — 7 of 58 story hits and 2 of 100 comment hits were on topic.
search_stories() {
    local query=$1 limit=$2 sort_mode=$3 scope=$4 since=$5 min_points=$6 title_only=$7 fuzzy=$8 compact=$9
    local until=${10:-0}

    local endpoint="search_by_date" order="by date"
    if [[ "$sort_mode" == "popular" ]]; then
        endpoint="search" order="by popularity"
    fi

    local tag="story"
    [[ "$scope" == "comments" ]] && tag="comment"

    local -a params=(
        --data-urlencode "query=${query}"
        --data-urlencode "tags=${tag}"
        --data-urlencode "hitsPerPage=${limit}"
    )
    local match="exact"
    if [[ "$fuzzy" == "true" ]]; then
        match="fuzzy"
    else
        params+=(--data-urlencode "typoTolerance=false")
    fi
    local -a filters=() notes=()
    if ((since > 0)); then
        filters+=("created_at_i>=${since}")
        notes+=("since $(date -d "@${since}" "+%Y-%m-%d %H:%M %Z")")
    fi
    if ((until > 0)); then
        filters+=("created_at_i<${until}")
        notes+=("until $(date -d "@${until}" "+%Y-%m-%d %H:%M %Z")")
    fi
    if ((min_points > 0)); then
        filters+=("points>=${min_points}")
        notes+=("points >= ${min_points}")
    fi
    if ((${#filters[@]})); then
        params+=(--data-urlencode "numericFilters=$(IFS=,; echo "${filters[*]}")")
    fi
    if [[ "$title_only" == "true" ]]; then
        params+=(--data-urlencode "restrictSearchableAttributes=title")
        notes+=("title only")
    fi

    local desc="${order} · ${match}"
    ((${#notes[@]})) && desc+=" · $(IFS=,; echo "${notes[*]}" | sed 's/,/ · /g')"
    echo -e "${BOLD}Hacker News Search (${scope}): ${CYAN}\"${query}\"${RESET} ${DIM}(${desc})${RESET}"
    echo ""

    local response
    if ! response=$(curl --fail -sG --max-time 15 "${ALGOLIA_API}/${endpoint}" "${params[@]}"); then
        echo -e "${ORANGE}Error: Failed to search. Algolia API may be down or unreachable.${RESET}" >&2
        exit 1
    fi

    local total_hits shown
    total_hits=$(echo "$response" | jq -r '.nbHits // 0')
    shown=$(echo "$response" | jq -r '.hits | length')

    if ((shown == 0)); then
        echo -e "${GRAY}No ${scope} found matching \"${query}\".${RESET}"
        if [[ "$fuzzy" != "true" ]]; then
            echo -e "${DIM}Matching is exact. To widen: drop words or filters, or add --fuzzy to allow typos.${RESET}"
        fi
        return
    fi

    echo -e "${DIM}Found ${total_hits} matches, showing ${shown}${RESET}"
    echo ""

    if [[ "$compact" == "true" ]]; then
        show_compact_hits "$response"
        return
    fi

    if [[ "$scope" == "comments" ]]; then
        show_comment_hits "$response"
        return
    fi

    # Story hits are re-fetched from Firebase for live score and comment count
    local rank=0
    local numbered_ids=""
    while IFS= read -r id; do
        [[ -z "$id" ]] && continue
        ((rank++))
        numbered_ids+="${rank} ${id}"$'\n'
    done < <(echo "$response" | jq -r '.hits[].objectID // empty')

    # Export functions and variables for parallel
    export -f fetch_and_format_story relative_time get_domain
    export API_BASE SCORE_HOT_THRESHOLD COMMENT_HOT_THRESHOLD TERM_WIDTH
    export RESET BOLD DIM ORANGE GRAY WHITE FLAME
    export HOT_FILTER="false"

    # Fetch all stories in parallel, sort by rank to preserve search order, then display
    # shellcheck disable=SC1083
    echo -n "$numbered_ids" | \
        parallel --colsep ' ' -j 20 fetch_and_format_story {1} {2} 2>/dev/null | \
        sort -t$'\t' -k1 -n | \
        cut -f2- | \
        while IFS= read -r line; do
            echo -e "${line//$'\x1f'/$'\n'}"
            echo ""
        done

    echo -e "${DIM}Tip: Use '${0##*/} --thread ID' to read a discussion${RESET}"
}

# One line per hit, from the Algolia response alone (no Firebase refresh):
# wide scans of 25+ hits per query overflowed agents' tool output otherwise.
show_compact_hits() {
    echo "$1" | jq -r "$JQ_DEFS"'
        def pad: tostring | if length < 3 then (" " * (3 - length)) + . else . end;
        .hits | to_entries[] | .key as $i | .value
        | (.created_at_i | stamp | .[0:10]) as $day
        | if .comment_text != null then
            (.comment_text | clean | gsub("\\s+"; " ")) as $t
            | "\($i + 1 | pad) \(.author) [\(.objectID)] · \($day) · on: \(.story_title // "?") [\(.story_id)] · "
              + (if ($t | length) > 160 then $t[0:160] + " …" else $t end)
          else
            "\($i + 1 | pad) \(.title // "untitled") [\(.objectID)] · \(.points // 0) pts · \(.num_comments // 0) comments · \($day)"
          end
    '
}

# Print comment hits straight from the Algolia response: author, date, the
# story they belong to, the text (capped), and a link to the comment itself.
show_comment_hits() {
    echo "$1" | jq -r "$JQ_DEFS"'
        .hits | to_entries[] | .key as $i | .value
        | (.comment_text // "" | clean | gsub("\\s+"; " ")) as $t
        | "\($i + 1 | tostring | if length < 3 then (" " * (3 - length)) + . else . end) \(.author) [\(.objectID)] · \(.created_at_i | stamp)",
          "    on: \(.story_title // "?") [\(.story_id)]",
          "    \(if ($t | length) > 600 then $t[0:600] + " … [-t \(.objectID) for the rest]" else $t end)",
          "    https://news.ycombinator.com/item?id=\(.objectID)",
          ""
    '
    echo -e "${DIM}Tip: '${0##*/} --thread STORY_ID' reads the whole discussion around a hit${RESET}"
}

# Show top stories list
show_stories() {
    local limit=$1
    local hot_filter=$2

    # For hot filtering, we need to fetch more stories to find enough hot ones
    local fetch_limit=$limit
    if [[ "$hot_filter" == "true" ]]; then
        # Fetch up to 500 to find enough hot stories
        fetch_limit=500
        echo -e "${BOLD}Hacker News ${ORANGE}${FLAME} Hot${RESET}${BOLD} Stories${RESET}"
        echo -e "${DIM}Finding ${limit} hot stories...${RESET}"
    else
        echo -e "${BOLD}Hacker News Top Stories${RESET}"
        echo -e "${DIM}Fetching top ${limit} stories...${RESET}"
    fi
    echo ""

    # Fetch story IDs
    local ids raw_ids
    if ! raw_ids=$(curl --fail -s --max-time 10 "${API_BASE}/topstories.json"); then
        echo -e "${ORANGE}Error: Failed to fetch top stories. HN API may be down or unreachable.${RESET}" >&2
        exit 1
    fi

    ids=$(echo "$raw_ids" | jq -r ".[:${fetch_limit}][]")

    if [[ -z "$ids" ]]; then
        echo -e "${ORANGE}Error: No stories returned from API.${RESET}" >&2
        exit 1
    fi

    # Create numbered list for parallel processing
    local rank=0
    local numbered_ids=""
    while IFS= read -r id; do
        [[ -z "$id" ]] && continue
        ((rank++))
        numbered_ids+="${rank} ${id}"$'\n'
    done <<< "$ids"

    # Export functions and variables for parallel
    export -f fetch_and_format_story relative_time get_domain
    export API_BASE SCORE_HOT_THRESHOLD COMMENT_HOT_THRESHOLD TERM_WIDTH
    export RESET BOLD DIM ORANGE GRAY WHITE FLAME
    export HOT_FILTER="$hot_filter"

    # Fetch all stories in parallel, sort by rank, filter/limit, then display
    local count=0
    # shellcheck disable=SC1083
    echo -n "$numbered_ids" | \
        parallel --colsep ' ' -j 20 fetch_and_format_story {1} {2} 2>/dev/null | \
        sort -t$'\t' -k1 -n | \
        cut -f2- | \
        while IFS= read -r line; do
            echo -e "${line//$'\x1f'/$'\n'}"
            echo ""
            ((count++))
            if ((count >= limit)); then
                break
            fi
        done

    echo -e "${DIM}Tip: Use '${0##*/} --comments ID' to view comments for a story${RESET}"
}

# One TSV line per story: id, score, comments, title
fetch_story_tsv() {
    curl --fail -s --max-time 10 "${API_BASE}/item/$1.json" \
        | jq -r 'select(.id) | [.id, .score // 0, .descendants // 0, (.title // "untitled")] | @tsv'
}

# The daily file's last numbers per story come from briefing rows (| Pts | 💬 |),
# Movers rows (Now = pts/comments) and dive metadata (**N pts · N 💬**).
show_delta() {
    local file=$1 limit=$2 raw_ids
    if ! raw_ids=$(curl --fail -s --max-time 10 "${API_BASE}/topstories.json"); then
        echo "Error: Failed to fetch top stories." >&2
        exit 1
    fi
    export -f fetch_story_tsv
    export API_BASE
    jq -r ".[:${limit}][]" <<< "$raw_ids" \
        | parallel -k -j 20 fetch_story_tsv {} \
        | gawk -F'\t' -v mp="$MOVER_POINTS" -v mc="$MOVER_COMMENTS" '
            NR == FNR {
                line = $0
                gsub(/\\\|/, "\x1e", line)  # an escaped | in a title is not a column
                while (match(line, /item\?id=([0-9]+)/, m)) {
                    id = m[1]; seen[id] = 1; rest = substr(line, RSTART + RLENGTH)
                    n = split(line, c, "|")
                    if (n >= 6 && c[3] ~ /^ *[0-9]+ *$/ && c[4] ~ /^ *[0-9]+ *$/) {
                        pts[id] = c[3] + 0; cmt[id] = c[4] + 0
                    } else if (n >= 5 && match(c[4], /^ *([0-9]+)\/([0-9]+) *$/, w)) {
                        pts[id] = w[1]; cmt[id] = w[2]
                    } else if (match(line, /\*\*([0-9]+) pts · ([0-9]+) 💬/, w)) {
                        pts[id] = w[1]; cmt[id] = w[2]
                    }
                    line = rest  # the matches above moved RSTART
                }
                next
            }
            {
                id = $1; title = $4; gsub(/\|/, "\\|", title)
                link = "[" title "](https://news.ycombinator.com/item?id=" id ")"
                if (!(id in seen)) {
                    new[++nn] = sprintf("| %s | %d | %d | %s |  |", link, $2, $3, id)
                } else if (id in pts && ($2 - pts[id] > mp || $3 - cmt[id] > mc)) {
                    mov[++nm] = sprintf("| %s | %d/%d | %d/%d | %+d/%+d |", link,
                        pts[id], cmt[id], $2, $3, $2 - pts[id], $3 - cmt[id])
                }
            }
            END {
                print "### New"
                if (nn) {
                    print "| Story | Pts | 💬 | ID | Note |"; print "| --- | --- | --- | --- | --- |"
                    for (i = 1; i <= nn; i++) print new[i]
                } else print "none"
                print ""; print "### Movers"
                if (nm) {
                    print "| Story | Was | Now | Δ |"; print "| --- | --- | --- | --- |"
                    for (i = 1; i <= nm; i++) print mov[i]
                } else print "none"
            }' "$file" -
}

# Parse arguments
MODE="stories"
STORY_ID=""
SEARCH_QUERY=""
SEARCH_SORT="date"
COMMENT_DEPTH=$DEFAULT_COMMENT_DEPTH
MAX_COMMENTS=$DEFAULT_MAX_COMMENTS
STORY_COUNT=$DEFAULT_STORY_COUNT
HOT_FILTER=false
DEPTH_SET=false
MAXN_SET=false
SINCE=""
UNTIL=""
SEARCH_IN="stories"
MIN_POINTS=0
TITLE_ONLY=false
FUZZY=false
COMPACT=false

while [[ $# -gt 0 ]]; do
    case $1 in
        -h|--help)
            show_help
            exit 0
            ;;
        -c|--comments)
            MODE="comments"
            if [[ -z "${2:-}" ]]; then
                echo "Error: --comments requires a story ID" >&2
                exit 1
            fi
            STORY_ID="$2"
            shift 2
            ;;
        -t|--thread)
            MODE="thread"
            if [[ -z "${2:-}" ]]; then
                echo "Error: --thread requires a story ID" >&2
                exit 1
            fi
            STORY_ID="$2"
            shift 2
            ;;
        --delta)
            MODE="delta"
            if [[ ! -f "${2:-}" ]]; then
                echo "Error: --delta requires an existing daily file" >&2
                exit 1
            fi
            DELTA_FILE="$2"
            shift 2
            ;;
        -s|--search)
            MODE="search"
            if (($# < 2)); then
                echo "Error: --search requires a query string" >&2
                exit 1
            fi
            SEARCH_QUERY="$2"
            shift 2
            ;;
        --sort)
            if [[ -z "${2:-}" ]]; then
                echo "Error: --sort requires a mode (date or popular)" >&2
                exit 1
            fi
            if [[ "$2" != "date" && "$2" != "popular" ]]; then
                echo "Error: --sort must be 'date' or 'popular'" >&2
                exit 1
            fi
            SEARCH_SORT="$2"
            shift 2
            ;;
        -d|--depth)
            if [[ -z "${2:-}" ]]; then
                echo "Error: --depth requires a number" >&2
                exit 1
            fi
            COMMENT_DEPTH="$2"
            DEPTH_SET=true
            shift 2
            ;;
        -n|--max-comments)
            if [[ -z "${2:-}" ]]; then
                echo "Error: --max-comments requires a number" >&2
                exit 1
            fi
            MAX_COMMENTS="$2"
            MAXN_SET=true
            shift 2
            ;;
        --hot)
            HOT_FILTER=true
            shift
            ;;
        --since)
            if [[ -z "${2:-}" ]]; then
                echo "Error: --since requires a time (e.g. \"2026-10-08 07:40\")" >&2
                exit 1
            fi
            SINCE="$2"
            shift 2
            ;;
        --until)
            if [[ -z "${2:-}" ]]; then
                echo "Error: --until requires a time (e.g. \"2026-10-08 07:40\")" >&2
                exit 1
            fi
            UNTIL="$2"
            shift 2
            ;;
        --in)
            if [[ "${2:-}" != "stories" && "${2:-}" != "comments" ]]; then
                echo "Error: --in must be 'stories' or 'comments'" >&2
                exit 1
            fi
            SEARCH_IN="$2"
            shift 2
            ;;
        --min-points)
            if ! [[ "${2:-}" =~ ^[0-9]+$ ]]; then
                echo "Error: --min-points requires a number" >&2
                exit 1
            fi
            MIN_POINTS="$2"
            shift 2
            ;;
        --title-only)
            TITLE_ONLY=true
            shift
            ;;
        --fuzzy)
            FUZZY=true
            shift
            ;;
        --compact)
            COMPACT=true
            shift
            ;;
        -*)
            echo "Error: Unknown option: $1" >&2
            echo "Try '${0##*/} --help' for more information." >&2
            exit 1
            ;;
        *)
            # Positional argument - story count for list mode
            STORY_COUNT="$1"
            shift
            ;;
    esac
done

SINCE_EPOCH=0
if [[ -n "$SINCE" ]] && ! SINCE_EPOCH=$(date -d "$SINCE" +%s 2>/dev/null); then
    echo "Error: --since: cannot parse time '$SINCE'" >&2
    exit 1
fi
UNTIL_EPOCH=0
if [[ -n "$UNTIL" ]] && ! UNTIL_EPOCH=$(date -d "$UNTIL" +%s 2>/dev/null); then
    echo "Error: --until: cannot parse time '$UNTIL'" >&2
    exit 1
fi

# Validate arguments based on mode
if [[ "$MODE" == "comments" ]]; then
    if ! [[ "$STORY_ID" =~ ^[0-9]+$ ]]; then
        echo "Error: Story ID must be a number" >&2
        exit 1
    fi
    if ! [[ "$COMMENT_DEPTH" =~ ^[0-9]+$ ]] || ((COMMENT_DEPTH < 1)); then
        echo "Error: Depth must be a positive number" >&2
        exit 1
    fi
    if ! [[ "$MAX_COMMENTS" =~ ^[0-9]+$ ]] || ((MAX_COMMENTS < 1)); then
        echo "Error: Max comments must be a positive number" >&2
        exit 1
    fi
    show_comments "$STORY_ID" "$COMMENT_DEPTH" "$MAX_COMMENTS"
elif [[ "$MODE" == "thread" ]]; then
    if ! [[ "$STORY_ID" =~ ^[0-9]+$ ]]; then
        echo "Error: Story ID must be a number" >&2
        exit 1
    fi
    THREAD_DEPTH=$COMMENT_DEPTH
    THREAD_MAX=$MAX_COMMENTS
    [[ "$DEPTH_SET" == "true" ]] || THREAD_DEPTH=$DEFAULT_THREAD_DEPTH
    [[ "$MAXN_SET" == "true" ]] || THREAD_MAX=$DEFAULT_THREAD_COMMENTS
    if ! [[ "$THREAD_DEPTH" =~ ^[0-9]+$ ]] || ((THREAD_DEPTH < 1)); then
        echo "Error: Depth must be a positive number" >&2
        exit 1
    fi
    if ! [[ "$THREAD_MAX" =~ ^[0-9]+$ ]] || ((THREAD_MAX < 1)); then
        echo "Error: Max comments must be a positive number" >&2
        exit 1
    fi
    show_thread "$STORY_ID" "$THREAD_DEPTH" "$THREAD_MAX" "$SINCE_EPOCH"
elif [[ "$MODE" == "delta" ]]; then
    if ! [[ "$STORY_COUNT" =~ ^[0-9]+$ ]] || ((STORY_COUNT < 1 || STORY_COUNT > 500)); then
        echo "Error: COUNT must be a number between 1 and 500" >&2
        exit 1
    fi
    show_delta "$DELTA_FILE" "$STORY_COUNT"
elif [[ "$MODE" == "search" ]]; then
    if [[ -z "$SEARCH_QUERY" ]] && ((SINCE_EPOCH == 0 && UNTIL_EPOCH == 0)); then
        echo "Error: Search query cannot be empty without --since or --until" >&2
        exit 1
    fi
    if ! [[ "$STORY_COUNT" =~ ^[0-9]+$ ]] || ((STORY_COUNT < 1 || STORY_COUNT > 100)); then
        echo "Error: COUNT for search must be a number between 1 and 100" >&2
        exit 1
    fi
    if [[ "$SEARCH_IN" == "comments" ]] && ((MIN_POINTS > 0)); then
        echo "Error: --min-points works only on stories: Algolia has no points for comments" >&2
        exit 1
    fi
    if [[ "$SEARCH_IN" == "comments" && "$TITLE_ONLY" == "true" ]]; then
        echo "Error: --title-only works only on stories: comments have no title" >&2
        exit 1
    fi
    search_stories "$SEARCH_QUERY" "$STORY_COUNT" "$SEARCH_SORT" "$SEARCH_IN" \
        "$SINCE_EPOCH" "$MIN_POINTS" "$TITLE_ONLY" "$FUZZY" "$COMPACT" "$UNTIL_EPOCH"
else
    if ! [[ "$STORY_COUNT" =~ ^[0-9]+$ ]] || ((STORY_COUNT < 1 || STORY_COUNT > 500)); then
        echo "Error: COUNT must be a number between 1 and 500" >&2
        echo "Try '${0##*/} --help' for more information." >&2
        exit 1
    fi
    show_stories "$STORY_COUNT" "$HOT_FILTER"
fi

exit 0
