#!/usr/bin/env bats
# hackernews' hn-cli.sh against synthetic fixtures. curl is stubbed on PATH,
# so nothing here touches the network. Fixture story 100 is built to tell the
# orderings apart: comments posted 101 < 102 < 103 < 104, HN ranks them
# 103, 101, 104, 102; 102 is deleted but keeps a live reply.

bats_require_minimum_version 1.5.0

setup() {
    bats_load_library bats-support
    bats_load_library bats-assert

    SCRIPT="$BATS_TEST_DIRNAME/../hackernews/scripts/hn-cli.sh"
    FIX="$BATS_TEST_DIRNAME/fixtures/hackernews"

    STUBS="$BATS_TEST_TMPDIR/stubs"
    mkdir -p "$STUBS"
    export FAKE_CURL_DIR="$BATS_TEST_TMPDIR/bodies"
    export FAKE_CURL_LOG="$BATS_TEST_TMPDIR/curl.log"
    mkdir -p "$FAKE_CURL_DIR"
    : > "$FAKE_CURL_LOG"

    # Fake curl: logs the URL and every --data-urlencode pair on one line,
    # answers from $FAKE_CURL_DIR/<route>, exit 22 (curl --fail) if absent.
    # Shebang from the real bash: no /usr/bin/env in the build sandbox.
    cat > "$STUBS/curl" <<EOF
#!$(command -v bash)
url=""; params=""
while [ \$# -gt 0 ]; do
    case "\$1" in
        --data-urlencode) params="\$params \$2"; shift 2 ;;
        --max-time) shift 2 ;;
        -*) shift ;;
        *) url="\$1"; shift ;;
    esac
done
echo "\$url\$params" >> "\$FAKE_CURL_LOG"
case "\$url" in
    *hn.algolia.com/api/v1/items/*) route="algolia-item-\${url##*/}" ;;
    *hn.algolia.com/api/v1/search*) route="algolia-search" ;;
    *firebaseio.com/v0/topstories.json) route="firebase-topstories" ;;
    *firebaseio.com/v0/item/*) id="\${url##*/}"; route="firebase-item-\${id%.json}" ;;
    *) route="unknown" ;;
esac
[ -f "\$FAKE_CURL_DIR/\$route" ] || exit 22
cat "\$FAKE_CURL_DIR/\$route"
EOF
    chmod +x "$STUBS/curl"
    export PATH="$STUBS:$PATH"
}

hn() {
    bash "$SCRIPT" "$@"
}

dive() {
    bash "$BATS_TEST_DIRNAME/../hackernews/scripts/dive-prompt.sh" --dir "$BATS_TEST_TMPDIR/dives" "$@"
}

answer() { # answer ROUTE FIXTURE
    install -m 0644 "$FIX/$2" "$FAKE_CURL_DIR/$1"  # store copies are read-only; tests re-answer a route
}

thread_fixture() {
    answer algolia-item-100 algolia-item-100.json
    answer firebase-item-100 firebase-item-100.json
}

# --- thread ------------------------------------------------------------------

@test "thread: top-level comments follow HN rank, not posting order" {
    thread_fixture
    run hn -t 100
    assert_success
    run grep -o '^▸ u[0-9]*' <<< "$output"
    assert_output $'▸ u103\n▸ u101\n▸ u104'
}

@test "thread: the -n budget takes every top-level comment before any reply" {
    thread_fixture
    run hn -t 100 -n 4
    assert_success
    assert_output --partial "showing 4 of 8"
    assert_output --partial "▸ u104 [104]"
    # first reply layer in ranked-parent order: 131 (under 103) before 111
    assert_output --partial "  ▸ u131 [131]"
    refute_output --partial "[111]"
    refute_output --partial "[1311]"
    assert_output --partial "[truncated: 4 deeper comments left out"
}

@test "thread: replies under a deleted comment stay reachable" {
    thread_fixture
    run hn -t 100
    assert_success
    assert_output --partial "  ▸ u121 [121]"
    refute_output --partial "[102]"
}

@test "thread: without HN rank it falls back to oldest first and says so" {
    answer algolia-item-100 algolia-item-100.json
    run hn -t 100
    assert_success
    assert_output --partial "oldest first (HN rank unavailable)"
    run grep -o '^▸ u[0-9]*' <<< "$output"
    assert_output $'▸ u101\n▸ u103\n▸ u104'
}

@test "thread: --since keeps new comments and shows ancestors as context" {
    thread_fixture
    run hn -t 100 --since @1800000000
    assert_success
    assert_output --partial "1 new since"
    assert_output --partial "▸ u103 [103] · 1970-01-01 00:50Z · (context)"
    assert_output --partial "    ▸ u1311 [1311]"
    refute_output --partial "[101]"
}

# --- search ------------------------------------------------------------------

@test "search: exact matching unless --fuzzy" {
    answer algolia-search search-empty.json
    run hn -s arc42
    assert_success
    run grep -c 'typoTolerance=false' "$FAKE_CURL_LOG"
    assert_output 1
    : > "$FAKE_CURL_LOG"
    run hn -s arc42 --fuzzy
    assert_success
    refute grep -q typoTolerance "$FAKE_CURL_LOG"
}

@test "search: filters become one numericFilters param plus title restriction" {
    answer algolia-search search-empty.json
    TZ=UTC run hn -s architecture --since @1700000000 --min-points 50 --title-only
    assert_success
    assert_output --partial "since 2023-11-14 22:13 UTC · points >= 50 · title only"
    run cat "$FAKE_CURL_LOG"
    assert_output --partial "numericFilters=created_at_i>=1700000000,points>=50"
    assert_output --partial "restrictSearchableAttributes=title"
    assert_output --partial "tags=story"
}

@test "search: --in comments prints hit, its story and a link, cleaned of HTML" {
    answer algolia-search search-comments.json
    run hn -s arc42 --in comments
    assert_success
    assert_output --partial "speedbird [555] · 2026-06-14 10:06Z"
    assert_output --partial "on: Software Architecture Guide (2019) [48524084]"
    assert_output --partial "Use a template like ARC42. Agents can review & index it: https://example.com/x"
    assert_output --partial "https://news.ycombinator.com/item?id=555"
    run grep -c 'tags=comment' "$FAKE_CURL_LOG"
    assert_output 1
}

@test "search: story hits are rendered from Firebase" {
    answer algolia-search search-stories.json
    answer firebase-item-200 firebase-item-200.json
    run hn -s arc42
    assert_success
    assert_output --partial "Documenting software architecture with arc42 (innoq.com) [200]"
    assert_output --partial "146 points"
}

@test "search: story-only filters are refused for comments, before any request" {
    run hn -s arc42 --in comments --min-points 5
    assert_failure
    assert_output --partial "--min-points works only on stories"
    run hn -s arc42 --in comments --title-only
    assert_failure
    assert_output --partial "--title-only works only on stories"
    [ ! -s "$FAKE_CURL_LOG" ]
}

@test "search: an empty query needs a time window, which becomes one numericFilters param" {
    run hn -s ""
    assert_failure
    assert_output --partial "cannot be empty without --since or --until"
    [ ! -s "$FAKE_CURL_LOG" ]
    answer algolia-search search-empty.json
    TZ=UTC run hn -s "" --since @1700000000 --until @1700086400
    assert_success
    assert_output --partial "since 2023-11-14 22:13 UTC · until 2023-11-15 22:13 UTC"
    run cat "$FAKE_CURL_LOG"
    assert_output --partial "numericFilters=created_at_i>=1700000000,created_at_i<1700086400"
}

@test "search: no hits explains that matching is exact" {
    answer algolia-search search-empty.json
    run hn -s nothing-matches
    assert_success
    assert_output --partial "Matching is exact. To widen: drop words or filters, or add --fuzzy"
}

@test "thread: a comment id is headed by its story, its own text first" {
    answer algolia-item-555 algolia-item-555.json
    answer firebase-item-48524084 firebase-item-48524084.json
    run hn -t 555
    assert_success
    assert_line --index 0 "# Software Architecture Guide (2019) [48524084] › comment by speedbird [555]"
    assert_output --partial "story: 95 points · laxmena · 38 comments · subthread: 2026-06-14 10:06Z · 1 replies"
    assert_output --partial "Use a template like ARC42."
    assert_output --partial "▸ reply [556]"
}

@test "thread: a comment id still works when its story can't be fetched" {
    answer algolia-item-555 algolia-item-555.json
    run hn -t 555
    assert_success
    assert_line --index 0 "# ? [48524084] › comment by speedbird [555]"
}

@test "search: --compact prints one line per hit, without Firebase" {
    answer algolia-search search-comments.json
    run hn -s arc42 --in comments --compact
    assert_success
    assert_output --partial "  1 speedbird [555] · 2026-06-14 · on: Software Architecture Guide (2019) [48524084] · Use a template like ARC42."
    answer algolia-search search-stories.json
    run hn -s arc42 --compact
    assert_success
    assert_output --partial "  1 Documenting software architecture with arc42 [200] · 146 pts · 32 comments · 2022-08-05"
    refute grep -q firebaseio "$FAKE_CURL_LOG"
}

# --- delta -------------------------------------------------------------------

@test "delta: an id cited only in a dive body is new; movers need more than +50/+30" {
    answer firebase-topstories topstories.json
    for id in 300 400 500; do answer "firebase-item-$id" "firebase-item-$id.json"; done
    run hn --delta "$FIX/delta-daily.md" 3
    assert_success
    assert_output --partial "| [Only cited as a comment](https://news.ycombinator.com/item?id=400) | 20 | 3 | 400 |  |"
    assert_output --partial "| [Gains 51 points](https://news.ycombinator.com/item?id=300) | 100/10 | 151/10 | +51/+0 |"
    refute_output --partial "item?id=500"
}

# --- dive-prompt -------------------------------------------------------------

@test "dive-prompt: fills every placeholder and points the dive at its out file" {
    answer firebase-item-300 firebase-item-300.json
    run dive --check 2 300
    assert_success
    assert_output "$BATS_TEST_TMPDIR/dives/300.prompt.md"
    run cat "$output"
    refute_output --partial "{{"
    assert_output --partial "## Gains 51 points [300]"
    assert_output --partial "curl -sL 'https://example.com/300'"
    assert_output --partial "dive @ check 2"
    assert_output --partial "\`ai-agents\`"
    assert_output --partial "\`$BATS_TEST_TMPDIR/dives/300.out.md\` holds only the document"
}

@test "dive-prompt: no article url drops the fetch task and the domain link" {
    answer firebase-item-601 firebase-item-601.json
    run dive --check 1 601
    assert_success
    run cat "$output"
    refute_output --partial "{{"
    refute_output --partial "Fetch the article"
    refute_output --partial "bare.domain"
    assert_output --partial 'Ask HN: What does "done" mean? [601]'
    assert_line --regexp '^1\. Fetch the full thread'
    assert_line --regexp '^3\. Collect every outbound link'
}

@test "dive-prompt: --collect appends in argument order, or nothing if one is missing" {
    mkdir -p "$BATS_TEST_TMPDIR/dives"
    echo "## B [2]" > "$BATS_TEST_TMPDIR/dives/2.out.md"
    printf '# daily\n## Check 1\n' > "$BATS_TEST_TMPDIR/daily.md"
    run dive --collect "$BATS_TEST_TMPDIR/daily.md" 1 2
    assert_failure
    assert_output --partial "1.out.md"
    run cat "$BATS_TEST_TMPDIR/daily.md"
    assert_output $'# daily\n## Check 1'
    echo "## A [1]" > "$BATS_TEST_TMPDIR/dives/1.out.md"
    run dive --collect "$BATS_TEST_TMPDIR/daily.md" 2 1
    assert_success
    run cat "$BATS_TEST_TMPDIR/daily.md"
    assert_output $'# daily\n## Check 1\n\n## B [2]\n\n## A [1]'
}

@test "dive-prompt: --chase fills the chase template, the lead verbatim" {
    answer firebase-item-300 firebase-item-300.json
    run dive --chase 2 --slug jbellis 300 <<< $'- jbellis: {{odd}} & \\1 lead\n  https://example.com/x'
    assert_success
    assert_output "$BATS_TEST_TMPDIR/dives/chase-jbellis.prompt.md"
    run cat "$output"
    refute_output --partial "{{LEAD}}"
    refute_output --partial "{{SLUG}}"
    assert_output --partial "From the dive on \"Gains 51 points\""
    assert_output --partial $'- jbellis: {{odd}} & \\1 lead\n  https://example.com/x'
    assert_output --partial "mktemp -d -t chase-jbellis."
    assert_output --partial "chase @ check 2"
    assert_output --partial "\`$BATS_TEST_TMPDIR/dives/chase-jbellis.out.md\` holds only the document"
}

@test "dive-prompt: --chase needs a slug, one story and a lead on stdin" {
    answer firebase-item-300 firebase-item-300.json
    run dive --chase 1 300 <<< "lead"
    assert_failure
    assert_output --partial "--slug SLUG is required"
    run dive --chase 1 --slug Bad_Slug 300 <<< "lead"
    assert_failure
    run dive --chase 1 --slug x 300 301 <<< "lead"
    assert_failure
    assert_output --partial "exactly one story id"
    run dive --chase 1 --slug x 300 <<< "   "
    assert_failure
    assert_output --partial "empty lead"
    run dive --check 1 chase-x
    assert_failure
    assert_output --partial "for --collect only"
}

@test "dive-prompt: --chase --lead takes the K-th entry of the dive's Leads" {
    answer firebase-item-300 firebase-item-300.json
    mkdir -p "$BATS_TEST_TMPDIR/dives"
    printf '## A [300]\n\n### Card\n\n- card\n\n### Leads\n\n- one\n  https://example.com/1\n- two {{odd}}\n  https://example.com/2\n\n### Discussion\n\n- talk\n' \
        > "$BATS_TEST_TMPDIR/dives/300.out.md"
    run dive --chase 1 --slug two --lead 2 300
    assert_success
    run cat "$output"
    assert_output --partial $'item?id=300):\n\n- two {{odd}}\n  https://example.com/2\n\nThe lead is'
    run dive --chase 1 --slug two --lead 3 300
    assert_failure
    assert_output --partial "no lead 3"
    assert [ -s "$BATS_TEST_TMPDIR/dives/300.out.md" ]
}

@test "dive-prompt: --collect takes chase stems and refuses reference-style links" {
    mkdir -p "$BATS_TEST_TMPDIR/dives"
    printf '# daily\n## Check 1\n' > "$BATS_TEST_TMPDIR/daily.md"
    echo "## A [1]" > "$BATS_TEST_TMPDIR/dives/1.out.md"
    printf '## x: y: lead chase [1]\nsee [code][repo]\n\n[repo]:\n  https://example.com\n' \
        > "$BATS_TEST_TMPDIR/dives/chase-x.out.md"
    run dive --collect "$BATS_TEST_TMPDIR/daily.md" 1 chase-x
    assert_failure
    assert_output --partial "chase-x.out.md: 4:[repo]:"
    run cat "$BATS_TEST_TMPDIR/daily.md"
    assert_output $'# daily\n## Check 1'
    echo "## x: y: lead chase [1]" > "$BATS_TEST_TMPDIR/dives/chase-x.out.md"
    run dive --collect "$BATS_TEST_TMPDIR/daily.md" 1 chase-x
    assert_success
    run cat "$BATS_TEST_TMPDIR/daily.md"
    assert_output $'# daily\n## Check 1\n\n## A [1]\n\n## x: y: lead chase [1]'
}

@test "dive-prompt: --collect prints heading, Card, Leads, Cited Papers and Corrections of each section" {
    mkdir -p "$BATS_TEST_TMPDIR/dives"
    printf '# daily\n## Check 1\n' > "$BATS_TEST_TMPDIR/daily.md"
    printf '## A [1]\nmeta\n### Card\ncard\n### Leads\n- lead\n### Discussion\n- talk\n### Cited Papers & Research\n- paper\n### Meta\nm\n' \
        > "$BATS_TEST_TMPDIR/dives/1.out.md"
    printf '## x: y: lead chase [1]\n### Card\nverdict\n### Corrections to the lead\n- fix\n### Links\n- l\n' > "$BATS_TEST_TMPDIR/dives/chase-x.out.md"
    run dive --collect "$BATS_TEST_TMPDIR/daily.md" 1 chase-x
    assert_success
    assert_output "appended 2 sections to $BATS_TEST_TMPDIR/daily.md
"$'\n## A [1]\n### Card\ncard\n### Leads\n- lead\n### Cited Papers & Research\n- paper\n\n## x: y: lead chase [1]\n### Card\nverdict\n### Corrections to the lead\n- fix'
}

@test "dive-prompt: --collect prints each theme's first comment and every ⭐ one" {
    mkdir -p "$BATS_TEST_TMPDIR/dives"
    printf '# daily\n## Check 1\n' > "$BATS_TEST_TMPDIR/daily.md"
    cat > "$BATS_TEST_TMPDIR/dives/1.out.md" <<'EOF'
## A [1]

### Discussion

- 🔴 Theme · dominant

#### 🔴 Theme · dominant

- first: point
  https://example.com/1
  - reply: dropped
- second: dropped
  - ⭐ nested: kept
    https://example.com/2
- ⭐ star: kept
  > quote
  - detail: kept
- Unanswered: dropped

#### 🟢 Other · minor

- other: point

### Article

- dropped
EOF
    run dive --collect "$BATS_TEST_TMPDIR/daily.md" 1
    assert_success
    assert_output "appended 1 sections to $BATS_TEST_TMPDIR/daily.md
"$'\n## A [1]\n### Discussion\n#### 🔴 Theme · dominant\n- first: point\n  https://example.com/1\n  - ⭐ nested: kept\n    https://example.com/2\n- ⭐ star: kept\n  > quote\n  - detail: kept\n#### 🟢 Other · minor\n- other: point'
}
