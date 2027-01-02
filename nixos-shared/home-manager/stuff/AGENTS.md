# Welcome to ~/Stuff

Date-organized scratch and working directory tree.

This file is generated: it is a read-only symlink from nixos-config
(`nixos-shared/home-manager/stuff/AGENTS.md`), identical on every host.
Change it there and rebuild; an edit here cannot stick.

## Structure

```
~/Stuff/
  YYYY-MM/          ← month dirs, created automatically
    DD-name/         ← topic dirs made by hand (e.g. 17-some-project-or-topic/)
    DD-<host>/       ← default dir per machine (27-p1g8/, 27-p1/, 27-nuc/), created automatically
      autogen/       ← timer-written digests (sessions, friction, host health, calendar); read-only
      scheduled/     ← scheduled agents' reports and proposals (drafts, diffs), only they write here
      screenshots/   ← Flameshot saves here (on laptops); png, so it stays on that host
    DD-scratch/      ← the same, before 2026-09-27 (one machine, no host in the name)
  weeks/
    YYYY-Www/        ← ISO week dirs (2026-W41/), created automatically once the week is over; `stuff-week` prints the latest
  threads/          ← one file per long-running topic (job search, a problem to solve); rules below
    archive/         ← finished threads, moved here by Markus
  Today             ← symlink to today's `DD-<host>/`
```

## Guidelines for Agents

- **Don't create or rename `YYYY-MM/`, `DD-<host>/`, `DD-scratch/` or `weeks/YYYY-Www/` dirs** — these are managed automatically
- **Don't write `Today` yourself.** `stuff-today` is its only writer (run by `cdt`, Emacs
  and a daily timer)
- **Your output goes below `$(stuff-today --default)`**, today's `DD-<host>/`: per-day files
  directly in it, a project in a subdirectory, never a new `DD-name/`. The host in the name
  keeps machines from writing the same file (`nixos-p1` is tagged `p1`). The one exception:
  appending to a thread's `## Log`
- **Threads (`threads/<name>.md`)**: when a topic has one, that file is its state, not the
  newest day-dir file. Layout: `# Title`, an `Intent:` line, optional `Pace:`, a free-form
  main part, `## Log` last. Unless Markus asks for more:
  - Never create, rename, archive or move a thread. Propose one in your report as
    `Thread candidate: <name>, <intent>`
  - Append dated lines to `## Log`, nothing else: `- YYYY-MM-DD <what> → <your output's path
    below ~/Stuff>`. Any change above the log is a diff next to your other output
  - Every lead, option or source you add carries its URL
  - `Pace` is when to look: `daily` on every daily run, `weekly` on every weekly run, `monthly` once the newest log line
    (its date, not the file's mtime) is 3+ weeks old, `on news` only when something new
    turned up. No Pace: only when your task touches the topic. Log every look, also one that
    found nothing
  - `## Considered` lists options as option, verdict + month (`rejected 2026-09`,
    `postponed …`, `tried …`), reason, URL. Don't propose a listed option again unless
    something changed, and say what. Re-check `postponed` entries when Pace is due
  - At most one `Challenge: <option>, <new argument>` per thread and run, only for a
    `rejected` entry older than 6 months with no `Challenge:` log line for it in the last 6
    months; never for `rejected (final)`. The challenge is a log line either way
  - A problem thread whose problem is solved: the last log line names the winner; Markus
    archives it
- **When Markus answers or closes items of a scheduled report**, append one line per item
  to today's `DD-<host>/report-resolutions.md`, naming the report: later runs read it
  instead of asking again
- **Only notes and code reach the other machines.** Syncthing syncs `~/Stuff` between p1g8,
  p1 and nuc (and to the phone S26U, receive only), opt-in by extension: `@syncExtensions@`. Everything else
  (html, json, pdf, images, dumps) stays on the host that wrote it, and so do junk dirs
  (`node_modules`, `*venv*`, `.git`, `jadx*`, …) even for their `.md`, as do dirs named like a
  synced file (`repo.gradle.org/`, `x.md/`). Other types sync only below a `_sync-all-files/`
  dir (a report with its assets): keep it small, no scrapes, captures or downloads. The lists
  live in nixos-config (`nixos-shared/stuff-patterns.nix`); `.stignore` is generated, don't edit it
- **Give every HTML page below `_sync-all-files/` a `<meta name="description">`** (in its
  template, if it is built; name that `.html.in`, or it is listed too). `kb-index` lists them all in `_sync-all-files/pages.html`; without
  one the card falls back to the page's first paragraph. A dir with an `index.html` is one card
- **No two names that differ only in case** (`SOLVE.py` next to `solve.py`): the phone
  has case-insensitive storage, holds only one of them and reports the other as failed
- **Never put secrets in a synced type**: tokens, cookies and credentials go in `.env`,
  `*.cookies`, `*.json` or similar, which stay local (never below `_sync-all-files/`)
- **Deleting a dir deletes only its synced files elsewhere.** A host that still holds local
  non-synced files in it keeps the dir with those files in it
- **Start at [`llms.txt`](llms.txt)** — the generated navigation preamble (threads, months, recent activity, per-month indexes)

## Markdown tooling (treemd + fd)

`treemd` (markdown navigator/extractor), `fd` (file finder) and `rg` are on PATH:

- `treemd -l FILE` — list all headings (with `#` level markers)
- `treemd --tree FILE` — heading tree
- `treemd -s "Section Name" FILE` — extract one section
- `cat FILE | treemd -l -` — read from stdin
- `fd -t f "^pattern$" ~/Stuff` — find files (skips hidden dirs like `.kb/`)

Prefer these over `grep`/`sed` for navigating or slicing large structured markdown (the big reference docs, transcripts, and the dated `hn-daily.md` files). Example — cross-day index of every HN story heading:

```
fd -t f "^hn-daily\.md$" ~/Stuff | sort | while read f; do treemd -l "$f" | grep -E "\[[0-9]{7,9}\]"; done
```

## Knowledgebase index & search

The archive indexes itself — no database, no frontmatter required.

- **`llms.txt`** (root) — navigation preamble: active threads (title, Intent, last touched),
  month list, files touched in the last 7 days, links to each month's `INDEX.md`, and pointers
  to the tools below.
- **`YYYY-MM/INDEX.md`** — per-month index: every doc grouped by day dir, with a title and
  heading outline derived from cmark-gfm.
- **`.kb/series/<name>.md`** — cross-day index for any basename that recurs in ≥5 day dirs (not `autogen-*`).

All three are **generated** by `kb-index` — treat them as read-only (edits get overwritten).

```
kb-index          # rebuild llms.txt + all INDEX.md + series (<1s; idempotent, only rewrites changed files)
```

The generator is deterministic: it derives titles/outlines from headings only, and stamps
freshness from the newest source file's mtime — so re-running with no content change is a
no-op. Run it after adding or substantially editing notes.

**Full-text search** is just `rg`:

```
rg "search term" ~/Stuff                 # full-text across the archive
rg -l "term" --glob '*.md' ~/Stuff       # just the filenames that match
fd -e md . ~/Stuff/2026-06 | xargs rg "term"   # scope by month/day first
```

## Backup

`backup-stuff` mirrors `~/Stuff` to Google Drive (`Ablage/Backup/Stuff`) with `rclone sync`.
It runs on one designated host only and refuses elsewhere: a mirror from a host missing some
months would delete them from the backup. `backup-stuff --dry-run` first.
