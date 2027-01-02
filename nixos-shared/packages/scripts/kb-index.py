"""kb-index: llms.txt, YYYY-MM/INDEX.md and .kb/series/<name>.md for ~/Stuff.

Output is a pure function of the notes: stamps are newest-mtime, not wall-clock
(except the 7-day "recent" list), and unchanged files are never rewritten, so
Syncthing only ships real changes. Headings come from cmark-gfm via lxml; fd
lists the files so .gitignore rules apply.
"""

import locale
import os
import re
import subprocess
import sys
import tempfile
import time
from collections import Counter, defaultdict
from concurrent.futures import ProcessPoolExecutor
from datetime import datetime, timezone

import cmarkgfm
import lxml.html

FD = "@fd@"
KB_PAGES = "@kbPages@"
EXCLUDES = ["-E", ".git", "-E", "node_modules", "-E", ".kb", "-E", "INDEX.md"]
MONTH_RE = re.compile(r"^[0-9]{4}-[0-9]{2}$")
# threads/archive/ holds finished threads; only the active ones are listed.
THREAD_RE = re.compile(r"^threads/[^/]*\.md$")
# Safe mode: raw HTML becomes a comment, which text_content() skips, so
# `# Finding: <short headline>` reads `Finding:` as in treemd. Unsafe passed a stray
# `</html>` through and lxml dropped every heading after it.
CMARK_OPTS = 0


def fd(*args):
    out = subprocess.run([FD, *args], check=True, capture_output=True, text=True).stdout
    return [p.removeprefix("./") for p in out.splitlines() if p]


def iso(epoch):
    return datetime.fromtimestamp(epoch, timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def strip_frontmatter(src):
    """treemd's frontmatter_range: an opening `---` line through the first line
    that is exactly `---` or `...`; cmark would read it as a rule plus heading."""
    body = src.removeprefix("\ufeff")
    lines = body.splitlines(keepends=True)
    if not lines or lines[0].rstrip() != "---":
        return src
    for i, line in enumerate(lines[1:], 1):
        if line.rstrip() in ("---", "..."):
            return "".join(lines[i + 1:])
    return src


def headings(path):
    """(first H1 or None, [H2 texts]) as treemd -l reports them.

    cmark-gfm (C) renders, lxml reads the heading text back: ~1.5s for ~60MB of
    notes, where pure-Python markdown-it-py needed ~8s for the block parse alone.
    """
    try:
        with open(path, encoding="utf-8", errors="replace") as fh:
            src = fh.read()
    except OSError:
        return None, []
    html = cmarkgfm.github_flavored_markdown_to_html(strip_frontmatter(src), options=CMARK_OPTS)
    if not html.strip():
        return None, []
    h1, h2s = None, []
    for el in lxml.html.fromstring(html).iter("h1", "h2"):
        if el.tag == "h1":
            if h1 is None:
                h1 = el.text_content().replace("\n", " ").strip()
        else:
            h2s.append(el.text_content().replace("\n", " ").strip())
    return h1, h2s


def intent(path):
    """A thread's `Intent:` line, from the raw text above its first `##`: cmark
    folds title, Intent and Pace into one paragraph."""
    try:
        with open(path, encoding="utf-8", errors="replace") as fh:
            for line in fh:
                if line.startswith("## "):
                    break
                if line.startswith("Intent:"):
                    return line.removeprefix("Intent:").strip() or None
    except OSError:
        pass
    return None


def humanize(name):
    return name.translate(str.maketrans("_-", "  "))


class Kb:
    def __init__(self):
        # Locale collation, as the shell version's `sort` (case-folded under en_US).
        self.all_md = sorted(fd("-e", "md", ".", *EXCLUDES), key=locale.strxfrm)
        self.mtime = {f: int(os.lstat(f).st_mtime) for f in self.all_md}
        # Read+parse is ~2.6s single-threaded over ~60MB of notes, all of it per file.
        with ProcessPoolExecutor() as pool:
            self.heads = dict(zip(self.all_md, pool.map(headings, self.all_md, chunksize=32)))

    def title(self, f):
        h1 = self.heads[f][0] if f in self.heads else headings(f)[0]
        return h1 if h1 else humanize(os.path.basename(f).removesuffix(".md"))

    def outline(self, f):
        return "".join(f"    - {h}\n" for h in self.heads[f][1][:6])

    def dir_title(self, d):
        readme = os.path.join(d, "README.md")
        t = headings(readme)[0] if os.path.isfile(readme) else None
        return t if t else humanize(os.path.basename(d))

    def stamp(self, files):
        return iso(max((self.mtime.get(f, 0) for f in files), default=0))


def write_if_changed(dest, text):
    data = text.encode()
    try:
        with open(dest, "rb") as fh:
            if fh.read() == data:
                return
    except FileNotFoundError:
        pass
    # 0600 like the mktemp+mv it replaces, so existing files keep their mode.
    fd_, tmp = tempfile.mkstemp(prefix=".kbindex.", dir=os.path.dirname(dest) or ".")
    with os.fdopen(fd_, "wb") as fh:
        fh.write(data)
    os.replace(tmp, dest)
    print(f"  wrote {dest}", file=sys.stderr)


def recent_key(f):
    parts = f.split("/")
    if len(parts) == 1:
        return "."
    return "/".join(parts[:-1][:3])


def dated(f):
    parts = f.split("/")
    return len(parts) >= 3 and MONTH_RE.match(parts[0]) is not None


def autogen(f):
    """Timer output (AGENTS.md: autogen/). Every day dir of every host has the
    same few, so listed like notes they were half of "Recently updated"
    (74 of 147 lines, 2027-01-02) and five series of tables nobody opened."""
    return os.path.basename(f).startswith("autogen-")


def main():
    locale.setlocale(locale.LC_ALL, "")
    os.chdir(os.environ.get("KB_ROOT") or os.path.expanduser("~/Stuff"))
    kb = Kb()
    all_md = kb.all_md
    stamp = iso(max(kb.mtime.values(), default=0))

    day_dirs = defaultdict(set)
    for f in all_md:
        if dated(f) and not f.endswith("/README.md"):
            p = f.split("/")
            day_dirs[p[-1]].add(f"{p[0]}/{p[1]}")
    series = sorted((b for b, ds in day_dirs.items() if len(ds) >= 5 and not autogen(b)), key=locale.strxfrm)
    is_series = set(series)

    months = sorted(e.name for e in os.scandir(".") if e.is_dir() and not e.name.startswith(".") and MONTH_RE.match(e.name))
    for m in months:
        files = [f for f in all_md if f.startswith(m + "/")]
        out = [f"# Index — {m}\n\n",
               "> Auto-generated by `kb-index` — do not edit by hand.\n",
               f"> Data current through {kb.stamp(files)} · {len(files)} files. Headings derived via cmark-gfm.\n\n"]
        prev = ""
        for f in files:
            rel = f[len(m) + 1:]
            day = rel.split("/")[0]
            if day != prev:
                out.append(f"\n## {day}\n\n")
                prev = day
            out.append(f"- **[{rel}]({rel})** — {kb.title(f)}\n")
            if os.path.basename(f) not in is_series and not autogen(f):
                out.append(kb.outline(f))
        write_if_changed(f"{m}/INDEX.md", "".join(out))

    if series:
        os.makedirs(".kb/series", exist_ok=True)
    for b in series:
        name = b.removesuffix(".md")
        files = [f for f in all_md if dated(f) and os.path.basename(f) == b]
        out = [f"# Series — {name}\n\n",
               "> Auto-generated by `kb-index` — do not edit by hand.\n",
               f"> Data current through {kb.stamp(files)} · {len(files)} occurrences, oldest first. Full `##` headings per day.\n"]
        for f in files:
            h1, h2s = kb.heads[f]
            out.append(f"\n## [{f}](../../{f}) — {h1 or os.path.basename(f)}\n\n")
            out.extend(f"- {h}\n" for h in h2s)
        write_if_changed(f".kb/series/{name}.md", "".join(out))

    if os.path.isdir(".kb/series"):
        for old in sorted(os.listdir(".kb/series")):
            if old.endswith(".md") and old not in is_series:
                os.unlink(f".kb/series/{old}")
                print(f"  removed .kb/series/{old}", file=sys.stderr)

    os.makedirs("_sync-all-files", exist_ok=True)
    pages = subprocess.run([KB_PAGES, "."], check=True, capture_output=True, text=True).stdout
    write_if_changed("_sync-all-files/pages.html", pages)

    cutoff = time.time() - 7 * 86400
    recent = [f for f in all_md if os.lstat(f).st_mtime > cutoff]
    root_docs = sorted((f for f in fd("-e", "md", "-d", "1", ".") if f not in ("INDEX.md", "llms.md")), key=locale.strxfrm)
    evergreen = [f for f in all_md if re.match(r"^evergreen/[^/]*\.md$", f)]
    threads = [f for f in all_md if THREAD_RE.match(f)]

    o = ["# ~/Stuff — Knowledge Base Navigation\n\n",
         "> Auto-generated by `kb-index` — do not edit by hand.\n",
         f"> Data current through {stamp} · {len(all_md)} markdown files.\n\n",
         "Date-organized personal knowledgebase: `YYYY-MM/DD-name/` working dirs.\n",
         "Start here, then drill into a month's `INDEX.md`.\n\n"]
    if threads:
        o.append("## Threads (long-running topics, the state of each; rules in AGENTS.md)\n\n")
        for f in threads:
            why = intent(f)
            o.append(f"- [{kb.title(f)}]({f}){f' — {why}' if why else ''} · touched {iso(kb.mtime[f])[:10]}\n")
        o.append("\n")
    o += ["## Navigate (treemd, fd, rg are on PATH)\n\n",
          '- Headings of a file:  `treemd -l FILE`  (`--tree` hierarchy, `-s "Sec" FILE` to extract)\n',
          "- Find files:          `fd -e md PATTERN ~/Stuff`\n",
          '- Full-text search:    `rg "term" ~/Stuff`\n',
          "- Re-index:            `kb-index`\n",
          "- HTML pages:          [_sync-all-files/pages.html](_sync-all-files/pages.html)\n\n"]
    if evergreen:
        o.append("## Evergreen (curated reference docs)\n\n")
        for f in evergreen:
            o.append(f"- [{f}]({f}) — {kb.title(f)}\n")
            o.append(kb.outline(f))
        o.append("\n")
    o.append("## Months\n\n")
    for m in months:
        n = sum(1 for f in all_md if f.startswith(m + "/"))
        o.append(f"- [{m}]({m}/INDEX.md) — {n} files\n")
    if series:
        o.append("\n## Series (recurring files with cross-day indexes)\n\n")
        for b in series:
            n = sum(1 for f in all_md if dated(f) and os.path.basename(f) == b)
            o.append(f"- [{b[:-3]}](.kb/series/{b[:-3]}.md) — {n} occurrences\n")
    if recent:
        o.append("\n## Recently updated (last 7 days)\n\n")
        timer = [f for f in recent if autogen(f)]
        if timer:
            dirs = len({os.path.dirname(f) for f in timer})
            o.append(f"- `YYYY-MM/DD-<host>/autogen/` — timer-written digests ({len(timer)} recent files in {dirs} day dirs)\n")
        recent = [f for f in recent if not autogen(f)]
        # Groups with >5 recent files collapse to one line at their first member.
        count = Counter(recent_key(f) for f in recent)
        emitted = set()
        for f in recent:
            k = recent_key(f)
            if k != "." and count[k] > 5:
                if k not in emitted:
                    o.append(f"- [{k}/]({k}/) — {kb.dir_title(k)} ({count[k]} recent files)\n")
                    emitted.add(k)
            else:
                o.append(f"- [{f}]({f}) — {kb.title(f)}\n")
    if os.path.isfile("OVERVIEW.md"):
        o.append("\n## Curated highlights\n\n"
                 "See [OVERVIEW.md](OVERVIEW.md) for the hand-written narrative (cross-cutting\n"
                 "threads, standout projects). It is curated and may lag this generated index.\n")
    if root_docs:
        o.append("\n## Root documents\n\n")
        for f in root_docs:
            o.append(f"- [{f}]({f}) — {kb.title(f)}\n")
    write_if_changed("llms.txt", "".join(o))
    print(f"kb-index: {len(all_md)} files, current through {stamp}", file=sys.stderr)


if __name__ == "__main__":
    main()
