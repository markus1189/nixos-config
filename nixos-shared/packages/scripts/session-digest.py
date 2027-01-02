"""Daily digest of this host's Claude Code sessions, from the transcripts.

session-digest --write --host TAG
    (over)write ~/Stuff/YYYY-MM/DD-TAG/autogen/autogen-session-digest.md
    for today, yesterday and the start day of every session changed since
    yesterday, each only if its content changed
session-digest [--date D | --days N]
    print one day (default today) or the last N days
"""

import argparse
import collections
import functools
import json
import os
import re
import subprocess
import sys
from datetime import date, datetime, time, timedelta
from pathlib import Path

# Replaced with a store path by the Nix build.
GIT = "@git@"
if GIT.startswith("@"):
    GIT = "git"

FILE_NAME = "autogen-session-digest.md"
IDLE = timedelta(
    minutes=5
)  # longer gaps between records count as away, not working
ROLLUP_MIN = (
    5  # a day with fewer sessions gets no project/cost/recurring tables
)
ACK = re.compile(
    r"^(ok(ay)?|yes|ja|jo|y|next|weiter|go( on)?|approved?|continue|do it"
    r"|passt|lgtm|works"
    r"|perfect|thanks?|danke|nice|good)\b\W*$",
    re.I,
)
# Built-in commands that set up the session rather than say what it is about.
SETUP = {
    "/model",
    "/clear",
    "/output-style",
    "/effort",
    "/fast",
    "/config",
    "/resume",
    "/compact",
    "/login",
    "/mcp",
    "/permissions",
    "/cost",
    "/status",
    "/context",
    "/rename",
    "/color",
}
SLASH = re.compile(
    r"<command-name>(.*?)</command-name>.*?<command-args>(.*?)</command-args>",
    re.S,
)
BARE_SLASH = re.compile(r"<command-name>(.*?)</command-name>")
PASTE = re.compile(r"<pasted_content[^>]*>.*?(</pasted_content>|$)", re.S)
REMINDER = re.compile(r"<system-reminder>.*?</system-reminder>", re.S)
INTERRUPTED = "[Request interrupted"
MARGINAL = "My annotations on your last message, from marginal"
FILLER = re.compile(
    r"^(I've now|I have now|I now|Now I|Ich habe jetzt|Jetzt|Gern"
    r"|You're welcome"
    r"|Du hast also|Let me|Okay|OK|Got it|Alright|Sure)\b",
    re.I,
)
COMMIT_OUT = re.compile(
    r"^\[[^\]\s]+ ([0-9a-f]{7,})\] (.*)$", re.M
)  # `git commit` stdout; -q prints none
GIT_COMMIT = re.compile(
    r"\bgit\b[^|;&\n]*?\scommit\b(?![^|;&]*--dry-run)"
)
CHDIR = re.compile(
    r"(?:^|[;&|(\n]|\b(?:then|do)\b)\s*cd\s+(?P<cd>[^\s;&|)]+)"
    r"|\bgit\b[^|;&\n]*?\s-C\s+(?P<git>\S+)"
)
SCRATCH = re.compile(r"^/tmp/claude-\d+/|/\.claude/jobs/")
NOT_FOUND = "(not found now)"
# A written digest, read back: a card's line of facts opens with the session
# ID, its commits follow. Files from before 2026-12-30 end a commit line
# with "(+N earlier)".
STORED_ID = re.compile(r"^`([0-9a-f-]{36})` · ")
STORED_COMMIT = re.compile(r"^- ⎇ `([0-9a-f]{7,40})` (.*)$")
STORED_TAIL = re.compile(
    r"(?: \(was `[0-9a-f]+`\)| \*\*\[unpushed\]\*\*| \(\+\d+ earlier\)"
    rf"| {re.escape(NOT_FOUND)})+$"
)
ARTIFACT_URL = "https://claude.ai/artifact/"
PAGES = "mcp__claude-artifacts__"
PUBLISH = {
    PAGES + tool
    for tool in (
        "publish_files",
        "publish_version",
        "edit_version",
        "create_from_type",
    )
}
DOCS = "mcp__claude_ai_Claude_Docs__"
# Docs address a doc by its frame slug (a UUID) or by the id in its URL.
UUID = re.compile(r"^[0-9a-f]{8}-[0-9a-f]{4}-")
# (key, per-response usage field, cost-state modelUsage field)
TOKEN_FIELDS = (
    ("in", "input_tokens", "inputTokens"),
    ("out", "output_tokens", "outputTokens"),
    ("cache_read", "cache_read_input_tokens", "cacheReadInputTokens"),
    ("cache_write", "cache_creation_input_tokens", "cacheCreationInputTokens"),
)


# --- transcript --------------------------------------------------------------


def records(path):
    with open(path, errors="replace") as f:
        for line in f:
            try:
                yield json.loads(line)
            except ValueError:
                pass


def when(ts):
    return datetime.fromisoformat(ts.replace("Z", "+00:00")).astimezone()


def text_of(content):
    if isinstance(content, str):
        return content
    return "\n".join(
        b.get("text", "")
        for b in content or []
        if isinstance(b, dict) and b.get("type") == "text"
    )


def oneline(s):
    return " ".join(s.split())


def prompt_text(raw):
    """What the user typed, or None for injected context and setup commands,
    guessed from the text."""
    txt = raw.strip()
    if m := SLASH.search(txt):
        txt = f"{m[1]} {m[2]}".strip()
    if not txt or txt.startswith("<"):
        return None
    if txt.split()[0] in SETUP:
        return None
    if txt.startswith(MARGINAL):
        return "[marginal annotations]"
    return oneline(PASTE.sub("[paste] ", txt))


def typed_prompt(raw, image):
    """A record Claude Code marked as typed, as the digest shows it."""
    txt = raw.strip()
    if m := SLASH.search(txt) or BARE_SLASH.search(txt):
        txt = " ".join(filter(None, m.groups()))
    txt = oneline(PASTE.sub("[paste] ", REMINDER.sub("", txt)))
    return txt or ("[image]" if image else None)


def prompt_of(raw, kind, image, marked):
    """What the user typed, or None. Claude Code marks a typed record with
    origin.kind "human"; up to a transcript's first one (older versions
    and some phone sessions write none) the text decides. Measured
    2027-01-02 on p1g8's 2292 transcripts with the mark: the text alone
    counted 204 teammate messages and 388 interrupt markers as prompts and
    missed 294 skill calls without arguments, 58 prompts opening with a
    paste and 26 images, which dropped 40 sessions."""
    if not marked or kind == "plugin":
        return prompt_text(raw)
    if kind == "human":
        return typed_prompt(raw, image)
    if kind is None and "<command-name>" in raw:  # built-ins like /goal
        return prompt_text(raw)
    return None


def commit_dirs(cmd, cwd):
    """Where a shell command's `git commit` can have run: the session's dir
    and every `cd` and `git -C` target."""
    dirs = [cwd]
    for m in CHDIR.finditer(cmd):
        d = (m["cd"] or m["git"]).strip("\"'")
        d = re.sub(r"^(~|\$HOME)(?=/|$)", str(Path.home()), d)
        if "$" in d:  # other variables are unknown here
            continue
        d = os.path.normpath(os.path.join(cwd, d))
        dirs.append(d)
        if m["cd"]:
            cwd = d
    return dirs


def unquoted(s):
    """Shell escapes dropped, so a subject compares equal to its quoted
    form in a command."""
    return s.replace("'\\''", "'").replace("\\", "")


def parse(path):
    """What the digest shows about one session; None without a typed prompt."""
    agents = sorted((path.parent / path.stem / "subagents").glob("*.jsonl"))
    s = dict(
        id=path.stem,
        title=None,
        name=None,
        cwd=None,
        branch=None,
        cost=None,
        model_usage=None,
        headless=False,
        prompts=[],
        replies=[],
        last_kind=None,
        files=[],
        tools=collections.Counter(),
        usage={},
        ts=[],
        commit_calls=[],
        artifacts={},
        docs={},
        doc_urls={},
        agents=len(agents),
    )
    pending, calls, marked = {}, {}, False
    for r in records(path):
        t = r.get("type")
        if r.get("timestamp"):
            s["ts"].append(when(r["timestamp"]))
        if t == "ai-title":
            s["title"] = r.get("aiTitle") or s["title"]
        elif t == "custom-title":
            s["name"] = r.get("customTitle") or s["name"]
        elif t == "cost-state":
            s["cost"] = r.get("totalCostUSD", s["cost"])
            s["model_usage"] = r.get("modelUsage") or s["model_usage"]
        if t not in ("user", "assistant") or r.get("isSidechain"):
            continue
        # Scheduled agents start via `claude --bg` and record entrypoint cli;
        # entrypoint sdk-cli is the phone app, typed by hand.
        s["headless"] |= r.get("sessionKind") == "bg"
        s["cwd"] = r.get("cwd") or s["cwd"]
        s["branch"] = r.get("gitBranch") or s["branch"]
        msg = r.get("message") or {}
        if t == "assistant" and msg.get("usage"):
            s["usage"][msg.get("id")] = (
                msg.get("model"),
                msg["usage"],
            )  # one response spans several records
        content = msg.get("content")
        for b in content if isinstance(content, list) else []:
            if not isinstance(b, dict):
                continue
            if b.get("type") == "tool_use":
                name, inp = b.get("name"), b.get("input") or {}
                s["tools"][name] += 1
                fp = (
                    inp.get("file_path")
                    if name in ("Edit", "Write", "NotebookEdit")
                    else None
                )
                if fp and fp not in s["files"]:
                    s["files"].append(fp)
                if name == "Bash" and GIT_COMMIT.search(
                    cmd := inp.get("command", "")
                ):
                    pending[b.get("id")] = dict(
                        cmd=unquoted(cmd),
                        dirs=commit_dirs(cmd, s["cwd"] or "."),
                        start=s["ts"][-1],
                    )
                elif (
                    name == "Artifact"
                    or name in PUBLISH
                    or name.startswith(DOCS)
                ):
                    calls[b.get("id")] = (name, inp)
            elif b.get("type") == "tool_result" and (
                call := calls.pop(b.get("tool_use_id"), None)
            ):
                track_artifact(s, *call, b, r)
            elif b.get("type") == "tool_result" and (
                call := pending.pop(b.get("tool_use_id"), None)
            ):
                call |= dict(out=text_of(b.get("content")), end=s["ts"][-1])
                s["commit_calls"].append(call)
        # A compaction summary is a user record nobody typed.
        if r.get("isMeta") or r.get("isCompactSummary"):
            continue
        if t == "user":
            raw = text_of(content)
            kind = (r.get("origin") or {}).get("kind")
            marked |= kind == "human"
            image = isinstance(content, list) and any(
                isinstance(b, dict) and b.get("type") == "image"
                for b in content
            )
            if (p := prompt_of(raw, kind, image, marked)) is not None:
                s["prompts"].append(p)
                s["last_kind"] = "user"
            elif raw.startswith(INTERRUPTED):  # no prompt, but no reply
                s["last_kind"] = "user"
        elif txt := text_of(content).strip():
            s["replies"].append(txt)
            s["last_kind"] = "assistant"
    if not s["ts"] or not s["prompts"]:
        return None
    if not s["model_usage"]:
        for agent in agents:
            for r in records(agent):
                msg = r.get("message") or {}
                if r.get("type") == "assistant" and msg.get("usage"):
                    s["usage"][msg.get("id")] = (
                        msg.get("model"),
                        msg["usage"],
                    )
    resolve_docs(s)
    s["title"] = s["name"] or s["title"]
    s["ts"].sort()
    s["start"] = s["ts"][0]
    gaps = (b - a for a, b in zip(s["ts"], s["ts"][1:]))
    s["active"] = (
        sum((g for g in gaps if g < IDLE), timedelta()).total_seconds() / 60
    )
    s["tokens"] = tokens(s)
    s["project"] = project(s["cwd"]) if s["cwd"] else path.parent.name
    return s


def docs_result(content):
    """The JSON object a Claude Docs result holds, past any notice line."""
    txt = text_of(content)
    try:
        d = json.JSONDecoder().raw_decode(txt, txt.index("{"))[0]
    except ValueError:
        return {}
    return d if isinstance(d, dict) else {}


def track_artifact(s, name, inp, result, record):
    """Pages published and docs created or edited. Any Docs result with a
    frame, reads included, maps that doc's ids to its URL."""
    if result.get("is_error"):
        return
    if name == "Artifact":
        tur = record.get("toolUseResult")
        if (
            inp.get("action") not in (None, "publish")
            or inp.get("asset")
            or not isinstance(tur, dict)
            or not tur.get("url")
        ):
            return
        a = s["artifacts"].setdefault(
            tur["url"],
            dict(kind="page", url=tur["url"], title=None, new=False, v=None),
        )
        a["title"] = tur.get("title") or a["title"]
        # A page made from a type has no seq; its first file publish
        # already says updated.
        a["new"] |= tur.get("updated") is False or bool(
            tur.get("created_from_type")
        )
        a["v"] = tur.get("seq") or a["v"]
        return
    d = docs_result(result.get("content"))
    if name in PUBLISH:
        if url := d.get("url"):
            a = s["artifacts"].setdefault(
                url, dict(kind="page", url=url, title=None, new=False, v=None)
            )
            a["title"] = d.get("title") or a["title"]
            # The slug names the page to republish, or the type to copy.
            a["new"] |= name.endswith("create_from_type") or not inp.get(
                "slug"
            )
            a["v"] = d.get("seq") or a["v"]
        return
    if d.get("verdict") != "allow":
        return
    frame = d.get("frame") or {}
    if url := frame.get("url"):
        s["doc_urls"][url.rsplit("/", 1)[-1]] = url
        if frame.get("slug"):
            s["doc_urls"][frame["slug"]] = url
    container = inp.get("container") or {}
    tool = name.removeprefix(DOCS)
    if tool == "batch" and "create" in container:
        key, title = frame.get("slug"), container["create"].get("name")
    elif tool in ("batch", "update") and container.get("id"):
        key, title = container["id"], None
    else:
        return
    if not key:
        return
    doc = s["docs"].setdefault(key, dict(title=None, new=False, v=None))
    doc["title"] = title or doc["title"]
    doc["new"] |= title is not None
    doc["v"] = d.get("rev") or doc["v"]


def resolve_docs(s):
    """Docs into s['artifacts'] by URL: edits name a doc by slug or by its
    URL's id, and the frame that maps a slug may come after the edit."""
    urls = s.pop("doc_urls")
    for key, doc in s.pop("docs").items():
        url = urls.get(key) or (
            None if UUID.match(key) else ARTIFACT_URL + key
        )
        a = s["artifacts"].setdefault(
            url or key,
            dict(kind="doc", url=url, id=key, title=None, new=False, v=None),
        )
        a["title"] = a["title"] or doc["title"]
        a["new"] |= doc["new"]
        a["v"] = max(filter(None, (a["v"], doc["v"])), default=None)


def tokens(s):
    """Claude Code's own total, else the replies of the session and its
    subagents added up. That sum misses side calls (titles, advisor) and is
    marked partial; against the total of 241 sessions (p1g8, 2027-01-02) its
    median was 0.78 of the input and 0.93 of the output, with subagents
    0.92 and 0.79, never above 1. Without the subagents' files those were
    0.35 and 0.22."""
    if s["model_usage"]:
        return {
            k: sum(u.get(f, 0) or 0 for u in s["model_usage"].values())
            for k, _, f in TOKEN_FIELDS
        } | dict(partial=0)
    return {
        k: sum(u.get(f, 0) or 0 for _, u in s["usage"].values())
        for k, f, _ in TOKEN_FIELDS
    } | dict(partial=1)


def project(cwd):
    if re.search(r"/Stuff/\d{4}-\d\d/\d\d-[^/]+$", cwd):
        return "Stuff (day dir)"
    return Path(cwd).name


# --- git ---------------------------------------------------------------------


def git(repo, *args):
    try:
        return subprocess.run(
            [GIT, "-C", repo, *args],
            capture_output=True,
            text=True,
            timeout=10,
        ).stdout.strip()
    except (OSError, subprocess.TimeoutExpired):
        return ""


@functools.cache
def toplevel(d):
    return git(d, "rev-parse", "--show-toplevel") or d


@functools.cache
def branch_commits(top, since):
    """(hash, author time, subject), newest first."""
    out = git(
        top,
        "log",
        "--branches",
        "--remotes",
        f"--since={since}",
        "--format=%h%x09%at%x09%s",
    )
    rows = (line.split("\t", 2) for line in out.splitlines())
    return [(h, int(at), subject) for h, at, subject in rows]


def throwaway(top, h):
    """A commit in a session's scratch space, where agents try out diffs,
    is real work only once a hosted remote has it."""
    return bool(SCRATCH.search(top)) and not (
        re.search("://|@", git(top, "remote", "get-url", "origin"))
        and git(top, "branch", "-r", "--contains", h)
    )


def resolve_commits(s):
    """The session's commits as on a branch now. Git is asked rather than the
    output: -q prints no hash, one command can make several commits, and a
    rebase during push rewrites them. A commit is the session's if it was
    authored while a `git commit` command ran in that repo, or during the
    session with its subject in the command. Measured 2026-12-30 on p1's
    December reflogs: 133 of 143, none claimed by two sessions."""
    s["commits"] = []
    seen = set()
    lo = (s["ts"][0] - IDLE).timestamp()
    hi = (s["ts"][-1] + IDLE).timestamp()

    def add(top, h, subject, was=None):
        if (top, h) not in seen and not throwaway(top, h):
            seen.add((top, h))
            s["commits"].append(
                dict(
                    hash=h,
                    subject=subject,
                    repo=top,
                    was=None if was and h.startswith(was) else was,
                    pushed=pushed(top, h),
                )
            )

    session_tops = list(
        dict.fromkeys(
            toplevel(d) for c in s["commit_calls"] for d in c["dirs"]
        )
    )
    for call in s["commit_calls"]:
        tops = list(dict.fromkeys(toplevel(d) for d in call["dirs"]))
        printed = {m[2]: m[1] for m in COMMIT_OUT.finditer(call["out"])}
        start, end = call["start"].timestamp() - 1, call["end"].timestamp() + 1
        found = set()
        for top in tops:
            # Oldest first, the order they were made in; a rebased copy on
            # another branch has the same author time and subject.
            rows = {
                (at, subject): h
                for h, at, subject in branch_commits(
                    top, (s["ts"][0] - IDLE).isoformat()
                )[::-1]
            }
            for (at, subject), h in rows.items():
                if start <= at <= end or (
                    lo <= at <= hi and unquoted(subject) in call["cmd"]
                ):
                    found.add(subject)
                    was = printed.get(subject) or logged(call["out"], subject)
                    add(top, h, subject, was and was[:7])
        if not found:
            # Made in a worktree that is gone or whose path was a variable,
            # then merged: look in the session's other repos.
            since = (s["ts"][0] - IDLE).isoformat()
            for top in session_tops:
                for h, at, subject in branch_commits(top, since)[::-1]:
                    if start <= at <= end and unquoted(subject) in call["cmd"]:
                        found.add(subject)
                        add(top, h, subject)
        for subject, h in printed.items():
            if subject in found:
                continue
            # On no branch: superseded, or the command hid where it ran
            # (cd "$dir"), or the repo is gone.
            has = (top for top in tops if git(top, "cat-file", "-t", h))
            add(next(has, "unknown repo"), h, subject)


def stored_commits(text):
    """Session ID -> [(hash, subject as printed)] of a written digest."""
    out, sid = collections.defaultdict(list), None
    for line in text.splitlines():
        if m := STORED_ID.match(line):
            sid = m[1]
        elif sid and (m := STORED_COMMIT.match(line)):
            out[sid].append((m[1], STORED_TAIL.sub("", m[2])))
    return out


def carry_commits(s, stored):
    """Keep the commits the day's file listed that no repo of the session
    has now: re-rendering 2026-12-10 on 2027-01-02 lost 6 pushed commits
    whose scratch clone was deleted, and 2026-12-16 one made through
    `git -C $R`. One that a repo still has, on no branch, was amended or
    rebased away and stays dropped; so does one whose rebased copy is listed
    now (same subject), which outlives the old object."""
    tops = {toplevel(d) for c in s["commit_calls"] for d in c["dirs"]}
    for h, subject in stored:
        listed = any(
            any(
                x.startswith(h) or h.startswith(x)
                for x in (c["hash"], c["was"] or c["hash"])
            )
            or md(c["subject"])[:60] == subject.rstrip("…")[:60]
            for c in s["commits"]
        )
        if listed or any(git(top, "cat-file", "-t", h) for top in tops):
            continue
        s["commits"].append(
            dict(
                hash=h,
                subject=subject,
                repo=None,
                was=None,
                pushed=True,
                carried=True,
            )
        )


def logged(out, subject):
    """Hash before the subject in `git commit -q && git log --oneline -1`."""
    m = re.search(rf"^([0-9a-f]{{7,40}}) {re.escape(subject[:40])}", out, re.M)
    return m and m[1]


def pushed(repo, h):
    """False only if a local branch has the commit and no remote one does: a
    commit amended or rebased away is superseded, not unpushed. Repos
    without a remote never count.
    """
    return (
        not git(repo, "remote")
        or not git(repo, "branch", "--contains", h)
        or bool(git(repo, "branch", "-r", "--contains", h))
    )


# --- cost --------------------------------------------------------------------


def cost_of(s):
    return s["cost"] or 0


# --- render ------------------------------------------------------------------


def cut(s, n):
    return s if len(s) <= n else s[: n - 1] + "…"


def md(s):
    return s.replace("|", "\\|").replace("`", "'")


def home(p):
    return p.replace(str(Path.home()), "~", 1)


def fmt_min(m):
    return "<1m" if m < 1 else f"{m:.0f}m" if m < 90 else f"{m / 60:.1f}h"


def fmt_tok(n):
    return (
        f"{n / 1e6:.1f}M"
        if n >= 1e6
        else f"{n / 1e3:.0f}k" if n >= 1e3 else str(n)
    )


def fmt_tokens(t):
    """`≥` before a sum that holds a partial count."""
    n_in = t["in"] + t["cache_read"] + t["cache_write"]
    if not n_in:
        return "no tokens"
    cached = t["cache_read"] / n_in
    ge = "≥" if t["partial"] else ""
    out = fmt_tok(t["out"])
    return f"in {ge}{fmt_tok(n_in)} ({cached:.0%} cached) · out {ge}{out}"


def fmt_cost(s):
    """Empty without a cost record: the tokens next to it have to do."""
    return f"${s['cost']:.2f}" if s["cost"] is not None else ""


def fmt_total(ss):
    """A trailing `+` if some session has no cost record, `$?` if none has."""
    known = [s for s in ss if s["cost"] is not None]
    if ss and not known:
        return "$?"
    return f"${total(ss, 'cost'):.2f}{'+' if len(known) < len(ss) else ''}"


def sentences(text):
    text = re.sub(r"```.*?```", " ", text, flags=re.S)
    text = re.sub(r"^\s*(#+|[-*]|\d+\.|\|.*)\s*", "", text, flags=re.M)
    return [
        x.strip()
        for x in re.findall(
            r".+?[.!?](?=\s|$)|.+$", oneline(re.sub(r"[*_`]", "", text))
        )
    ]


def closing(replies):
    """First statement of the last replies, skipping filler: 'Done.',
    'Gern geschehen.', 'I've now read…'."""
    for r in reversed(replies[-3:]):
        for x in sentences(r)[:4]:
            if len(x.split()) >= 8 and not FILLER.match(x):
                return x
    return ""


def file_names(paths):
    """Basenames, with the parent dir where two files share one."""
    dup = {
        n
        for n, c in collections.Counter(Path(f).name for f in paths).items()
        if c > 1
    }
    return [
        (
            f"{Path(f).parent.name}/{Path(f).name}"
            if Path(f).name in dup
            else Path(f).name
        )
        for f in paths
    ]


def trivial(s):
    return (
        not s["headless"]  # writes its report through Bash, unseen here
        and len(s["prompts"]) <= 1
        and not s["files"]
        and not s["commits"]
        and not s["artifacts"]
    )


def artifact_line(a, w):
    fallback = "Claude Doc" if a["kind"] == "doc" else "Artifact"
    title = md(cut(a["title"] or fallback, w // 2))
    if a["url"]:
        link = title.replace("[", "\\[").replace("]", "\\]")
        name = f"[{link}]({a['url']})"
    else:
        name = f"{title} `{a['id'][:8]}`"
    page = a["kind"] == "page"
    how = ["new" if a["new"] else "updated" if page else "edited"]
    if a["v"]:
        how.append(f"v{a['v']}" if page else f"rev {a['v']}")
    return f"- ◈ {name} {' · '.join(how)}"


def state(s):
    tags = ["open"] if s["last_kind"] == "user" else []
    return tags + (
        ["unpushed"] if not all(c["pushed"] for c in s["commits"]) else []
    )


def card(s, w=140):
    tags = "⏱ " if s["headless"] else ""
    tags += "".join(f"**[{x}]** " for x in state(s))
    title = s["title"] or cut(s["prompts"][0], 70)
    meta = [
        f"`{s['id']}`",
        f"`{md(home(s['cwd'] or '?'))}`",
        f"{fmt_min(s['active'])} active",
        fmt_cost(s),
        fmt_tokens(s["tokens"]),
        f"{len(s['prompts'])} prompts",
    ]
    if s["agents"]:
        meta.append(f"{s['agents']} subagents")
    if s["artifacts"]:
        meta.append(f"{len(s['artifacts'])} artifacts")
    if s["branch"] and s["branch"] != "HEAD":
        meta.append(f"`{md(s['branch'])}`")
    out = [
        f"### {s['start']:%H:%M} · {md(s['project'])} · {tags}{md(title)}",
        "",
        " · ".join(m for m in meta if m),
        "",
        f"- ▸ {md(cut(s['prompts'][0], w))}",
    ]
    steer = [p for p in s["prompts"][1:] if not ACK.match(p)]
    # First and last steering prompt show where it went; the middle
    # collapses to a count.
    if len(steer) > 2:
        steer = [steer[0], f"… {len(steer) - 2} more …", steer[-1]]
    out += [f"  - ↳ {md(cut(p, w - 4))}" for p in steer]
    for c in s["commits"]:
        if c.get("carried"):  # its subject is the printed one
            out.append(f"- ⎇ `{c['hash']}` {c['subject']} {NOT_FOUND}")
            continue
        line = f"- ⎇ `{c['hash']}` {md(cut(c['subject'], w - 11))}"
        if c["was"]:
            line += f" (was `{c['was']}`)"
        if not c["pushed"]:
            line += " **[unpushed]**"
        out.append(line)
    arts = list(s["artifacts"].values())
    out += [artifact_line(a, w) for a in arts[:3]]
    if len(arts) > 3:
        out[-1] += f" (+{len(arts) - 3} more)"
    if s["files"]:
        names = file_names(s["files"])
        more = f" +{len(names) - 8}" if len(names) > 8 else ""
        out.append("- ✎ " + md(", ".join(names[:8]) + more))
    if text := closing(s["replies"]):
        out.append(f"- ◂ {md(cut(text, w))}")
    return "\n".join(out) + "\n"


def quick(ss):
    def one(s):
        name = md(cut(s["title"] or s["prompts"][0], 40))
        if s["project"] != "Stuff (day dir)":
            name += f" ({md(s['project'])})"
        one = f"{s['start']:%H:%M} {name} `{s['id'][:8]}` {fmt_cost(s)}"
        return one.rstrip()

    items = " · ".join(one(s) for s in ss)
    return f"**Quick** (1 prompt, no output seen): {items}\n"


LEGEND = """<details><summary>How to read this</summary>

- `### HH:MM · project · title`: one Claude Code session, by start time; it
  stays on its start day even when resumed later. ⏱ = a scheduled agent
  (`claude --bg` from a timer), not typed. **[open]** = ended on a prompt
  with no reply (interrupted or still running). **[unpushed]** = one of its
  commits is on a local branch but no remote one.
- The line under it: Claude Code session ID · working dir · active time (gaps
  over 5 min left out) · cost as Claude Code recorded it, subagents included
  (left out when the transcript has no cost record; in a total, `+` = some
  session has none, `$?` = none has) · input tokens and the share read from
  prompt cache · output tokens (`≥` = no total recorded, as while a session
  runs: its replies and its subagents' added up, which misses side calls
  and is 10-20% low) · prompts typed · subagents · artifacts · git branch.
- ▸ first prompt · ↳ first and last later prompt (acks like "next" left out;
  `[paste]` = pasted text, `[image]` = a prompt that was only an image,
  `[marginal annotations]` = review notes sent from Emacs) · ⎇ commit · ◈
  artifact page published or Claude Doc created or edited
  (new = first version made in this session; `vN` / `rev N` = its version after
  the session's last change; untitled `Claude Doc` = a doc from an earlier
  session) · ✎ files changed with Edit/Write (changes made through Bash are not
  seen) · ◂ first statement of the last replies (8+ words, no filler like
  "Done."), left out when there is none.
- ⎇ `hash` is the commit as on a branch today, `(was …)` when a rebase or amend
  changed it. Git markers reflect git when this file was generated, so they can
  contradict what a reply said then. `(not found now)` = git has it in none
  of the session's repos (a scratch clone deleted since, a path the command
  kept in a variable); the line is kept as this file last had it.
- `project` = the working dir (`Stuff (day dir)`: a dated
  `~/Stuff/YYYY-MM/DD-host` dir); commits often land in another repo, so
  **Commits by repo** counts them where they landed. **Quick** = 1 typed
  prompt and no Edit/Write, commit or publication seen.
- **Recurring** = same title (ignoring commit hashes) 2+ times, not counting
  hand-typed Quick sessions. **Tools** = tool calls in the main
  conversations, by Claude Code tool name.
- Dig deeper: the transcript is `~/.claude/projects/*/<id>.jsonl`;
  `cd <dir> && claude -r <id>` resumes the session, `<dir>` being the path
  after the ID.

</details>
"""


def total(ss, key):
    """Sum over sessions: 'active', 'cost', or the length of a list field."""
    if key == "cost":
        return sum(cost_of(s) for s in ss)
    if key == "active":
        return sum(s["active"] for s in ss)
    return sum(len(s[key]) for s in ss)


def by_cost(group):
    """Sort key for (name, sessions): costliest first, then by name."""
    return -total(group[1], "cost"), group[0]


def by_count(counter):
    return sorted(counter.items(), key=lambda kv: (-kv[1], kv[0]))


def recurring_key(s):
    """Title, else the prompt's opening; commit hashes in it don't count."""
    key = s["title"] or s["prompts"][0]
    if len(key) > 60:
        key = re.sub(r"\s+\S*$", "…", key[:60])
    return re.sub(r"\s*\b(?=[0-9a-f]*\d)[0-9a-f]{7,40}\b", "", key).strip()


def rollups(sessions):
    o = [
        "## By project",
        "",
        "| project | sessions | active | cost | commits |",
        "|---|--:|--:|--:|--:|",
    ]
    by = collections.defaultdict(list)
    for s in sessions:
        by[s["project"]].append(s)
    for p, ss in sorted(by.items(), key=by_cost):
        active = fmt_min(total(ss, "active"))
        cost, commits = fmt_total(ss), total(ss, "commits")
        row = f"| {md(p)} | {len(ss)} | {active} | {cost} | {commits} |"
        o.append(row)
    repos = collections.Counter(
        c["repo"] for s in sessions for c in s["commits"] if c["repo"]
    )
    if repos:
        landed = " · ".join(f"{md(home(r))} {n}" for r, n in by_count(repos))
        o += ["", f"**Commits by repo** (where they landed): {landed}"]
    priced = sorted(
        (s for s in sessions if cost_of(s)), key=lambda s: -cost_of(s)
    )
    if priced:
        o += ["", "## Costliest", ""]
    for s in priced[:5]:
        per = cost_of(s) / max(len(s["prompts"]), 1)
        title = md(s["title"] or cut(s["prompts"][0], 60))
        o.append(
            f"- {fmt_cost(s)} (${per:.2f}/prompt) · {s['start']:%m-%d %H:%M}"
            f" · {title} · `{s['id'][:8]}`"
        )
    tools = sum((s["tools"] for s in sessions), collections.Counter())
    used = " · ".join(f"{n} {c}" for n, c in by_count(tools)[:10])
    o += ["", f"**Tools:** {used}", ""]
    runs = collections.defaultdict(list)
    for s in sessions:
        if not trivial(s):  # 'hi' twice is a test
            runs[recurring_key(s)].append(s)
    recurring = sorted(
        ((t, ss) for t, ss in runs.items() if len(ss) >= 2),
        key=by_cost,
    )
    if recurring:
        o += ["## Recurring", "", "| title | runs | active | cost |"]
        o.append("|---|--:|--:|--:|")
        for t, ss in recurring:
            active, cost = fmt_min(total(ss, "active")), fmt_total(ss)
            o.append(f"| {md(t)} | {len(ss)} | {active} | {cost} |")
        o.append("")
    return o


def summary(sessions):
    unknown = sum(s["cost"] is None for s in sessions)
    tok = collections.Counter()
    for s in sessions:
        tok.update(s["tokens"])
    cost = f"**{fmt_total(sessions)}**"
    if unknown:
        cost += f" ({unknown} sessions without a cost record)"
    return " · ".join([
        f"**{len(sessions)} sessions**",
        f"**{fmt_min(total(sessions, 'active'))} active**",
        cost,
        fmt_tokens(tok),
        f"{total(sessions, 'prompts')} prompts",
        f"{total(sessions, 'commits')} commits",
        f"{total(sessions, 'artifacts')} artifacts",
        f"{total(sessions, 'files')} files via Edit/Write",
    ])


def render(sessions, heading, by_day):
    """by_day: a section per day (several days), or none (one day's file)."""
    o = [f"# {heading}", "", summary(sessions), "", LEGEND]
    if len(sessions) >= ROLLUP_MIN:
        o += rollups(sessions)
    days = collections.defaultdict(list)
    for s in sessions:
        days[s["start"].date() if by_day else None].append(s)
    for d in sorted(days, key=lambda d: d or date.min, reverse=True):
        ss = sorted(days[d], key=lambda s: (s["start"], s["id"]), reverse=True)
        if d:
            o += [f"## {d:%Y-%m-%d %a}", ""]
        o += [card(s) for s in ss if not trivial(s)]
        if q := [s for s in ss if trivial(s)]:
            o.append(quick(q))
    return "\n".join(o)


# --- main --------------------------------------------------------------------


def load(projects, since):
    """Sessions in transcripts modified since `since` (one started then was
    written since); commits are resolved by pick()."""
    out = []
    for p in sorted(projects.glob("*/*.jsonl")):
        mtime = datetime.fromtimestamp(p.stat().st_mtime).astimezone()
        if mtime >= since and (s := parse(p)):
            out.append(s | dict(mtime=mtime))
    return out


def pick(sessions, first, last):
    """The sessions started on these days, with their commits."""
    out = [s for s in sessions if first <= s["start"].date() <= last]
    for s in out:
        resolve_commits(s)
    return out


def midnight(d):
    return datetime.combine(d, time()).astimezone()


def days_to_write(sessions, today):
    """Today, yesterday, and the start day of every session written to since
    yesterday."""
    yesterday = today - timedelta(days=1)
    return {today, yesterday} | {
        s["start"].date()
        for s in sessions
        if s["mtime"] >= midnight(yesterday)
    }


def write_day(stuff, host, d, sessions):
    """'written', 'unchanged', 'removed', 'empty' or 'no dir': day dirs belong
    to stuff-today and are never created here."""
    day_dir = stuff / f"{d:%Y-%m}" / f"{d:%d}-{host}"
    if not day_dir.is_dir():
        return "no dir"
    target = day_dir / "autogen" / FILE_NAME
    if not sessions:
        if target.exists():
            target.unlink()
            return "removed"
        return "empty"
    old = target.read_text() if target.exists() else None
    if old:
        stored = stored_commits(old)
        for s in sessions:
            carry_commits(s, stored.get(s["id"], []))
    text = render(
        sessions,
        f"Claude Code sessions {d:%Y-%m-%d %a} ({host})",
        by_day=False,
    )
    if old == text:
        return "unchanged"
    target.parent.mkdir(exist_ok=True)
    tmp = target.with_name(f".{FILE_NAME}.tmp")
    tmp.write_text(text)
    tmp.replace(target)
    return "written"


def main(argv=None):
    ap = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    ap.add_argument("--write", action="store_true")
    ap.add_argument(
        "--host",
        help="host tag in DD-<host> (config.my.hostTag); needed by --write",
    )
    group = ap.add_mutually_exclusive_group()
    group.add_argument(
        "--date",
        type=date.fromisoformat,
        help="print this day (default: today)",
    )
    group.add_argument(
        "--days", type=int, help="print the last N days, one section per day"
    )
    ap.add_argument(
        "--projects",
        type=Path,
        default=Path.home() / ".claude/projects",
        help=argparse.SUPPRESS,
    )
    ap.add_argument(
        "--stuff",
        type=Path,
        default=Path.home() / "Stuff",
        help=argparse.SUPPRESS,
    )
    a = ap.parse_args(argv)
    today = date.today()
    if a.write:
        if not a.host:
            ap.error("--write needs --host")
        since = midnight(today - timedelta(days=1))
        sessions = load(a.projects, since)
        days = days_to_write(sessions, today)
        # A resumed session's start day needs that day's other sessions too.
        if midnight(min(days)) < since:
            sessions = load(a.projects, midnight(min(days)))
        for d in sorted(days):
            mine = pick(sessions, d, d)
            print(
                f"{d}: {write_day(a.stuff, a.host, d, mine)}"
                f" ({len(mine)} sessions)",
                file=sys.stderr,
            )
        return
    first = today - timedelta(days=a.days - 1) if a.days else a.date or today
    last = today if a.days else first
    sessions = pick(load(a.projects, midnight(first)), first, last)
    heading = f"Claude Code sessions {first:%Y-%m-%d}" + (
        f" – {last:%Y-%m-%d}" if last != first else f" {first:%a}"
    )
    print(render(sessions, heading, by_day=bool(a.days)))


if __name__ == "__main__":
    os.environ.setdefault("GIT_TERMINAL_PROMPT", "0")
    main()
