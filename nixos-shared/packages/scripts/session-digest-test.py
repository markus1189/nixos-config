"""Tests for session-digest.py: synthetic transcripts and throwaway git
repos, no real data.

Run: SESSION_DIGEST=path/to/session-digest.py pytest session-digest-test.py
"""

import importlib.util
import json
import os
import shutil
import subprocess
from datetime import date, datetime, timedelta, timezone
from pathlib import Path

import pytest

spec = importlib.util.spec_from_file_location(
    "sd",
    os.environ.get(
        "SESSION_DIGEST", Path(__file__).with_name("session-digest.py")
    ),
)
sd = importlib.util.module_from_spec(spec)
spec.loader.exec_module(sd)

T0 = datetime(2026, 11, 20, 9, 0, tzinfo=timezone.utc)


def ts(minutes):
    return (T0 + timedelta(minutes=minutes)).isoformat().replace("+00:00", "Z")


class Transcript:
    """A transcript the way Claude Code writes one, a record per line."""

    def __init__(self, cwd="/work", entrypoint="cli"):
        self.rows, self.cwd, self.entrypoint, self.n = [], cwd, entrypoint, 0

    def _base(self, kind, minute, **kw):
        return dict(
            type=kind,
            timestamp=ts(minute),
            cwd=self.cwd,
            entrypoint=self.entrypoint,
            gitBranch="main",
            isSidechain=False,
            **kw,
        )

    def user(self, minute, text, **kw):
        self.rows.append(
            self._base(
                "user", minute, message=dict(role="user", content=text), **kw
            )
        )
        return self

    def reply(self, minute, text, usage=None, model="m1"):
        self.n += 1
        self.rows.append(
            self._base(
                "assistant",
                minute,
                message=dict(
                    id=f"msg{self.n}",
                    model=model,
                    content=[dict(type="text", text=text)],
                    usage=usage or dict(input_tokens=10, output_tokens=5),
                ),
            )
        )
        return self

    def tool(self, minute, name, inp, output, tur=None, error=False):
        self.n += 1
        tid = f"tool{self.n}"
        self.rows.append(
            self._base(
                "assistant",
                minute,
                message=dict(
                    id=f"msg{self.n}",
                    model="m1",
                    content=[
                        dict(type="tool_use", id=tid, name=name, input=inp)
                    ],
                ),
            )
        )
        result = dict(type="tool_result", tool_use_id=tid, content=output)
        if error:
            result["is_error"] = True
        extra = {} if tur is None else dict(toolUseResult=tur)
        self.rows.append(
            self._base(
                "user",
                minute,
                message=dict(role="user", content=[result]),
                **extra,
            )
        )
        return self

    def bash(self, minute, command, output):
        return self.tool(minute, "Bash", dict(command=command), output)

    def docs(self, minute, tool, inp, result, prefix=""):
        """A Claude Docs call; its result is JSON in a text block."""
        text = prefix + json.dumps(result)
        return self.tool(
            minute,
            sd.DOCS + tool,
            inp,
            [dict(type="text", text=text)],
        )

    def edit(self, minute, path):
        self.n += 1
        self.rows.append(
            self._base(
                "assistant",
                minute,
                message=dict(
                    id=f"msg{self.n}",
                    model="m1",
                    content=[
                        dict(
                            type="tool_use",
                            id=f"e{self.n}",
                            name="Edit",
                            input=dict(file_path=path),
                        )
                    ],
                ),
            )
        )
        return self

    def raw(self, **record):
        self.rows.append(record)
        return self

    def save(self, projects, sid="11111111-aaaa-bbbb-cccc-000000000000"):
        path = projects / "-work" / f"{sid}.jsonl"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("\n".join(json.dumps(r) for r in self.rows) + "\n")
        return path


def git(repo, *args):
    return subprocess.run(
        ["git", "-C", str(repo), *args],
        check=True,
        capture_output=True,
        text=True,
        env={
            **os.environ,
            "GIT_AUTHOR_NAME": "t",
            "GIT_AUTHOR_EMAIL": "t@t",
            "GIT_COMMITTER_NAME": "t",
            "GIT_COMMITTER_EMAIL": "t@t",
            "GIT_AUTHOR_DATE": T0.isoformat(),
            "GIT_COMMITTER_DATE": T0.isoformat(),
        },
    ).stdout.strip()


@pytest.fixture
def repo(tmp_path):
    """A repo with a pushed first commit and a bare remote."""
    remote, work = tmp_path / "remote.git", tmp_path / "work"
    subprocess.run(
        ["git", "init", "-q", "--bare", "-b", "main", str(remote)], check=True
    )
    subprocess.run(["git", "init", "-q", "-b", "main", str(work)], check=True)
    (work / "a").write_text("a")
    git(work, "add", "a")
    git(work, "commit", "-qm", "first")
    git(work, "remote", "add", "origin", str(remote))
    git(work, "push", "-q", "origin", "main")
    return work


def parsed(tmp_path, t):
    s = sd.parse(t.save(tmp_path / "projects"))
    sd.resolve_commits(s)
    return s


def loaded(projects):
    return sd.pick(sd.load(projects, T0), date.min, date.max)


def test_prompts_skip_setup_acks_and_injected_context(tmp_path):
    t = (
        Transcript()
        .user(
            0,
            "<command-name>/model</command-name>"
            "<command-args>fable</command-args>",
        )
        .user(
            1,
            "<command-name>/review</command-name>\n"
            "<command-args>abc</command-args>",
        )
        .user(2, "<system-reminder>injected</system-reminder>")
        .user(
            3,
            'fix the <pasted_content id="x">secret stuff</pasted_content> bug',
        )
        .user(4, "next")
        .user(5, MARGINAL_PROMPT)
    )
    s = parsed(tmp_path, t)
    assert s["prompts"] == [
        "/review abc",
        "fix the [paste] bug",
        "next",
        "[marginal annotations]",
    ]
    out = sd.card(s)
    assert "▸ /review abc" in out and "↳ fix the [paste] bug" in out
    assert "↳ next" not in out


MARGINAL_PROMPT = (
    "My annotations on your last message, from marginal. Under each heading…"
)


HUMAN = dict(origin=dict(kind="human"))


def test_typed_prompts_told_by_origin_once_a_transcript_has_it(tmp_path):
    t = (
        Transcript()
        .user(0, "Another Claude session sent a message: old transcript")
        .user(1, "<command-name>/mh:stuff-it</command-name>", **HUMAN)
        .user(2, '<pasted_content id="x">log</pasted_content> why?', **HUMAN)
        .user(3, [dict(type="image", source={})], **HUMAN)
        .user(4, "<system-reminder>x</system-reminder>\n<stand> up", **HUMAN)
        .user(5, "Another Claude session sent a message: <teammate-message>")
        .user(
            6,
            "<command-name>/goal</command-name>"
            "<command-args>ship it</command-args>",
        )
        .user(
            7,
            "<command-name>/model</command-name>"
            "<command-args>fable</command-args>",
        )
        .user(8, MARGINAL_PROMPT, origin=dict(kind="plugin"))
        .user(9, "2 agents stopped", origin=dict(kind="task-notification"))
        .reply(10, "answer")
        .user(11, "[Request interrupted by user]")
    )
    s = parsed(tmp_path, t)
    assert s["prompts"] == [
        "Another Claude session sent a message: old transcript",
        "/mh:stuff-it",
        "[paste] why?",
        "[image]",
        "<stand> up",
        "/goal ship it",
        "[marginal annotations]",
    ]
    assert sd.state(s) == ["open"]


def test_session_of_one_skill_call_without_arguments_exists(tmp_path):
    bare = "<command-name>/mh:update-claude-code</command-name>"
    assert sd.parse(Transcript().user(0, bare).save(tmp_path / "a")) is None
    s = parsed(tmp_path, Transcript().user(0, bare, **HUMAN).reply(1, "ok"))
    assert s["prompts"] == ["/mh:update-claude-code"]


def test_usage_counted_once_per_response_and_open_state(tmp_path):
    usage = dict(
        input_tokens=100, output_tokens=50, cache_read_input_tokens=900
    )
    t = (
        Transcript()
        .user(0, "question")
        .reply(1, "part one", usage)
        .reply(1, "part two", usage)
    )
    t.rows[-1]["message"]["id"] = t.rows[-2]["message"][
        "id"
    ]  # one response, two records
    t.user(2, "and then?")
    s = parsed(tmp_path, t)
    assert s["tokens"] == dict(
        **{"in": 100, "out": 50, "cache_read": 900, "cache_write": 0},
        partial=1,
    )
    assert sd.state(s) == ["open"]
    assert "in ≥1k (90% cached) · out ≥50" in sd.card(s)


def test_recorded_total_wins_over_usage(tmp_path):
    t = (
        Transcript()
        .user(0, "q")
        .reply(1, "a")
        .raw(
            type="cost-state",
            totalCostUSD=1.5,
            modelUsage={
                "m1": dict(
                    inputTokens=1,
                    outputTokens=2,
                    cacheReadInputTokens=3,
                    cacheCreationInputTokens=4,
                    costUSD=1.5,
                )
            },
        )
    )
    subagent(t.save(tmp_path / "projects"), input_tokens=1000)
    s = parsed(tmp_path, t)
    assert s["tokens"]["cache_write"] == 4
    assert "$" not in sd.card(s) and "in 8 (38% cached) · out 2" in sd.card(s)


def subagent(path, **usage):
    """A subagent's transcript next to its session's, one reply in it."""
    d = path.parent / path.stem / "subagents"
    d.mkdir(parents=True)
    message = dict(id="sub1", model="m2", usage=usage)
    row = dict(type="assistant", isSidechain=True, message=message)
    (d / "agent-a1.jsonl").write_text(json.dumps(row) + "\n")


def test_subagent_replies_counted_where_no_total_is_recorded(tmp_path):
    t = Transcript().user(0, "q").reply(1, "a")
    subagent(t.save(tmp_path / "projects"), input_tokens=90, output_tokens=7)
    s = parsed(tmp_path, t)
    assert (s["tokens"]["in"], s["tokens"]["out"]) == (100, 12)
    assert "in ≥100 (0% cached) · out ≥12 · 1 prompts · 1 subagents" in (
        sd.card(s)
    )
    assert "in ≥100 (0% cached) · out ≥12" in sd.summary([s])


def test_headless_only_from_bg_session(tmp_path):
    phone = Transcript(entrypoint="sdk-cli").user(
        0, "hi", promptSource="sdk", clientPlatform="android"
    )
    assert not parsed(tmp_path, phone)["headless"]
    assert parsed(tmp_path, Transcript().user(0, "hi", sessionKind="bg"))[
        "headless"
    ]


def test_scheduled_agent_gets_a_card_under_its_name(tmp_path):
    projects = tmp_path / "projects"
    Transcript().user(0, "Triage the findings…", sessionKind="bg").reply(
        1, "Done."
    ).raw(type="custom-title", customTitle="scheduled-agent-triage").raw(
        type="ai-title", aiTitle="Some title"
    ).save(projects)
    out = sd.render(loaded(projects), "day", by_day=False)
    assert "· ⏱ scheduled-agent-triage\n" in out and "**Quick** (" not in out


def test_compaction_summary_is_no_prompt(tmp_path):
    t = (
        Transcript()
        .user(0, "q")
        .reply(1, "a")
        .user(2, "This session is being continued…", isCompactSummary=True)
    )
    s = parsed(tmp_path, t)
    assert s["prompts"] == ["q"] and sd.state(s) == []


def test_tables_rank_by_output_tokens(tmp_path):
    projects = tmp_path / "projects"
    for i, (cwd, out) in enumerate(
        [("/a", 5), ("/b", 900), ("/a", 7), ("/c", 40), ("/b", 1)]
    ):
        Transcript(cwd=cwd).user(i, "same title").reply(
            i, "a", dict(input_tokens=10, output_tokens=out)
        ).user(i, "more").save(projects, f"{i}" * 8 + "-0-0-0-0")
    out = sd.render(loaded(projects), "day", by_day=False)
    rows = [x for x in out.splitlines() if x.startswith("| ")]
    assert rows[1:4] == [
        "| b | 2 | <1m | in ≥20 (0% cached) · out ≥901 | 0 |",
        "| c | 1 | <1m | in ≥10 (0% cached) · out ≥40 | 0 |",
        "| a | 2 | <1m | in ≥20 (0% cached) · out ≥12 | 0 |",
    ]
    assert rows[5] == "| same title | 5 | <1m | in ≥50 (0% cached) · out ≥953 |"
    top = out.split("## Most output tokens\n\n")[1].splitlines()[0]
    assert top.startswith("- in ≥10 (0% cached) · out ≥900 · ") and "$" not in out


def test_quiet_commit_resolved_from_log_line_and_unpushed(tmp_path, repo):
    (repo / "b").write_text("b")
    git(repo, "add", "b")
    git(repo, "commit", "-qm", "add b")
    h = git(repo, "rev-parse", "--short=7", "HEAD")
    t = (
        Transcript(cwd=str(repo))
        .user(0, "commit it")
        .bash(
            1, 'git commit -qm "add b" && git log --oneline -1', f"{h} add b"
        )
        .reply(2, "ok")
    )
    s = parsed(tmp_path, t)
    assert [(c["hash"], c["pushed"]) for c in s["commits"]] == [(h, False)]
    assert sd.state(s) == ["unpushed"]
    git(repo, "push", "-q", "origin", "main")
    assert parsed(tmp_path, t)["commits"][0]["pushed"]


def test_silent_commit_found_in_git_by_subject(tmp_path, repo):
    (repo / "c").write_text("c")
    git(repo, "add", "c")
    git(repo, "commit", "-qm", "add c")
    h = git(repo, "rev-parse", "--short=7", "HEAD")
    heredoc = "git commit -q -F - <<'EOF'\nadd c\n\nbody\nEOF"
    t = (
        Transcript(cwd=str(repo))
        .user(0, "go")
        .bash(1, f"cd {repo} && {heredoc}", "")
    )
    assert [c["hash"] for c in parsed(tmp_path, t)["commits"]] == [h]


def test_rebased_commit_shows_current_hash(tmp_path, repo):
    (repo / "d").write_text("d")
    git(repo, "add", "d")
    git(repo, "commit", "-qm", "add d")
    old = git(repo, "rev-parse", "--short=7", "HEAD")
    git(
        repo,
        "commit",
        "-q",
        "--amend",
        "--no-edit",
        "--date",
        (T0 + timedelta(minutes=3)).isoformat(),
    )
    new = git(repo, "rev-parse", "--short=7", "HEAD")
    assert old != new
    git(
        repo, "reflog", "expire", "--expire=now", "--all"
    )  # the old commit is now on no branch
    t = (
        Transcript(cwd=str(repo))
        .user(0, "go")
        .bash(1, 'git commit -m "add d"', f"[main {old}] add d")
    )
    c = parsed(tmp_path, t)["commits"][0]
    assert (c["hash"], c["was"]) == (new, old)


def test_failed_commit_leaves_no_trace(tmp_path, repo):
    t = (
        Transcript(cwd=str(repo))
        .user(0, "go")
        .bash(1, 'git commit -m "never made"', "nothing to commit")
    )
    s = parsed(tmp_path, t)
    assert s["commits"] == [] and "⎇" not in sd.card(s)


def commit_at(repo, name, subject, minute):
    """A commit made `minute` minutes into the transcript; its short hash."""
    (repo / name).write_text(name)
    git(repo, "add", name)
    when = (T0 + timedelta(minutes=minute)).isoformat()
    git(repo, "commit", "-qm", subject, "--date", when)
    return git(repo, "rev-parse", "--short=7", "HEAD")


def test_every_commit_of_one_command_is_listed(tmp_path, repo):
    names = ["one", "two", "three", "four", "five"]
    hashes = [commit_at(repo, n, f"add {n}", 1) for n in names]
    loop = 'c(){ git commit -qm "$1"; }\n' + "\n".join(
        f'c "add {n}"' for n in names
    )
    t = Transcript(cwd=str(repo)).user(0, "go").bash(1, loop, "")
    s = parsed(tmp_path, t)
    assert [c["hash"] for c in s["commits"]] == hashes
    assert all(f"`{h}`" in sd.card(s) for h in hashes)


def test_scratch_commit_listed_once_a_hosted_remote_has_it(
    tmp_path, repo, monkeypatch
):
    h = commit_at(repo, "b", "try it", 1)
    t = Transcript(cwd=str(repo)).user(0, "go")
    t.bash(1, "git commit -m 'try it'", f"[main {h}] try it")
    monkeypatch.setattr(sd, "SCRATCH", sd.re.compile("/work$"))

    def listed():
        return [c["hash"] for c in parsed(tmp_path, t)["commits"]]

    remote = git(repo, "remote", "get-url", "origin")
    git(repo, "remote", "set-url", "origin", "git@example.org:x/y")
    assert listed() == []
    git(repo, "remote", "set-url", "origin", remote)
    git(repo, "push", "-q", "origin", "main")
    assert listed() == []
    git(repo, "remote", "set-url", "origin", "git@example.org:x/y")
    assert listed() == [h]


def test_commit_with_unreadable_subject_found_by_time(tmp_path, repo):
    h = commit_at(repo, "g", 'say "hi"', 20)
    other = commit_at(repo, "o", "made by someone else", 40)
    t = (
        Transcript(cwd=str(repo))
        .user(0, "go")
        .bash(20, 'git commit -qm "$MSG"', "")
        .reply(60, "ok")
    )
    got = [c["hash"] for c in parsed(tmp_path, t)["commits"]]
    assert got == [h] and other not in got


def test_quoted_subject_matches_its_shell_form(tmp_path, repo):
    h = commit_at(repo, "q", 'drop `x`, say "hi"', 3)
    cmd = 'git commit -qm "drop \\`x\\`, say \\"hi\\""'
    t = Transcript(cwd=str(repo)).user(0, "go").bash(1, cmd, "")
    assert [c["hash"] for c in parsed(tmp_path, t)["commits"]] == [h]


@pytest.mark.parametrize(
    "cmd",
    [
        "cd {repo}; git add f; git commit -m 'add f'",
        "git status\ncd {repo}\ngit commit -m 'add f'",
        "cd {parent} && cd work && git commit -m 'add f'",
        "cd {parent}; git -C work commit -m 'add f'",
    ],
)
def test_commit_booked_where_the_command_went(tmp_path, repo, cmd):
    (repo / "f").write_text("f")
    git(repo, "add", "f")
    git(repo, "commit", "-qm", "add f")
    h = git(repo, "rev-parse", "--short=7", "HEAD")
    cmd = cmd.format(repo=repo, parent=repo.parent)
    t = (
        Transcript(cwd=str(tmp_path))
        .user(0, "go")
        .bash(1, cmd, f"[main {h}] add f")
    )
    c = parsed(tmp_path, t)["commits"][0]
    assert (c["hash"], c["repo"], c["pushed"]) == (h, str(repo), False)


def test_commit_in_unknown_repo_is_not_booked_to_the_cwd(tmp_path, repo):
    t = (
        Transcript(cwd=str(repo))
        .user(0, "go")
        .bash(1, 'cd "$D"; git commit -m "x"', "[main abcdef1] x")
    )
    c = parsed(tmp_path, t)["commits"][0]
    assert (c["hash"], c["repo"]) == ("abcdef1", "unknown repo")


def test_commit_from_a_removed_worktree_found_in_the_sessions_repo(
    tmp_path, repo
):
    first = commit_at(repo, "m", "on main", 1)
    merged = commit_at(repo, "w", "in a worktree", 5)
    other = commit_at(repo, "z", "made by someone else", 5)
    t = (
        Transcript(cwd=str(tmp_path))
        .user(0, "go")
        .bash(1, f"cd {repo} && git commit -qm 'on main'", "")
        .bash(5, "cd $W/wt && git commit -qm 'in a worktree'", "")
        .reply(9, "ok")
    )
    got = [c["hash"] for c in parsed(tmp_path, t)["commits"]]
    assert got == [first, merged] and other not in got


def test_retried_commit_listed_once(tmp_path, repo):
    (repo / "e").write_text("e")
    git(repo, "add", "e")
    git(repo, "commit", "-qm", "add e")
    h = git(repo, "rev-parse", "--short=7", "HEAD")
    t = (
        Transcript(cwd=str(repo))
        .user(0, "go")
        .bash(1, 'git commit -qm "add e"', "error: gpg failed to sign")
        .bash(2, 'git commit -qm "add e"', "")
    )
    s = parsed(tmp_path, t)
    assert [c["hash"] for c in s["commits"]] == [h]


def test_closing_skips_filler(tmp_path):
    t = (
        Transcript()
        .user(0, "q")
        .reply(
            1,
            "The config now builds and the timer runs hourly on every host"
            " with transcripts.",
        )
        .reply(2, "Done.")
    )
    assert sd.closing(parsed(tmp_path, t)["replies"]).startswith(
        "The config now builds"
    )
    assert (
        sd.closing(
            [
                "Gern geschehen.",
                "Let me check that again before we go on with it.",
            ]
        )
        == ""
    )


def test_trivial_sessions_fold_into_quick_line(tmp_path):
    projects = tmp_path / "projects"
    Transcript().user(0, "hi").reply(1, "hello").save(
        projects, "a" * 8 + "-0000-0000-0000-000000000000"
    )
    Transcript().user(0, "do it").edit(1, "/x/f.py").user(2, "more").save(
        projects, "b" * 8 + "-0000-0000-0000-000000000000"
    )
    out = sd.render(
        loaded(projects), "day", by_day=False
    )
    assert (
        "**Quick** (1 prompt, no output seen): " in out
        and "`aaaaaaaa` out ≥5" in out
    )
    assert out.count("\n### ") == 1 and "✎ f.py" in out


def test_write_day_only_on_change_and_never_creates_day_dirs(tmp_path):
    projects, stuff = tmp_path / "projects", tmp_path / "stuff"
    Transcript().user(0, "q").reply(1, "a").save(projects)
    sessions = loaded(projects)
    d = sessions[0]["start"].date()
    assert sd.write_day(stuff, "h", d, sessions) == "no dir"
    day_dir = stuff / f"{d:%Y-%m}" / f"{d:%d}-h"
    day_dir.mkdir(parents=True)
    assert sd.write_day(stuff, "h", d, sessions) == "written"
    assert sd.write_day(stuff, "h", d, sessions) == "unchanged"
    assert (
        (day_dir / "autogen" / sd.FILE_NAME)
        .read_text()
        .startswith(f"# Claude Code sessions {d:%Y-%m-%d}")
    )
    assert sd.write_day(stuff, "h", d, []) == "removed"
    assert not (day_dir / "autogen" / sd.FILE_NAME).exists()
    assert sd.write_day(stuff, "h", d, []) == "empty"


def day_file(stuff, sessions):
    """The digest of the sessions' day, its dir made; and that day."""
    d = sessions[0]["start"].date()
    day_dir = stuff / f"{d:%Y-%m}" / f"{d:%d}-h"
    day_dir.mkdir(parents=True, exist_ok=True)
    return day_dir / "autogen" / sd.FILE_NAME, d


def fresh(projects):
    """As the next hourly run sees it: git is asked again."""
    sd.toplevel.cache_clear()
    sd.branch_commits.cache_clear()
    return loaded(projects)


def test_commit_of_a_deleted_clone_stays_in_the_days_file(tmp_path, repo):
    h = commit_at(repo, "b", "add b", 1)
    git(repo, "push", "-q", "origin", "main")
    projects, stuff = tmp_path / "projects", tmp_path / "stuff"
    Transcript(cwd=str(tmp_path)).user(0, "go").bash(
        1, f"cd {repo} && git commit -qm 'add b'", ""
    ).save(projects)
    sessions = fresh(projects)
    target, d = day_file(stuff, sessions)
    assert sd.write_day(stuff, "h", d, sessions) == "written"
    assert f"- ⎇ `{h}` add b\n" in target.read_text()
    shutil.rmtree(repo)
    sessions = fresh(projects)
    assert sessions[0]["commits"] == []
    assert sd.write_day(stuff, "h", d, sessions) == "written"
    out = target.read_text()
    assert f"- ⎇ `{h}` add b (not found now)\n" in out
    assert "**[unpushed]**" not in out.split("</details>")[1]
    assert out.count("\n### ") == 1 and "**Quick** (" not in out
    assert "1 commits" in out
    assert sd.write_day(stuff, "h", d, fresh(projects)) == "unchanged"


def test_commit_dropped_from_its_branch_is_not_carried(tmp_path, repo):
    commit_at(repo, "b", "add b", 1)
    projects, stuff = tmp_path / "projects", tmp_path / "stuff"
    Transcript(cwd=str(repo)).user(0, "go").bash(
        1, "git commit -qm 'add b'", ""
    ).save(projects)
    sessions = fresh(projects)
    target, d = day_file(stuff, sessions)
    sd.write_day(stuff, "h", d, sessions)
    assert "- ⎇ " in target.read_text().split("</details>")[1]
    git(repo, "reset", "-q", "--hard", "HEAD~1")  # the object stays
    sd.write_day(stuff, "h", d, fresh(projects))
    assert "- ⎇ " not in target.read_text().split("</details>")[1]


def test_stored_commits_read_from_old_and_new_files():
    sid = "981209c3-00a7-4fe8-919d-9c0b8f2285bc"
    text = "\n".join([
        "- ⎇ `hash` is the commit as on a branch today",
        "- ⎇ `aaaaaaa` outside any card",
        f"`{sid}` · `~/x` · 52m active · $10.07 · 16 prompts",
        "",
        "- ▸ check my bot",
        "- ⎇ `ab1b097` Run the bot twice daily",
        "- ⎇ `5c024cc` Bump checkout to v7 (+3 earlier)",
        "- ⎇ `d14e3e28` emacs: show it (was `dc03eaf`) **[unpushed]**",
        "- ⎇ `c79dab9` Flake Update (not found now)",
        "- ⎇ 2 commit attempt(s) not found in git",
    ])
    assert sd.stored_commits(text) == {
        sid: [
            ("ab1b097", "Run the bot twice daily"),
            ("5c024cc", "Bump checkout to v7"),
            ("d14e3e28", "emacs: show it"),
            ("c79dab9", "Flake Update"),
        ]
    }


def test_main_writes_the_start_day_of_a_session_touched_since(
    tmp_path, capsys
):
    projects, stuff = tmp_path / "projects", tmp_path / "stuff"
    path = Transcript().user(0, "q").reply(1, "a").save(projects)
    target, d = day_file(stuff, loaded(projects))
    args = ["--projects", str(projects), "--stuff", str(stuff)]
    write = ["--write", "--host", "h", *args]
    with pytest.raises(SystemExit):
        sd.main(["--write", *args])
    capsys.readouterr()
    sd.main(write)
    assert f"{d}: written (1 sessions)" in capsys.readouterr().err
    assert target.read_text().startswith("# Claude Code sessions 2026-11-20")
    sd.main(write)
    err = capsys.readouterr().err
    assert f"{d}: unchanged (1 sessions)" in err
    assert f"{date.today()}: no dir (0 sessions)" in err
    sd.main(["--date", str(d), *args])
    assert "**1 sessions**" in capsys.readouterr().out
    before = (datetime.now() - timedelta(days=3)).timestamp()
    os.utime(path, (before, before))
    sd.main(write)
    assert str(d) not in capsys.readouterr().err


def test_session_running_past_midnight_stays_on_its_start_day(tmp_path):
    local = T0.astimezone()
    late = (23 * 60 + 50 - local.hour * 60 - local.minute) % 1440
    projects = tmp_path / "projects"
    Transcript().user(late, "q").reply(late + 4, "a").user(
        late + 20, "more"
    ).reply(late + 22, "b").save(projects)
    s = sd.load(projects, T0)[0]
    d, next_day = s["start"].date(), s["ts"][-1].date()
    assert next_day == d + timedelta(days=1)
    assert [len(sd.pick([s], x, x)) for x in (d, next_day)] == [1, 0]
    assert s["active"] == 6  # the 16 minutes between the replies are away


def test_resumed_session_rewrites_its_start_day():
    today = date(2026, 11, 24)
    old = dict(
        start=datetime(2026, 11, 3, 10, tzinfo=timezone.utc).astimezone(),
        mtime=sd.midnight(today),
    )
    stale = dict(
        start=datetime(2026, 11, 2, 10, tzinfo=timezone.utc).astimezone(),
        mtime=sd.midnight(today - timedelta(days=5)),
    )
    assert sd.days_to_write([old, stale], today) == {
        today,
        today - timedelta(days=1),
        old["start"].date(),
    }


A = sd.ARTIFACT_URL
U1, U2, U3, U4 = (f"{c * 8}-1111-2222-3333-444444444444" for c in "abcd")


def page(url, **tur):
    return dict(url=url, owned=True) | tur


def test_artifact_pages_new_updated_and_noise_ignored(tmp_path):
    t = (
        Transcript()
        .user(0, "make a page")
        .edit(1, "/s/p.html")
        .tool(1, "Artifact", dict(action="quickstart"), "rules", {})
        .tool(2, "Artifact", dict(file_path="/s/p.html"), "boom", error=True)
        .tool(
            3,
            "Artifact",
            dict(file_path="/s/p.html"),
            "Created",
            page(A + "Page1", title="Plan [draft]", updated=False, seq=1),
        )
        .tool(
            4,
            "Artifact",
            dict(url=A + "Page1", asset=True, file_path="/s/x.png"),
            "Assets uploaded",
            dict(written=dict(url=A + "Page1"), asset_uploads={}),
        )
        .tool(
            5,
            "Artifact",
            dict(file_path="/s/p.html"),
            "Updated",
            page(A + "Page1", title="Plan [draft]", updated=True, seq=3),
        )
        .tool(
            6,
            "Artifact",
            dict(url=A + "Old", file_path="/s/o.html"),
            "Updated",
            page(A + "Old", title="Old page", updated=True, seq=7),
        )
        .tool(
            7,
            "Artifact",
            dict(type_url=A + "Type", title="Deck"),
            "Created from type",
            page(A + "Deck", title="Deck", created_from_type=True),
        )
        .tool(
            8,
            "Artifact",
            dict(url=A + "Deck", file_path="/s/d.json"),
            "Updated",
            page(A + "Deck", title="Deck", updated=True, seq=2),
        )
        .tool(9, "Artifact", dict(action="open", url=A + "Zzz"), "ok", {})
    )
    s = parsed(tmp_path, t)
    assert list(s["artifacts"]) == [A + "Page1", A + "Old", A + "Deck"]
    out = sd.card(s)
    assert f"- ◈ [Plan \\[draft\\]]({A}Page1) new · v3" in out
    assert f"- ◈ [Old page]({A}Old) updated · v7" in out
    assert f"- ◈ [Deck]({A}Deck) new · v2" in out
    assert "3 artifacts" in out
    assert out.index("◈") < out.index("✎ p.html")


def test_docs_created_edited_and_resolved_by_any_frame(tmp_path):
    def frame(slug, short):
        return dict(slug=slug, url=A + short, artifactUrl=A + short)

    def edit(doc):
        return dict(container=dict(kind="project", id=doc), payload={})

    t = (
        Transcript()
        .user(0, "write notes")
        .docs(1, "guide", dict(items=["topic.index"]), {})
        .docs(
            2,
            "batch",
            dict(container=dict(kind="project", create=dict(name="Pod")),
                 batch=[]),
            dict(verdict="allow", acks=[], frame=frame(U1, "Doc1")),
        )
        .docs(3, "update", edit(U1), dict(verdict="allow", rev=4))
        # An older doc: the read that maps its slug comes after the edit.
        .docs(4, "update", edit(U2), dict(verdict="allow", rev=2))
        .docs(
            5,
            "read",
            dict(container=dict(kind="project", id=U2)),
            dict(verdict="allow", rev=2, frame=frame(U2, "Doc2")),
            prefix="<artifact-content-authored-by-others/>\nData.\n",
        )
        .docs(6, "update", edit("Short7"), dict(verdict="allow", rev=3))
        .docs(7, "update", edit(U3), dict(verdict="allow", rev=1))
        .docs(8, "update", edit(U4), dict(verdict="deny", reason="x"))
    )
    s = parsed(tmp_path, t)
    lines = [x for x in sd.card(s).splitlines() if "◈" in x]
    assert lines == [
        f"- ◈ [Pod]({A}Doc1) new · rev 4",
        f"- ◈ [Claude Doc]({A}Doc2) edited · rev 2",
        f"- ◈ [Claude Doc]({A}Short7) edited · rev 3 (+1 more)",
    ]
    assert sd.artifact_line(s["artifacts"][U3], 140) == (
        "- ◈ Claude Doc `cccccccc` edited · rev 1"
    )


def test_pages_published_through_the_artifacts_server(tmp_path):
    def call(t, minute, tool, inp, **result):
        text = json.dumps(dict(slug=U1, **result))
        t.tool(minute, sd.PAGES + tool, inp, [dict(type="text", text=text)])

    t = Transcript().user(0, "publish")
    call(t, 1, "guide", dict(topic="pages"), url=A + "No")
    call(t, 2, "publish_files", dict(title="P"), url=A + "P", title="P", seq=1)
    call(t, 3, "publish_files", dict(slug=U1), url=A + "P", title=None, seq=2)
    call(t, 4, "edit_version", dict(slug=U2), url=A + "Q", title="Q", seq=9)
    call(t, 5, "create_from_type", dict(slug=U3), url=A + "D", title="D")
    lines = [x for x in sd.card(parsed(tmp_path, t)).splitlines() if "◈" in x]
    assert lines == [
        f"- ◈ [P]({A}P) new · v2",
        f"- ◈ [Q]({A}Q) updated · v9",
        f"- ◈ [D]({A}D) new",
    ]


def test_one_prompt_that_publishes_gets_a_card(tmp_path):
    projects = tmp_path / "projects"
    Transcript().user(0, "tier list page").tool(
        1,
        "Artifact",
        dict(file_path="/s/t.html"),
        "Created",
        page(A + "Tier", title="Tiers", updated=False, seq=1),
    ).save(projects)
    out = sd.render(
        loaded(projects), "day", by_day=False
    )
    assert "**Quick** (" not in out and out.count("\n### ") == 1
    assert "1 artifacts" in out and f"[Tiers]({A}Tier) new · v1" in out
