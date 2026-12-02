#!/usr/bin/env python3
"""Collect input for the friction-triage agent.

Prints:
  PREVIOUS <path>             newest earlier triage report (or "PREVIOUS none")
  REPO <name> <path> <head> <date>  checkout as it is, with its HEAD commit date
  REPO <name> missing         not on this host: its findings stay "unchecked"
  DIGEST <path>               followed by the digest's full text
Exit 0 if there is a new digest or the previous report has open items,
1 otherwise (the caller turns that into a silent skip).
"""
import re
import socket
import subprocess
import sys
import time
from pathlib import Path

STUFF = Path.home() / "Stuff"
REPORT = "scheduled-agent-friction-triage-report.md"
# Without a previous report, look back this far.
FIRST_RUN_DAYS = 3
REPOS = {
    "nixos-config": Path.home() / "repos/nixos-config",
    "private-skills": Path.home() / "repos/projects/private-skills",
}


def newest_report() -> Path | None:
    reports = list(STUFF.glob(f"[0-9][0-9][0-9][0-9]-[0-9][0-9]/*/scheduled/{REPORT}"))
    return max(reports, key=lambda p: p.stat().st_mtime, default=None)


def repo_line(name: str, path: Path) -> str:
    if not (path / ".git").exists():
        return f"REPO {name} missing on {socket.gethostname()}"
    # No fetch: the checkout as it is. Its date lets the agent tell
    # "not done" from "checkout older than the finding".
    head = subprocess.run(["git", "-C", str(path), "log", "-1", "--format=%h %cs"], capture_output=True, text=True)
    return f"REPO {name} {path} {head.stdout.strip() or 'unreadable'}"


def main() -> int:
    prev = newest_report()
    since = prev.stat().st_mtime if prev else time.time() - FIRST_RUN_DAYS * 86400
    print(f"PREVIOUS {prev or 'none'}")
    for name, path in REPOS.items():
        print(repo_line(name, path))

    digests = sorted(
        p for p in STUFF.glob("[0-9][0-9][0-9][0-9]-[0-9][0-9]/*/autogen/autogen-friction-digest.md")
        if p.stat().st_mtime > since
    )
    for d in digests:
        print(f"\nDIGEST {d}\n{d.read_text()}")

    # The prompt makes the report's first line "OPEN: <n>".
    open_items = 0
    if prev:
        m = re.match(r"OPEN:\s*(\d+)", prev.read_text())
        open_items = int(m.group(1)) if m else 1  # unreadable: recheck rather than skip
    return 0 if digests or open_items else 1


if __name__ == "__main__":
    sys.exit(main())
