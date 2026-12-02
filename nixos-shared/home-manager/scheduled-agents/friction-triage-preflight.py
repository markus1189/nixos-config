#!/usr/bin/env python3
"""Skip check for friction-triage: exit 0 if yesterday has a friction
digest or the newest triage report has open items, 75 otherwise (any
other status is a crash the caller reports)."""
import re
import sys
from datetime import date, timedelta
from pathlib import Path

STUFF = Path.home() / "Stuff"


def main() -> int:
    y = date.today() - timedelta(days=1)
    # By day dir, not mtime: Syncthing keeps the sending host's mtime.
    if any(STUFF.glob(f"{y:%Y-%m}/{y:%d}-*/autogen/autogen-friction-digest.md")):
        return 0
    reports = sorted(STUFF.glob("[0-9][0-9][0-9][0-9]-[0-9][0-9]/*/scheduled/scheduled-agent-friction-triage-report.md"))
    if not reports:
        return 75
    m = re.match(r"OPEN:\s*(\d+)", reports[-1].read_text())
    return 0 if not m or int(m.group(1)) else 75  # unreadable: recheck rather than skip


if __name__ == "__main__":
    sys.exit(main())
