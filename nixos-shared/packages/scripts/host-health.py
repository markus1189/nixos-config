"""Health snapshot of this host for agents: what is broken, plus stable facts.

host-health --write --host TAG
    (over)write ~/Stuff/YYYY-MM/DD-TAG/autogen/autogen-host-health.md, only
    if its content changed; yesterday's file stays as that day's last snapshot
host-health
    print the snapshot

Every section is collected on its own: one that fails renders as
"unavailable" instead of hiding the others.
"""

import argparse
import json
import os
import re
import subprocess
import sys
import time
from datetime import date, datetime
from pathlib import Path

# Replaced with store paths by the Nix build; a user unit's PATH has neither.
SYSTEMD_BIN = "@systemd@"
if SYSTEMD_BIN.startswith("@"):
    SYSTEMCTL, JOURNALCTL = "systemctl", "journalctl"
else:
    SYSTEMCTL = f"{SYSTEMD_BIN}/systemctl"
    JOURNALCTL = f"{SYSTEMD_BIN}/journalctl"
OPENSSH_BIN = "@openssh@"
SSH_ADD = (
    "ssh-add" if OPENSSH_BIN.startswith("@") else f"{OPENSSH_BIN}/ssh-add"
)

FILE_NAME = "autogen-host-health.md"
MOUNTS = ["/", "/nix", "/home", "/boot"]
DISK_WARN, DISK_CRIT = 80, 90  # p1g8 sat at 74% when this was written
MEM_AVAIL_WARN = 10  # percent of RAM; swap use alone is normal here
MEM_PSI_WARN = 5.0  # memory "full" avg300; 0.00 on a healthy p1g8
UPGRADE_STALE_H = 48  # nightly timer; one missed night is a suspend
TIMER_GRACE_S = 3600
JOURNAL_TOP = 10
# p1g8 logs ~700 err lines a day, mostly podman scopes with hashed names.
HASH = re.compile(r"[0-9a-f]{12,}")
CANNOT_BUILD = re.compile(r"Cannot build '/nix/store/[^-']+-([^']+)\.drv'")


def run(*cmd):
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=30, check=True
    ).stdout


def show(unit, *props, user=False):
    out = run(
        SYSTEMCTL,
        *(["--user"] if user else []),
        "show",
        "--timestamp=unix",
        unit,
        *[f"-p{p}" for p in props],
    )
    return dict(line.split("=", 1) for line in out.splitlines() if line)


def unix(ts):
    """`--timestamp=unix` value ('@1796…' or '') to epoch seconds or None."""
    return int(ts[1:]) if ts.startswith("@") else None


def failed_units():
    res = {}
    for scope, flag in (("system", []), ("user", ["--user"])):
        units = json.loads(
            run(SYSTEMCTL, *flag, "--failed", "--output=json", "--no-pager")
        )
        for u in units:
            since = show(u["unit"], "StateChangeTimestamp", user=bool(flag))
            u["since"] = unix(since.get("StateChangeTimestamp", ""))
        res[scope] = units
    return res


def first_failed_build(invocation):
    """The derivation that failed first; the later ones only needed it."""
    if not invocation:
        return None
    # Not run(): journalctl -g exits 1 when nothing matches.
    out = subprocess.run(
        [
            JOURNALCTL, f"_SYSTEMD_INVOCATION_ID={invocation}",
            "-g", "error: Cannot build", "-o", "cat", "-q", "--no-pager",
        ],
        capture_output=True, text=True, timeout=30,
    ).stdout
    m = CANNOT_BUILD.search(out)
    return m and m[1]


def upgrade():
    svc = show(
        "nixos-upgrade.service",
        "LoadState", "Result", "ExecMainStatus", "InvocationID",
    )
    if svc.get("LoadState") != "loaded":
        return None
    # The timer's stamp survives reboots; the service's timestamps do not.
    timer = show("nixos-upgrade.timer", "LastTriggerUSec")
    return {
        "result": svc.get("Result", ""),
        "status": svc.get("ExecMainStatus", ""),
        "last": unix(timer.get("LastTriggerUSec", "")),
        "failed_build": None if svc.get("Result") == "success"
        else first_failed_build(svc.get("InvocationID")),
    }


def ssh_agent():
    """Opt-in: nuc's agent is always empty, and a desktop login puts
    SSH_AUTH_SOCK into every user unit, so that one can't be the switch."""
    if not os.environ.get("HOST_HEALTH_SSH_AGENT"):
        return None
    p = subprocess.run(
        [SSH_ADD, "-l"], capture_output=True, text=True, timeout=30
    )
    if p.returncode not in (0, 1):  # 1: agent runs but holds no key
        raise RuntimeError(p.stderr.strip())
    return {"empty": p.returncode == 1}


def overdue_timers():
    res = []
    for scope, flag in (("system", []), ("user", ["--user"])):
        timers = json.loads(
            run(SYSTEMCTL, *flag, "list-timers", "--output=json", "--no-pager")
        )
        for t in timers:
            nxt = (t.get("next") or 0) / 1e6
            if nxt and nxt < time.time() - TIMER_GRACE_S:
                res.append({"scope": scope, "unit": t["unit"], "next": nxt})
    return res


def journal_errors():
    out = run(
        JOURNALCTL, "-p", "err", "--since", "-24h", "-o", "json",
        "-q", "--no-pager",
    )
    groups = {}
    for line in out.splitlines():
        e = json.loads(line)
        key = (
            e.get("_SYSTEMD_USER_UNIT")
            or e.get("_SYSTEMD_UNIT")
            or ("kernel" if e.get("_TRANSPORT") == "kernel" else None)
            or e.get("SYSLOG_IDENTIFIER")
            or "?"
        )
        key = HASH.sub("*", key)
        msg = e.get("MESSAGE", "")
        if isinstance(msg, list):  # binary payloads come as byte arrays
            msg = bytes(msg).decode(errors="replace")
        g = groups.setdefault(key, {"unit": key, "count": 0})
        g["count"] += 1
        g["sample"] = " ".join(str(msg).split())[:140]
    return sorted(groups.values(), key=lambda g: -g["count"])


def disks():
    res, seen = [], set()
    for m in MOUNTS:
        try:
            st = os.statvfs(m)
        except FileNotFoundError:
            continue
        # btrfs subvolumes differ in st_dev and f_fsid but share counters.
        key = (st.f_blocks, st.f_bfree, st.f_frsize)
        if key in seen:
            continue
        seen.add(key)
        total = st.f_blocks * st.f_frsize
        avail = st.f_bavail * st.f_frsize
        used = total - st.f_bfree * st.f_frsize
        res.append({
            "mount": m,
            # df's Use%: used / (used + available to users)
            "pct": round(100 * used / (used + avail)) if total else 0,
            "free_gb": round(avail / 1e9, 1),
        })
    return res


def memory():
    info = {}
    for line in Path("/proc/meminfo").read_text().splitlines():
        k, v = line.split(":", 1)
        info[k] = int(v.split()[0]) * 1024
    psi = {}
    for line in Path("/proc/pressure/memory").read_text().splitlines():
        kind, *fields = line.split()
        psi[kind] = float(dict(f.split("=") for f in fields)["avg300"])
    swap_used = info["SwapTotal"] - info["SwapFree"]
    return {
        "avail_pct": round(100 * info["MemAvailable"] / info["MemTotal"]),
        "swap_used_gb": round(swap_used / 1e9, 1),
        "psi_full": psi.get("full", 0.0),
    }


def facts():
    res = {}
    uptime = float(Path("/proc/uptime").read_text().split()[0])
    res["uptime_days"] = round(uptime / 86400, 1)
    gen = Path("/nix/var/nix/profiles/system").lstat().st_mtime
    res["system_generation_age_days"] = round((time.time() - gen) / 86400, 1)
    booted = os.path.realpath("/run/booted-system/kernel")
    current = os.path.realpath("/run/current-system/kernel")
    res["reboot_pending"] = "yes" if booted != current else "no"
    # A task stuck in D state inflates IO pressure (i915_flip kworkers on
    # p1g8), so they are listed instead of thresholding io PSI.
    stuck = []
    for p in Path("/proc").iterdir():
        if not p.name.isdigit():
            continue
        try:
            stat = (p / "stat").read_text()
        except OSError:
            continue
        comm = stat[stat.index("(") + 1:stat.rindex(")")]
        if stat[stat.rindex(")") + 2] == "D":
            stuck.append(comm)
    res["d_state_tasks"] = ", ".join(sorted(stuck)) or "none"
    return res


COLLECTORS = {
    "failed": failed_units,
    "upgrade": upgrade,
    "ssh_agent": ssh_agent,
    "timers": overdue_timers,
    "journal": journal_errors,
    "disks": disks,
    "memory": memory,
    "facts": facts,
}


def collect():
    data = {"_errors": {}}
    for name, fn in COLLECTORS.items():
        try:
            data[name] = fn()
        except Exception as e:  # noqa: BLE001 — one section, not the file
            data["_errors"][name] = f"{type(e).__name__}: {e}"[:200]
    return data


def ago(ts, now):
    if ts is None:
        return "never"
    h = (now - ts) / 3600
    return f"{h:.0f}h ago" if h < 48 else f"{h / 24:.0f}d ago"


def render(data, host, now):
    issues = []  # (mark, text)
    for scope, units in (data.get("failed") or {}).items():
        for u in units:
            issues.append((
                "🔴",
                f"{scope} unit `{u['unit']}` failed"
                f" ({u.get('sub', '')}, since {ago(u.get('since'), now)})",
            ))
    up = data.get("upgrade")
    if up:
        if up["result"] != "success":
            build = up.get("failed_build")
            issues.append((
                "🔴",
                f"`nixos-upgrade` result {up['result']}"
                f" (exit {up['status']})"
                + (f", first failed build `{build}`" if build else ""),
            ))
        if up["last"] is None or now - up["last"] > UPGRADE_STALE_H * 3600:
            issues.append((
                "🟠", f"`nixos-upgrade.timer` last fired {ago(up['last'], now)}"
            ))
    if (data.get("ssh_agent") or {}).get("empty"):
        issues.append((
            "🟠", "ssh-agent holds no key: atuin-sync and git over ssh fail"
            " until `ssh-add`",
        ))
    for t in data.get("timers") or []:
        issues.append((
            "🟠",
            f"{t['scope']} timer `{t['unit']}` overdue"
            f" (due {ago(t['next'], now)})",
        ))
    for d in data.get("disks") or []:
        if d["pct"] >= DISK_WARN:
            mark = "🔴" if d["pct"] >= DISK_CRIT else "🟠"
            issues.append((
                mark, f"disk `{d['mount']}` {d['pct']}% used"
                f" ({d['free_gb']} GB free)",
            ))
    mem = data.get("memory")
    if mem and (
        mem["avail_pct"] < MEM_AVAIL_WARN or mem["psi_full"] > MEM_PSI_WARN
    ):
        issues.append((
            "🟠", f"memory pressure: {mem['avail_pct']}% available,"
            f" PSI full avg300 {mem['psi_full']}",
        ))
    for name, err in data["_errors"].items():
        issues.append(("🟡", f"section `{name}` unavailable: {err}"))

    stamp = datetime.fromtimestamp(now).strftime("%Y-%m-%d %H:%M")
    out = [f"# Host health {host} ({stamp})", ""]
    if issues:
        out.append(f"{len(issues)} issue(s):")
        out.append("")
        out += [f"- {m} {t}" for m, t in issues]
    else:
        out.append("✅ No issues.")

    journal = data.get("journal")
    if journal:
        total = sum(g["count"] for g in journal)
        out += [
            "",
            f"## Journal errors, last 24h ({total} lines,"
            f" top {min(JOURNAL_TOP, len(journal))} of {len(journal)} units)",
            "",
            "Background noise on most hosts; read when an issue above"
            " points here.",
            "",
        ]
        for g in journal[:JOURNAL_TOP]:
            out.append(f"- {g['count']:>4} `{g['unit']}`: {g['sample']}")

    # Stable keys: a trend is `rg '^disk_root_pct' ~/Stuff/*/*-HOST/FILE`.
    kv = {}
    for d in data.get("disks") or []:
        name = d["mount"].strip("/").replace("/", "_") or "root"
        kv[f"disk_{name}_pct"] = d["pct"]
        kv[f"disk_{name}_free_gb"] = d["free_gb"]
    if mem:
        kv["mem_available_pct"] = mem["avail_pct"]
        kv["swap_used_gb"] = mem["swap_used_gb"]
        kv["mem_psi_full_avg300"] = mem["psi_full"]
    if "failed" in data:
        kv["failed_units"] = sum(len(u) for u in data["failed"].values())
    if "journal" in data:
        kv["journal_errors_24h"] = sum(g["count"] for g in journal)
    if up:
        kv["upgrade_last"] = ago(up["last"], now)
    kv.update(data.get("facts") or {})
    out += ["", "## Facts", "", "```"]
    out += [f"{k}: {v}" for k, v in kv.items()]
    out += ["```", ""]
    return "\n".join(out)


def write(stuff, host, text):
    """'written', 'unchanged' or 'no dir': day dirs belong to stuff-today."""
    d = date.today()
    day_dir = stuff / f"{d:%Y-%m}" / f"{d:%d}-{host}"
    if not day_dir.is_dir():
        return "no dir"
    target = day_dir / "autogen" / FILE_NAME
    if target.exists() and target.read_text() == text:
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
    ap.add_argument("--host", help="host tag in DD-<host>; needed by --write")
    ap.add_argument("--stuff", type=Path, default=Path.home() / "Stuff")
    args = ap.parse_args(argv)
    if args.write and not args.host:
        ap.error("--write needs --host")
    text = render(collect(), args.host or os.uname().nodename, time.time())
    if args.write:
        print(write(args.stuff, args.host, text))
    else:
        sys.stdout.write(text)


if __name__ == "__main__":
    main()
