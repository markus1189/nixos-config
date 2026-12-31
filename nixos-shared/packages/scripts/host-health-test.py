"""Tests for host-health's render() and write().

Run: HOST_HEALTH=path/to/host-health.py pytest host-health-test.py
"""

import importlib.util
import os
from datetime import date
from pathlib import Path

spec = importlib.util.spec_from_file_location(
    "host_health",
    os.environ.get(
        "HOST_HEALTH", Path(__file__).with_name("host-health.py")
    ),
)
hh = importlib.util.module_from_spec(spec)
spec.loader.exec_module(hh)

NOW = 1_800_000_000


def clean():
    return {
        "_errors": {},
        "failed": {"system": [], "user": []},
        "upgrade": None,
        "timers": [],
        "journal": [],
        "disks": [{"mount": "/", "pct": 74, "free_gb": 261.3}],
        "memory": {"avail_pct": 37, "swap_used_gb": 19.2, "psi_full": 0.0},
        "facts": {"reboot_pending": "yes"},
    }


def test_clean_host_has_no_issues_and_reboot_is_only_a_fact():
    out = hh.render(clean(), "h", NOW)
    assert "✅ No issues." in out
    assert "reboot_pending: yes" in out.split("## Facts")[1]
    assert "disk_root_pct: 74" in out


def test_each_problem_becomes_an_issue():
    d = clean()
    d["failed"]["user"] = [
        {"unit": "x.service", "sub": "failed", "since": NOW - 7200}
    ]
    d["upgrade"] = {"result": "exit-code", "status": "1", "last": None}
    d["timers"] = [{"scope": "system", "unit": "t.timer", "next": NOW - 1e4}]
    d["disks"].append({"mount": "/boot", "pct": 95, "free_gb": 0.1})
    d["memory"]["psi_full"] = 12.0
    out = hh.render(d, "h", NOW)
    assert "6 issue(s)" in out
    assert "🔴 user unit `x.service` failed (failed, since 2h ago)" in out
    assert "`nixos-upgrade` result exit-code" in out
    assert "last fired never" in out
    assert "timer `t.timer` overdue" in out
    assert "🔴 disk `/boot` 95%" in out
    assert "memory pressure" in out


def test_ssh_agent_without_keys_is_an_issue_only_where_asked(monkeypatch):
    class P:
        returncode, stderr = 1, ""

    monkeypatch.setattr(hh.subprocess, "run", lambda *a, **k: P)
    monkeypatch.setenv("SSH_AUTH_SOCK", "/x")
    monkeypatch.delenv("HOST_HEALTH_SSH_AGENT", raising=False)
    assert hh.ssh_agent() is None
    monkeypatch.setenv("HOST_HEALTH_SSH_AGENT", "1")
    d = clean()
    d["ssh_agent"] = hh.ssh_agent()
    assert "🟠 ssh-agent holds no key" in hh.render(d, "h", NOW)
    P.returncode = 0
    d["ssh_agent"] = hh.ssh_agent()
    assert "✅ No issues." in hh.render(d, "h", NOW)


def test_failed_upgrade_names_the_first_failed_build():
    d = clean()
    d["upgrade"] = {"result": "exit-code", "status": "1", "last": NOW}
    assert "result exit-code (exit 1)\n" in hh.render(d, "h", NOW)
    d["upgrade"]["failed_build"] = "hplip-3.26.6-plugin.run"
    out = hh.render(d, "h", NOW)
    assert "(exit 1), first failed build `hplip-3.26.6-plugin.run`" in out


def test_first_failed_build_takes_the_root_cause(monkeypatch):
    class P:
        stdout = (
            "error: Cannot build '/nix/store/ia6v-hplip-plugin.run.drv'.\n"
            "error: Cannot build '/nix/store/8hd8-hplip.drv'.\n"
        )

    monkeypatch.setattr(hh.subprocess, "run", lambda *a, **k: P)
    assert hh.first_failed_build("x") == "hplip-plugin.run"
    P.stdout = ""
    assert hh.first_failed_build("x") is None
    assert hh.first_failed_build("") is None


def test_failed_collector_is_reported_not_hidden():
    d = clean()
    del d["journal"]
    d["_errors"]["journal"] = "PermissionError: nope"
    out = hh.render(d, "h", NOW)
    assert "🟡 section `journal` unavailable: PermissionError" in out
    assert "journal_errors_24h" not in out


def test_journal_is_summary_not_issue():
    d = clean()
    d["journal"] = [{"unit": "a", "count": 700, "sample": "boom"}]
    out = hh.render(d, "h", NOW)
    assert "✅ No issues." in out
    assert "700 `a`: boom" in out


def test_collect_isolates_exceptions(monkeypatch):
    def boom():
        raise RuntimeError("x")

    monkeypatch.setattr(hh, "COLLECTORS", {"disks": boom, "facts": dict})
    d = hh.collect()
    assert d["_errors"] == {"disks": "RuntimeError: x"}
    assert d["facts"] == {}


def test_write_needs_day_dir_and_skips_unchanged(tmp_path):
    assert hh.write(tmp_path, "h", "x") == "no dir"
    d = date.today()
    (tmp_path / f"{d:%Y-%m}" / f"{d:%d}-h").mkdir(parents=True)
    assert hh.write(tmp_path, "h", "x") == "written"
    assert hh.write(tmp_path, "h", "x") == "unchanged"
    assert (tmp_path / f"{d:%Y-%m}" / f"{d:%d}-h" / "autogen" / hh.FILE_NAME).read_text() == "x"
