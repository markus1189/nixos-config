# ~/Stuff, the date-organized note tree, set up the same way on every host
# that imports this (laptop/home.nix, nuc/home.nix). Notes and code sync
# between hosts (the `stuff` folder in ../../syncthing.nix); the rest of the
# tree is per machine. Tooling and agent instructions come from here, so the
# hosts cannot drift apart. Generated indexes (llms.txt, INDEX.md,
# .kb/series/) are data and stay in ~/Stuff, written by kb-index.
{ pkgs, osConfig, ... }:
{
  home.packages = [
    # On PATH for agents: `stuff-today --default` names today's DD-<host> dir.
    pkgs.myScripts.stuffToday
    pkgs.myScripts.stuffWeek
    pkgs.myScripts.kbIndex
    pkgs.myScripts.backupStuff
    # For agents navigating the tree by hand (see AGENTS.md); kb-index
    # needs neither, it pins its own fd.
    pkgs.treemd
    pkgs.fd
  ];

  # Store symlinks, read-only: change them here, not in ~/Stuff. force,
  # because each host had its own hand-edited copy in the way.
  home.file."Stuff/AGENTS.md" = {
    source = pkgs.replaceVars ./AGENTS.md {
      syncExtensions = builtins.concatStringsSep " " (import ../../stuff-patterns.nix).syncExtensions;
    };
    force = true;
  };
  home.file."Stuff/CLAUDE.md" = {
    text = "@AGENTS.md\n";
    force = true;
  };

  # Roll ~/Stuff/Today over to the new day before anything reads it
  # (flameshot savePath, rofi-today, /stuff-it), not only when a shell runs cdt.
  systemd.user.services.stuff-today = {
    Unit.Description = "Create today's ~/Stuff dirs and repoint ~/Stuff/Today";
    Service = {
      Type = "oneshot";
      ExecStart = [
        "${pkgs.myScripts.stuffToday}/bin/stuff-today"
        "${pkgs.myScripts.stuffWeek}/bin/stuff-week"
      ];
    };
  };

  systemd.user.timers.stuff-today = {
    Unit.Description = "Daily ~/Stuff/Today rollover";
    Timer = {
      OnCalendar = "*-*-* 00:00:05";
      # At user-manager start (login). On the timer rather than a
      # default.target WantedBy on the service, so home-manager activation
      # does not run it; stuff-today is idempotent, so reruns are harmless.
      OnStartupSec = "0";
      # Powered off over midnight; suspend catches up without it.
      Persistent = true;
    };
    Install.WantedBy = [ "timers.target" ];
  };

  # Verbatim Friction lists from this host's Claude Code transcripts into
  # today's and yesterday's DD-<host>/autogen/autogen-friction-digest.md, rewritten only on change.
  systemd.user.services.friction-digest = {
    Unit = {
      Description = "Collect Claude Code Friction lists into ~/Stuff";
      # A user that never ran Claude Code (e.g. mediacenter on nuc) has nothing to collect.
      ConditionPathIsDirectory = "%h/.claude/projects";
    };
    Service = {
      Type = "oneshot";
      # Resume and login make both timers due at once; the day dir must exist first.
      ExecStartPre = "${pkgs.myScripts.stuffToday}/bin/stuff-today --default";
      ExecStart = "${pkgs.frictionDigest}/bin/friction-digest --write --host ${osConfig.my.hostTag}";
    };
  };

  # One card per Claude Code session into DD-<host>/autogen/autogen-session-digest.md: today,
  # yesterday, and the start day of every session resumed since, rewritten only on change.
  systemd.user.services.session-digest = {
    Unit = {
      Description = "Digest Claude Code sessions into ~/Stuff";
      ConditionPathIsDirectory = "%h/.claude/projects";
    };
    Service = {
      Type = "oneshot";
      ExecStartPre = "${pkgs.myScripts.stuffToday}/bin/stuff-today --default";
      ExecStart = "${pkgs.myScripts.sessionDigest}/bin/session-digest --write --host ${osConfig.my.hostTag}";
    };
  };

  systemd.user.timers.session-digest = {
    Unit.Description = "Hourly Claude Code session digest";
    Timer = {
      OnCalendar = "hourly";
      OnStartupSec = "0";
      Persistent = true;
    };
    Install.WantedBy = [ "timers.target" ];
  };

  # llms.txt and INDEX.md are per host (syncthing ignores them), so each
  # host must build its own; scheduled agents start at llms.txt.
  systemd.user.services.kb-index = {
    Unit.Description = "Rebuild ~/Stuff indexes (llms.txt, INDEX.md, .kb/series)";
    Service = {
      Type = "oneshot";
      ExecStart = "${pkgs.myScripts.kbIndex}/bin/kb-index";
    };
  };

  systemd.user.timers.kb-index = {
    Unit.Description = "Hourly ~/Stuff index rebuild";
    Timer = {
      OnCalendar = "hourly";
      OnStartupSec = "0";
      Persistent = true;
    };
    Install.WantedBy = [ "timers.target" ];
  };

  # Failed units, overdue timers, autoUpgrade, disk, memory and a 24h journal
  # error summary into DD-<host>/autogen/autogen-host-health.md; each day's last
  # write stays as that day's snapshot, its Facts block keyed for trends.
  systemd.user.services.host-health = {
    Unit.Description = "Snapshot host health into ~/Stuff";
    Service = {
      Type = "oneshot";
      ExecStartPre = "${pkgs.myScripts.stuffToday}/bin/stuff-today --default";
      ExecStart = "${pkgs.myScripts.hostHealth}/bin/host-health --write --host ${osConfig.my.hostTag}";
    };
  };

  systemd.user.timers.host-health = {
    Unit.Description = "Hourly host health snapshot";
    Timer = {
      OnCalendar = "hourly";
      OnStartupSec = "0";
      Persistent = true;
    };
    Install.WantedBy = [ "timers.target" ];
  };

  systemd.user.timers.friction-digest = {
    Unit.Description = "Hourly Friction digest";
    Timer = {
      OnCalendar = "hourly";
      OnStartupSec = "0";
      Persistent = true;
    };
    Install.WantedBy = [ "timers.target" ];
  };
}
