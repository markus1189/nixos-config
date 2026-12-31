{ pkgs, lib, ... }:
let
  claude = "${pkgs.masterPkgs.claude-code}/bin/claude";
  prefix = "scheduled-agent-";
  telegram = "${pkgs.notifySendTelegram}/bin/notifySendTelegram";
  # A preflight exits with this for "nothing to do"; the service passes it
  # on and ExecStopPost stays silent for it. Any other non-zero status
  # fails the unit, so a crashing preflight is reported, not skipped.
  skipStatus = 75;

  mkAgent =
    {
      name,
      schedule,
      prompt,
      model ? "opus",
      effort ? "medium",
      permissionMode ? "auto",
      tools ? [ ],
      # Command run before claude. Its stdout is appended to the prompt;
      # lines starting with FAIL are also sent to Telegram.
      preflight ? null,
    }:
    let
      flags = lib.cli.toCommandLineShellGNU { } {
        bg = true;
        name = "${prefix}${name}";
        inherit model effort;
        permission-mode = permissionMode;
        allowedTools = if tools == [ ] then null else lib.concatStringsSep "," tools;
      };
      # A hung nightly upgrade (auto-upgrade.nix, 00:30) would activate under
      # a running agent. Skipping is announced: the night is lost otherwise
      # without a trace.
      # Once per day: a switch re-arms a moved timer whose new slot is already
      # past (see the timer below), and resume/login catch up Persistent
      # timers. The marker also counts preflight skips, which write no report;
      # the report check covers days that predate the marker. Rerun by hand:
      # delete the marker, then systemctl --user start.
      marker = "\${XDG_STATE_HOME:-$HOME/.local/state}/scheduled-agents/${name}";
      dailyGuard = ''
        today=$(${pkgs.coreutils}/bin/date +%F)
        if [ "$(${pkgs.coreutils}/bin/cat "${marker}" 2>/dev/null)" = "$today" ] \
          || [ -e "$(${pkgs.myScripts.stuffToday}/bin/stuff-today --default)/scheduled/${prefix}${name}-report.md" ]; then
          exit ${toString skipStatus}
        fi
      '';
      # After the upgrade check: a night skipped for a hung upgrade may rerun.
      markDone = ''
        ${pkgs.coreutils}/bin/mkdir -p "$(${pkgs.coreutils}/bin/dirname "${marker}")"
        echo "$today" > "${marker}"
      '';
      upgradeGuard = ''
        if ${pkgs.systemd}/bin/systemctl is-active --quiet nixos-upgrade.service; then
          ${telegram} "agent ${name} skipped: nixos-upgrade still running"
          exit ${toString skipStatus}
        fi
      '';
      # The heading goes in only with output: friction-triage's preflight
      # prints nothing, and an empty block reads as lost input.
      fullPrompt = prompt + lib.optionalString (preflight != null) "@PREFLIGHT@" + ''

        Also write your final answer to
        $(stuff-today --default)/scheduled/${prefix}${name}-report.md.
        If it has items for me to decide, end it with: "Reply `step` to
        go through the N open items one by one." On `step`: one item per
        message (the diff or draft itself, why it was raised, your take),
        wait for my answer, log it in today's report-resolutions.md as
        applied, killed, snoozed until <date or event>, ignored once, or
        in my own words if none fits. I pass over an item: ask which.
      '';
    in
    {
      services."${prefix}${name}" = {
        Unit.Description = "Scheduled agent: ${name}";
        Service = {
          Type = "oneshot";
          ExecStart = "${pkgs.writeShellScript "${prefix}${name}" (
            dailyGuard
            + upgradeGuard
            + markDone
            + (if preflight == null then
              "exec ${claude} ${flags} ${lib.escapeShellArg fullPrompt}"
            else
              ''
                set -uo pipefail
                out=$(${preflight}); rc=$?
                fails=$(printf '%s\n' "$out" | ${pkgs.gnugrep}/bin/grep '^FAIL' || true)
                [ -n "$fails" ] && ${telegram} "agent ${name}: $fails"
                [ "$rc" -eq 0 ] || exit "$rc"
                prompt=${lib.escapeShellArg fullPrompt}
                block=""
                [ -n "$out" ] && block=$'\nPreflight output:\n'"$out"$'\n'
                exec ${claude} ${flags} "''${prompt/@PREFLIGHT@/"$block"}"
              '')
          )}";
          # The prompt points the agent into this dir; whether claude's Write
          # tool creates missing parents is not something to rely on.
          ExecStartPre = "${pkgs.writeShellScript "${prefix}${name}-dir" ''
            ${pkgs.coreutils}/bin/mkdir -p "$(${pkgs.myScripts.stuffToday}/bin/stuff-today --default)/scheduled"
          ''}";
          SuccessExitStatus = skipStatus;
          # claude refuses background sessions in an untrusted $HOME.
          WorkingDirectory = "%h/Stuff";
          # The --bg daemon would otherwise die with the oneshot's cgroup.
          KillMode = "process";
          ExecStopPost = "-${pkgs.writeShellScript "${prefix}${name}-notify" ''
            # Besides the skip and 0 (claude --bg dispatched), a status is a
            # preflight crash or claude failing; "dispatched" misreported both.
            case "$EXIT_STATUS" in
              ${toString skipStatus}) ;;
              0) ${telegram} "agent ${name} dispatched: $SERVICE_RESULT" ;;
              *) ${telegram} "agent ${name} failed: $SERVICE_RESULT, status $EXIT_STATUS" ;;
            esac
          ''}";
          Environment = [ "SSH_AUTH_SOCK=%t/ssh-agent" ];
        };
      };
      timers."${prefix}${name}" = {
        Timer = {
          OnCalendar = schedule;
          # A switch dispatches a moved agent at once when the first new slot
          # after its last run (the stamp) is already past. For a weekly job
          # that can be the stamp's own day: Sun 02:30 -> Sun 04:00 fired on a
          # Wednesday. The once-per-day guard only stops jobs that ran today.
          Persistent = true;
        };
        Install.WantedBy = [ "timers.target" ];
      };
    };

  jobs = [
    {
      name = "warm-start";
      # the --bg daemon retires sessions idle for 8h
      # Sunday's slot belongs to warm-start-weekly.
      schedule = "Mon..Sat *-*-* 04:00";
      prompt = ''
        Make my next days easier. I read your report for a few minutes
        in the morning.

        - Since your last report (scheduled-agent-warm-start-report.md or
          scheduled-agent-warm-start-weekly-report.md, whichever is newer,
          in earlier day dirs' scheduled/; if none, the last 3 days;
          it ends at that report's **Window:** line, not its mtime, which
          my edits move; start yours with one), read
          the day dirs on all hosts (start at llms.txt): autogen/ (sessions,
          host health), the other jobs' reports in p1's scheduled/, and my
          own files. This is input, not the agenda.
        - nixos-config: summarize the commits in ~/repos/nixos-config
          (no fetch) since your last report,
          grouped by scope. Act where it pays: review them for bugs or
          regressions, check a change does what its message says, and
          pick up any loose end (TODO, half-done change, a doc not
          updated with it). Findings as diffs; never commit or push.
        - Looking ahead: dates, deadlines, meetings in the next 7
          days (notes, meeting records, autogen/autogen-calendar-*.md,
          `remind -q ~/Syncthing/remind/reminders DATE`, which pulls in
          abfallkalender.rem; that fires the day before the collection).
        - ~/Syncthing/index-notes/notes/: my brain dump, an open
          source of opportunities. Read-only.
        - Threads with `Pace: daily` in ~/Stuff/threads/: work each one
          (state, dates, next step) and log the look.
        - Do the things that move things the most, and finish
          them: drafts ready to send, diffs ready to apply, tools tested.
          A paste for someone else (chat or mail text for a colleague)
          only when a file shows I owe that message; otherwise state the
          fact in one line with its source.
        - One opinion: something I'm likely getting wrong in the work
          itself (a decision, a number, a design), with evidence. Not
          how I plan, schedule or track my own work.
        - One line on what you skipped and why.
        - You see this machine, the web and ~/Stuff, plus nuc over ssh
          for short read-only checks. A deliverable I owe may be done
          elsewhere: build it only if a file newer than the assignment
          shows it's still open; else ask in one line. Questions never
          replace work.
        - report-resolutions.md files since your last report hold my
          answers. Do what each says for its item: applied or killed →
          don't raise it again, snoozed until a date or event → not
          before then, ignored once → skip it in the first run after
          the resolution, raise it again after that; any other verb,
          read literally. A snooze can predate your window: `rg` an
          item in all report-resolutions.md before raising it.
        - Every item ends in a file plus the command to use it, or
          "dropped: tried X, failed because Y". Write only to
          $(stuff-today --default)/scheduled/, never next to my own
          files, except dated lines appended to the `## Log` of
          ~/Stuff/threads/*.md; send nothing to anyone. A change to a
          thread above its log is a diff, every item in it with its URL.
        - Friction is triaged by another job: from the newest
          scheduled-agent-friction-triage-report.md (state its date),
          list its open 🟢 items oldest first, one line each with the
          diff path. Together they are one `step` item: the diffs, tried
          on a scratch clone. Triage nothing yourself.
      '';
    }
    {
      name = "friction-triage";
      # The first token-using job opens the 5h usage window: nothing that
      # calls claude goes before 02:30, everything ends by about 07:00.
      # --bg returns at dispatch, so warm-start (04:00) gets 1.5h to find
      # tonight's report; it reads the newest one either way.
      schedule = "*-*-* 02:30";
      preflight = "${pkgs.python3}/bin/python3 -I ${./friction-triage-preflight.py}";
      prompt = ''
        Triage the friction findings in yesterday's
        ~/Stuff/YYYY-MM/DD-*/autogen/autogen-friction-digest.md files,
        and every open 🟢 of your previous report (the newest
        scheduled-agent-friction-triage-report.md in an earlier day
        dir's scheduled/). Read-only everywhere except
        $(stuff-today --default)/scheduled/.

        Per finding, one row:
        - done-check: did it happen already? Find the target the finding
          names on this host. Never run `git fetch`: git log since the
          digest date, rg in the target, git status; the remote's state
          comes from `gh api` only. Show the evidence (file:line, or
          command + output), and say how fresh the checkout you checked
          against is. Target not on this host: read its GitHub remote
          (`gh api repos/OWNER/REPO/contents/PATH`, commits), else
          "unchecked: <why>".
          Also match it against the ⎇ lines, [unpushed] included, of the
          autogen-session-digest.md files since the digest date on every
          host: a commit made on another host is invisible here until
          pushed and fetched.
        - verdict:
          🟢 a bug; a script fix for a recurring workflow; an existing
             line that misleads
          🟡 depends on frequency, or a policy choice that is mine
          🔴 one-off fact, a measurement, or covered by an existing rule
          A new line in global-agent-instructions.md is the dearest fix
          (every session loads it): prefer a script, a skill, or
          editing an existing line. No target named: 🟡 "no target".
        - 🟢 not done: a ready diff in scheduled/, path in the row, on top
          of any open diff to the same file.
          Unchecked 🟢: own list, not in OPEN, no diff.

        Carry every open 🟢 of the previous report as "open since
        <digest date>"; recheck it and close it once the done-check
        holds. Merge findings that describe the same fix.
        report-resolutions.md files since your previous report hold my
        answers. Do what each says for its item: applied → closed,
        killed → never again, snoozed until a date or event → skip it
        until then, ignored once → skip it in the first run after the
        resolution, carry it again after that; any other verb, read
        literally. A snooze can predate your window: `rg` an
        item in all report-resolutions.md before carrying it.

        Report, first line exactly "OPEN: <number of open 🟢>", then:
        open 🟢 oldest first, new 🟡, 🔴 one line each, closed since the
        previous report.
      '';
    }
    {
      name = "warm-start-weekly";
      schedule = "Sun *-*-* 04:00";
      effort = "high";
      prompt = ''
        You are the weekly pass over ~/Stuff (start at llms.txt; any
        host). Inputs: the daily scheduled-agent-warm-start-report.md
        files (in each day dir's scheduled/) and everything else in
        ~/Stuff since your last report
        (scheduled-agent-warm-start-weekly-report.md in earlier day
        dirs' scheduled/; if none, the last 7 days; it ends at that
        report's **Window:** line, not its mtime; start yours with
        one). If no daily ran this
        morning, also cover what happened since the newest daily report.

        You see this machine, the web and ~/Stuff, plus nuc over ssh
        for short read-only checks. A deliverable I owe may be done
        elsewhere: build it only if a file newer than the assignment
        shows it's still open; else ask in one line. Questions never
        replace work.

        report-resolutions.md files since your last report hold my
        answers; count them in Follow-through. Do what each says for its
        item: applied or killed → don't raise it again, snoozed until a
        date or event → not before then, ignored once → skip it in
        the first run after the resolution, raise it again after that;
        any other verb, read literally. A snooze can predate your
        window: `rg` an item in all report-resolutions.md before
        raising it.

        Read files, not headings: topics span day dirs and old
        checkboxes go stale, so a topic's state is its
        ~/Stuff/threads/ file if it has one, else what its newest file
        says.

        Your report, in this order:

        1. Follow-through: for each item the daily reports proposed
           (friction: the triage reports' ledger, not your own count),
           whether it was applied, superseded, or ignored, judged from
           the repos and ~/Stuff, not from the reports themselves.
           Unapplied is not rejected: list each open diff with its age
           and kill it only when its case is gone, re-tested, not
           assumed. End with what the pattern says about the daily prompt: which
           kinds of items land, which never do, one concrete change to
           the daily prompt if the evidence supports it.

        2. Threads: work on each ~/Stuff/threads/*.md whose Pace is
           due: new leads or options, re-checked postponed ones, the
           next step. Then topics without a thread file that recurred
           this week or need a real-world action with a date: current
           state and next step; propose the lasting ones as
           "Thread candidate: <name>, <intent>".

        3. One big item: the single piece of legwork too large for a
           daily run that is most worth my week. Do it fully: research,
           a design, a working diff.

        4. Optional moonshot, the one exception to the result rule:
           something worth a weekend that changes how I work, new
           against earlier reports. What, why, first concrete step,
           rough cost. Skip it if nothing clears that bar.

        Read-only everywhere except
        $(stuff-today --default)/scheduled/,
        where you may write drafts, scripts and diffs, and the
        `## Log` of ~/Stuff/threads/*.md, where you may append dated
        lines. A change to a thread above its log is a diff, every
        item in it with its URL.

        Never send anything that reaches other people: mail, comments,
        PRs, issues, posts, etc.

        Every item ends in a result, an artifact plus the exact
        command to apply it, or "dropped: tried X, failed because
        Y". Don't resurface a daily item unless you add something.
      '';
    }
    {
      name = "audiobook-recap";
      schedule = "*-*-* 02:45";
      preflight = "${pkgs.python3}/bin/python3 -I ${./audiobook-recap-preflight.py}";
      prompt = ''
        For each RECAP line below (RECAP <book dir> <old_s> <new_s>
        <total_s> <epub>) dispatch one subagent with this brief and
        the line; ignore FAIL lines. Then send one message,
        ${telegram} "<message>", with each subagent's result line.

        Brief: Append to <book dir>/recap.md a section `## YYYY-MM-DD
        · <chapter at old_s> → <chapter at new_s>` recapping that span
        from the EPUB for a listener who zoned out at times: the major
        plot points, character development and changed relationships,
        new characters and terms, so the next session makes sense.
        Start with a short "Where you were" recap of what came just
        before old_s. Name chapters as the EPUB does, never by audio
        track number.

        Audiobook chapters come from ${pkgs.ffmpeg}/bin/ffprobe
        -show_chapters (several files: one per file; names like
        001.mp3 are not titles); EPUB chapters from the spine
        (${pkgs.unzip}/bin/unzip, ${pkgs.pandoc}/bin/pandoc -t plain),
        aligned by content when counts differ, positions within a
        chapter by word fraction.

        Nothing after new_s, not even hints; don't read past it except
        to find the chapter end. Only after the section is written set
        frontmatter last_position_s = new_s, updated, epub. Touch no
        other file. On failure leave recap.md as is. Return one line:
        title and chapter range, or "FAILED: <reason>".
      '';
    }
  ];
in
{
  systemd.user = lib.mkMerge (map mkAgent jobs);
}
